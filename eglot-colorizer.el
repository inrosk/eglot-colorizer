;;; eglot-colorizer.el --- Show LSP documentColor swatches in Eglot -*- lexical-binding: t; -*-

;; Author: inrosk <35920940+inrosk@users.noreply.github.com>
;; Maintainer: inrosk <35920940+inrosk@users.noreply.github.com>
;; URL: https://github.com/inrosk/eglot-colorizer
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages, faces, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Eglot does not render LSP `textDocument/documentColor' results out of
;; the box.  This minor mode queries any Eglot language server that
;; advertises `colorProvider' (such as `tailwindcss-language-server',
;; `vscode-css-language-server', `vue-language-server', or `dart') and
;; renders color swatches directly in the buffer.
;;
;; Enable globally with `global-eglot-colorizer-mode', or per buffer with
;; `eglot-colorizer-mode'.  Run `eglot-colorizer-refresh' to force an
;; immediate update.
;;
;; Translucent colors (alpha < 1) are alpha-blended against the editor
;; background or a configurable `eglot-colorizer-backdrop'.  When using
;; the default `background' style, the swatch under point can be revealed
;; as an outline so the cursor remains legible (see
;; `eglot-colorizer-reveal-at-point').

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'seq)
(require 'subr-x)

(defgroup eglot-colorizer nil
  "Render LSP `textDocument/documentColor' swatches in Eglot buffers."
  :group 'eglot
  :prefix "eglot-colorizer-")

(defun eglot-colorizer--set-and-rerender (symbol value)
  "Set SYMBOL to VALUE and repaint active `eglot-colorizer-mode' buffers."
  (set-default symbol value)
  (when (fboundp 'eglot-colorizer--rerender)
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (bound-and-true-p eglot-colorizer-mode)
            (eglot-colorizer--rerender)))))))

(defcustom eglot-colorizer-style 'background
  "How color swatches are displayed in the buffer.
Possible values:
- `background': fill the color token's background and choose a high-contrast
  foreground.  Respects `eglot-colorizer-reveal-at-point'.
- `swatch': prepend `eglot-colorizer-swatch-string' before the token, leaving
  the token's syntax highlighting untouched.
- `box': draw a colored box outline around the token.
- `underline': draw a colored underline beneath the token.
- A function called with (OVERLAY HEX FOREGROUND ALPHA INFO) to apply custom
  overlay properties."
  :type '(choice (const :tag "Filled background" background)
                 (const :tag "Prefix swatch" swatch)
                 (const :tag "Box outline" box)
                 (const :tag "Underline" underline)
                 (function :tag "Custom renderer"))
  :set #'eglot-colorizer--set-and-rerender)

(defcustom eglot-colorizer-swatch-string "■ "
  "String prepended before color tokens when `eglot-colorizer-style' is `swatch'.
Non-whitespace strings are rendered using the color as `:foreground'.
Whitespace-only strings (such as \"  \") are rendered using `:background'."
  :type 'string
  :set #'eglot-colorizer--set-and-rerender)

(defcustom eglot-colorizer-idle-delay 0.5
  "Seconds of idle time after an edit before colors are re-requested."
  :type 'number)

(defcustom eglot-colorizer-backdrop nil
  "Color that translucent colors (alpha < 1) are blended with.
Emacs overlays cannot be semi-transparent, so colors with alpha are
composited over this backdrop.  When nil, use the background of the
`default' face (updating automatically on theme changes).  A color string
such as \"#ffffff\" pins the backdrop, which is useful when previewing
light-theme UI styles inside a dark Emacs theme."
  :type '(choice (const :tag "Editor background" nil) color)
  :set #'eglot-colorizer--set-and-rerender)

(defcustom eglot-colorizer-reveal-at-point t
  "When non-nil, outline the swatch under point instead of filling it.
Only applies when `eglot-colorizer-style' is `background'.  Because the
cursor has a fixed color that can vanish against matching swatches,
switching the token at point to a colored box preserves readability."
  :type 'boolean
  :set #'eglot-colorizer--set-and-rerender)

(defcustom eglot-colorizer-startup-delays '(0.5 3 8)
  "Retry delays (in seconds) after enabling `eglot-colorizer-mode'.
Some servers (such as `tailwindcss-language-server') advertise
`colorProvider' immediately during initialization but return empty color
lists until project indexing completes.  Overlapping retries are combined
and a non-empty response cancels the rest.  Set to nil to disable retries,
or supply a function of no arguments returning delays for this buffer."
  :type '(choice (repeat number) function))

(defcustom eglot-colorizer-request-timeout 10
  "Timeout in seconds for `textDocument/documentColor' requests."
  :type 'number)

(defcustom eglot-colorizer-modes t
  "Which Eglot-managed buffers `global-eglot-colorizer-mode' activates in.
Regardless of this setting, the active server must advertise
`:colorProvider'.
- t: all capable Eglot-managed buffers.
- A list of major-mode symbols matched with `derived-mode-p'.
- A predicate function called with no arguments in the buffer."
  :type '(choice (const :tag "All capable Eglot buffers" t)
                 (repeat :tag "Major modes" symbol)
                 (function :tag "Predicate function")))

(defcustom eglot-colorizer-overlay-priority nil
  "Optional integer priority assigned to color swatch overlays."
  :type '(choice (const :tag "Default" nil) integer)
  :set #'eglot-colorizer--set-and-rerender)

(defvar eglot-colorizer-mode)

(defvar-local eglot-colorizer--revealed nil
  "Overlay currently shown as an outline because point is inside it.")

(defvar-local eglot-colorizer--timer nil
  "Idle timer for debounced color refreshes after buffer edits.")

(defvar-local eglot-colorizer--startup-timers nil
  "Pending startup retry timers waiting for initial colors.")

(defvar-local eglot-colorizer--pending nil
  "Unique (SERVER . TEXT-TICK) cons for the current request, or nil.")

(defvar-local eglot-colorizer--refresh-due nil
  "Whether an automatic refresh came due during the current request.")

(put 'eglot-colorizer 'evaporate t)

;;; Color math

(defun eglot-colorizer--clamp-channel (value)
  "Convert a 0.0-1.0 LSP color channel VALUE to an integer in 0..255."
  (round (* 255.0 (min 1.0 (max 0.0 (float (or value 0.0)))))))

(defun eglot-colorizer--parse-color (name)
  "Parse color NAME into a list of three 0.0-255.0 floats, or nil.
Hex strings (`#RRGGBB' and `#RGB') are parsed directly because
`color-values' quantizes colors on low-color terminals."
  (cond
   ((and (stringp name)
         (string-match
          "\\`#\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\'"
          name))
    (mapcar (lambda (i) (float (string-to-number (match-string i name) 16)))
            '(1 2 3)))
   ((and (stringp name)
         (string-match
          "\\`#\\([[:xdigit:]]\\)\\([[:xdigit:]]\\)\\([[:xdigit:]]\\)\\'"
          name))
    (mapcar (lambda (i) (* 17.0 (string-to-number (match-string i name) 16)))
            '(1 2 3)))
   ((and (stringp name) (color-values name))
    (mapcar (lambda (v) (/ v 257.0)) (color-values name)))))

(defun eglot-colorizer--backdrop-rgb ()
  "Return the active backdrop color as three 0.0-255.0 floats."
  (or (eglot-colorizer--parse-color
       (or eglot-colorizer-backdrop (face-background 'default nil t)))
      (if (eq (frame-parameter nil 'background-mode) 'dark)
          (list 0.0 0.0 0.0)
        (list 255.0 255.0 255.0))))

(defun eglot-colorizer--blend (channel alpha backdrop)
  "Composite 0-255 CHANNEL over BACKDROP with 0.0-1.0 ALPHA."
  (round (+ (* alpha channel) (* (- 1.0 alpha) backdrop))))

(defun eglot-colorizer--linearize-srgb (channel)
  "Convert 8-bit sRGB CHANNEL (0..255) to linear light intensity (0.0..1.0)."
  (let ((c (/ (float channel) 255.0)))
    (if (<= c 0.04045)
        (/ c 12.92)
      (expt (/ (+ c 0.055) 1.055) 2.4))))

(defun eglot-colorizer--relative-luminance (r g b)
  "Return WCAG 2.1 relative luminance for 8-bit sRGB values R, G, B."
  (+ (* 0.2126 (eglot-colorizer--linearize-srgb r))
     (* 0.7152 (eglot-colorizer--linearize-srgb g))
     (* 0.0722 (eglot-colorizer--linearize-srgb b))))

(defun eglot-colorizer--contrast-foreground (r g b)
  "Return \"#000000\" or \"#ffffff\", whichever has higher WCAG contrast.
R, G, and B are 8-bit sRGB channel values."
  ;; Crossover where contrast vs white (1.05/(L+0.05)) equals
  ;; contrast vs black ((L+0.05)/0.05) is L = sqrt(1.05 * 0.05) - 0.05 ~= 0.1791.
  (if (> (eglot-colorizer--relative-luminance r g b) 0.1791)
      "#000000"
    "#ffffff"))

(defun eglot-colorizer--resolve-color (color-plist &optional backdrop)
  "Resolve LSP COLOR-PLIST over BACKDROP into (HEX FOREGROUND ALPHA).
BACKDROP defaults to `eglot-colorizer--backdrop-rgb'."
  (let* ((back (or backdrop (eglot-colorizer--backdrop-rgb)))
         (alpha (min 1.0 (max 0.0 (float (or (plist-get color-plist :alpha) 1.0)))))
         (r (eglot-colorizer--blend
             (eglot-colorizer--clamp-channel (plist-get color-plist :red))
             alpha (nth 0 back)))
         (g (eglot-colorizer--blend
             (eglot-colorizer--clamp-channel (plist-get color-plist :green))
             alpha (nth 1 back)))
         (b (eglot-colorizer--blend
             (eglot-colorizer--clamp-channel (plist-get color-plist :blue))
             alpha (nth 2 back)))
         (hex (format "#%02x%02x%02x" r g b))
         (fg (eglot-colorizer--contrast-foreground r g b)))
    (list hex fg alpha)))

;;; Overlays and rendering

(defun eglot-colorizer--swatch-propertized (hex)
  "Build the `before-string' swatch for HEX.
Uses `eglot-colorizer-swatch-string' as the template."
  (let* ((str eglot-colorizer-swatch-string)
         (blank-p (string-blank-p str))
         (face (if blank-p `(:background ,hex) `(:foreground ,hex))))
    (propertize str 'face face)))

(defun eglot-colorizer--apply-style (ov hex fg alpha info)
  "Apply the configured `eglot-colorizer-style' to overlay OV.
HEX is the blended `#rrggbb' string, FG is the contrasting foreground,
ALPHA is the original 0.0-1.0 opacity, and INFO is the raw LSP plist."
  (overlay-put ov 'eglot-colorizer-color hex)
  (overlay-put ov 'eglot-colorizer-fg fg)
  (overlay-put ov 'eglot-colorizer-alpha alpha)
  (overlay-put ov 'eglot-colorizer-info info)
  (overlay-put ov 'face nil)
  (overlay-put ov 'before-string nil)
  (overlay-put ov 'eglot-colorizer-face-fill nil)
  (overlay-put ov 'eglot-colorizer-face-box nil)
  (overlay-put ov 'priority eglot-colorizer-overlay-priority)
  (pcase eglot-colorizer-style
    ('background
     (let ((fill `(:background ,hex :foreground ,fg))
           (box `(:box (:line-width -1 :color ,hex))))
       (overlay-put ov 'eglot-colorizer-face-fill fill)
       (overlay-put ov 'eglot-colorizer-face-box box)
       (overlay-put ov 'face fill)))
    ('swatch
     (overlay-put ov 'before-string (eglot-colorizer--swatch-propertized hex)))
    ('box
     (overlay-put ov 'face `(:box (:line-width -1 :color ,hex))))
    ('underline
     (overlay-put ov 'face `(:underline (:color ,hex :style line))))
    ((pred functionp)
     (funcall eglot-colorizer-style ov hex fg alpha info))))

(defun eglot-colorizer--clear ()
  "Remove all colorizer overlays in the current buffer."
  (setq eglot-colorizer--revealed nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'eglot-colorizer t)))

(defun eglot-colorizer--make-overlay (info backdrop)
  "Create a colorizer overlay for LSP ColorInformation INFO over BACKDROP."
  (let* ((range (plist-get info :range))
         (color (plist-get info :color))
         (start-pos (plist-get range :start))
         (end-pos (plist-get range :end)))
    (when (and color start-pos end-pos)
      (let ((beg (eglot--lsp-position-to-point start-pos))
            (end (eglot--lsp-position-to-point end-pos)))
        (when (and (integerp beg) (integerp end) (< beg end))
          (pcase-let* ((`(,hex ,fg ,alpha)
                        (eglot-colorizer--resolve-color color backdrop))
                       (ov (make-overlay beg end)))
            (overlay-put ov 'category 'eglot-colorizer)
            (overlay-put ov 'eglot-colorizer t)
            (eglot-colorizer--apply-style ov hex fg alpha info)
            ov))))))

(defun eglot-colorizer--rerender ()
  "Re-blend and re-apply styles to existing overlays in the current buffer."
  (when eglot-colorizer-mode
    (let ((backdrop (eglot-colorizer--backdrop-rgb)))
      (setq eglot-colorizer--revealed nil)
      (save-restriction
        (widen)
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* (((overlay-get ov 'eglot-colorizer))
                      (info (overlay-get ov 'eglot-colorizer-info))
                      (color (plist-get info :color)))
            (pcase-let ((`(,hex ,fg ,alpha)
                         (eglot-colorizer--resolve-color color backdrop)))
              (eglot-colorizer--apply-style ov hex fg alpha info)))))
      (eglot-colorizer--sync-point))))

(defun eglot-colorizer--set-revealed (ov revealed)
  "Toggle overlay OV between its box outline and filled background face.
When REVEALED is non-nil, show the outline."
  (when (and ov (overlay-buffer ov))
    (when-let* ((face (overlay-get ov (if revealed
                                          'eglot-colorizer-face-box
                                        'eglot-colorizer-face-fill))))
      (overlay-put ov 'face face))))

(defun eglot-colorizer--sync-point ()
  "Outline the swatch at point and fill all others.
Intended for `post-command-hook'."
  (when eglot-colorizer-mode
    (let ((current
           (and eglot-colorizer-reveal-at-point
                (eq eglot-colorizer-style 'background)
                (cl-find-if (lambda (ov) (overlay-get ov 'eglot-colorizer))
                            (overlays-at (point))))))
      (unless (eq current eglot-colorizer--revealed)
        (eglot-colorizer--set-revealed eglot-colorizer--revealed nil)
        (eglot-colorizer--set-revealed current t)
        (setq eglot-colorizer--revealed current)))))

;;; Eglot communication and timers

(defun eglot-colorizer--capable-p ()
  "Return non-nil if the current Eglot server advertises `:colorProvider'."
  (cond
   ((fboundp 'eglot-server-capable)
    (eglot-server-capable :colorProvider))
   ((fboundp 'eglot--server-capable)
    (with-suppressed-warnings ((obsolete eglot--server-capable))
      (eglot--server-capable :colorProvider)))))

(defun eglot-colorizer--eligible-p ()
  "Return non-nil if the current buffer should enable `eglot-colorizer-mode'."
  (and (eglot-managed-p)
       (eglot-colorizer--capable-p)
       (cond
        ((eq eglot-colorizer-modes t) t)
        ((functionp eglot-colorizer-modes) (funcall eglot-colorizer-modes))
        ((listp eglot-colorizer-modes)
         (apply #'derived-mode-p eglot-colorizer-modes)))))

(defun eglot-colorizer--cancel-startup-timers ()
  "Cancel all pending startup retry timers in the current buffer."
  (dolist (timer eglot-colorizer--startup-timers)
    (when (timerp timer)
      (cancel-timer timer)))
  (setq eglot-colorizer--startup-timers nil))

(defun eglot-colorizer--cancel-debounce ()
  "Cancel the pending idle refresh, including any queued refresh."
  (when (timerp eglot-colorizer--timer)
    (cancel-timer eglot-colorizer--timer))
  (setq eglot-colorizer--timer nil
        eglot-colorizer--refresh-due nil))

(defun eglot-colorizer--apply-response (colors)
  "Replace the swatches in the current buffer with COLORS."
  (when (> (length colors) 0)
    (eglot-colorizer--cancel-startup-timers)
    (setq eglot-colorizer--refresh-due nil))
  (save-excursion
    (save-restriction
      (widen)
      (let ((backdrop (eglot-colorizer--backdrop-rgb)))
        (eglot-colorizer--clear)
        (seq-doseq (info colors)
          (eglot-colorizer--make-overlay info backdrop))
        (eglot-colorizer--sync-point)))))

(defun eglot-colorizer--finish-request (buf request &optional success colors)
  "Finish REQUEST in BUF.  Only apply COLORS on a current SUCCESS."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (eq request eglot-colorizer--pending)
        (setq eglot-colorizer--pending nil)
        (when (and eglot-colorizer-mode (eglot-managed-p)
                   (eq (car request) (eglot-current-server)))
          (when (and success (= (cdr request) (buffer-chars-modified-tick)))
            (eglot-colorizer--apply-response colors))
          (when eglot-colorizer--refresh-due
            (eglot-colorizer-refresh)))))))

;;;###autoload
(defun eglot-colorizer-refresh ()
  "Request document colors from Eglot and repaint the current buffer."
  (interactive)
  (let ((server (eglot-current-server))
        (buf (current-buffer)))
    (when (and eglot-colorizer-mode server (eglot-managed-p)
               (eglot-colorizer--capable-p))
      (eglot-colorizer--cancel-debounce)
      (when (fboundp 'eglot--signal-textDocument/didChange)
        (eglot--signal-textDocument/didChange))
      (let* ((request (cons server (buffer-chars-modified-tick)))
             (failed (lambda (&rest _) (eglot-colorizer--finish-request buf request))))
        (setq eglot-colorizer--pending request)
        (condition-case err
            (jsonrpc-async-request
             server :textDocument/documentColor
             `(:textDocument ,(eglot--TextDocumentIdentifier))
             :success-fn (lambda (colors)
                           (eglot-colorizer--finish-request buf request t colors))
             :error-fn failed :timeout-fn failed
             :timeout eglot-colorizer-request-timeout)
          (error
           (funcall failed)
           (signal (car err) (cdr err))))))))

(defun eglot-colorizer--maybe-refresh (buf &optional idle)
  "Refresh BUF automatically, combining requests while the server is busy.
An IDLE refresh takes precedence over startup retries."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when idle (setq eglot-colorizer--timer nil))
      (when (and eglot-colorizer-mode (not eglot-colorizer--timer))
        (if eglot-colorizer--pending
            (setq eglot-colorizer--refresh-due t)
          (eglot-colorizer-refresh))))))

(defun eglot-colorizer--schedule (&rest _)
  "Schedule a debounced color refresh after buffer edits."
  (eglot-colorizer--cancel-debounce)
  (setq eglot-colorizer--timer
        (run-with-idle-timer eglot-colorizer-idle-delay nil
                             #'eglot-colorizer--maybe-refresh (current-buffer) t)))

(defun eglot-colorizer--schedule-startup ()
  "Trigger an initial color refresh and optional startup retries."
  (eglot-colorizer--cancel-startup-timers)
  (let ((delays (if (functionp eglot-colorizer-startup-delays)
                    (funcall eglot-colorizer-startup-delays)
                  eglot-colorizer-startup-delays)))
    (dolist (delay delays)
      (push (run-with-timer delay nil #'eglot-colorizer--maybe-refresh
                            (current-buffer))
            eglot-colorizer--startup-timers)))
  (unless (and eglot-colorizer--pending
               (eq (car eglot-colorizer--pending) (eglot-current-server)))
    (eglot-colorizer-refresh)))

(defun eglot-colorizer--on-theme-change (&rest _)
  "Re-blend translucent swatches across active buffers after a theme change."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and eglot-colorizer-mode (not eglot-colorizer-backdrop))
          (eglot-colorizer--rerender))))))

(defun eglot-colorizer--maybe-remove-theme-hook ()
  "Remove the global theme hook if no buffer has `eglot-colorizer-mode' on."
  (unless (cl-some (lambda (buf)
                     (buffer-local-value 'eglot-colorizer-mode buf))
                   (buffer-list))
    (remove-hook 'enable-theme-functions #'eglot-colorizer--on-theme-change)))

(defun eglot-colorizer--disable ()
  "Clean up before killing the buffer or changing its major mode."
  (when eglot-colorizer-mode
    (eglot-colorizer-mode -1)))

(defun eglot-colorizer--on-managed-off ()
  "Disable `eglot-colorizer-mode' when `eglot--managed-mode' turns off.
Emacs 29.1's bundled Eglot does not run `eglot-managed-mode-hook' on
teardown, so this ensures cleanup across all Eglot versions."
  (when (and eglot-colorizer-mode (not (eglot-managed-p)))
    (eglot-colorizer-mode -1)))

;;; Minor modes

;;;###autoload
(define-minor-mode eglot-colorizer-mode
  "Show LSP `textDocument/documentColor' swatches in the current buffer."
  :lighter nil
  (if eglot-colorizer-mode
      (progn
        (add-hook 'after-change-functions #'eglot-colorizer--schedule nil t)
        (add-hook 'post-command-hook #'eglot-colorizer--sync-point nil t)
        (add-hook 'kill-buffer-hook #'eglot-colorizer--disable nil t)
        (add-hook 'change-major-mode-hook #'eglot-colorizer--disable nil t)
        (with-suppressed-warnings ((obsolete eglot--managed-mode-hook))
          (add-hook 'eglot--managed-mode-hook #'eglot-colorizer--on-managed-off nil t))
        (when (boundp 'enable-theme-functions)
          (add-hook 'enable-theme-functions #'eglot-colorizer--on-theme-change))
        (eglot-colorizer--schedule-startup))
    (remove-hook 'after-change-functions #'eglot-colorizer--schedule t)
    (remove-hook 'post-command-hook #'eglot-colorizer--sync-point t)
    (remove-hook 'kill-buffer-hook #'eglot-colorizer--disable t)
    (remove-hook 'change-major-mode-hook #'eglot-colorizer--disable t)
    (with-suppressed-warnings ((obsolete eglot--managed-mode-hook))
      (remove-hook 'eglot--managed-mode-hook #'eglot-colorizer--on-managed-off t))
    (setq eglot-colorizer--pending nil)
    (eglot-colorizer--cancel-debounce)
    (eglot-colorizer--cancel-startup-timers)
    (eglot-colorizer--clear)
    (eglot-colorizer--maybe-remove-theme-hook)))

(defun eglot-colorizer--managed-mode-hook ()
  "Enable or disable `eglot-colorizer-mode' when Eglot attaches or detaches."
  (if (eglot-managed-p)
      (when (eglot-colorizer--eligible-p)
        (if eglot-colorizer-mode
            (eglot-colorizer--schedule-startup)
          (eglot-colorizer-mode 1)))
    (when eglot-colorizer-mode
      (eglot-colorizer-mode -1))))

;;;###autoload
(define-minor-mode global-eglot-colorizer-mode
  "Automatically enable `eglot-colorizer-mode' in capable Eglot buffers."
  :global t
  :group 'eglot-colorizer
  (if global-eglot-colorizer-mode
      (progn
        (add-hook 'eglot-managed-mode-hook #'eglot-colorizer--managed-mode-hook)
        (dolist (buf (buffer-list))
          (with-current-buffer buf
            (when (eglot-colorizer--eligible-p)
              (eglot-colorizer-mode 1)))))
    (remove-hook 'eglot-managed-mode-hook #'eglot-colorizer--managed-mode-hook)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when eglot-colorizer-mode
          (eglot-colorizer-mode -1))))))

(provide 'eglot-colorizer)
;;; eglot-colorizer.el ends here
