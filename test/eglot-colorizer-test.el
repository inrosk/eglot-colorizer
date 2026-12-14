;;; eglot-colorizer-test.el --- Tests for eglot-colorizer -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT test suite for `eglot-colorizer'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'eglot-colorizer)

(defun eglot-colorizer-test--overlays ()
  "Return all `eglot-colorizer' overlays in the current buffer, sorted by start."
  (sort (cl-remove-if-not
         (lambda (ov) (overlay-get ov 'eglot-colorizer))
         (save-restriction
           (widen)
           (overlays-in (point-min) (point-max))))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun eglot-colorizer-test--color-info (line start-col end-col r g b &optional a)
  "Construct an LSP ColorInformation plist on LINE from START-COL to END-COL."
  `(:range (:start (:line ,line :character ,start-col)
            :end (:line ,line :character ,end-col))
    :color (:red ,r :green ,g :blue ,b :alpha ,(or a 1.0))))

(defmacro eglot-colorizer-test--with-mock-eglot (capable handler &rest body)
  "Run BODY in a temp buffer with Eglot and JSON-RPC mocked.
CAPABLE controls whether `:colorProvider' is advertised.
HANDLER is called as (funcall HANDLER server method params success-fn)."
  (declare (indent 2))
  `(with-temp-buffer
     (let ((eglot-colorizer-startup-delays nil))
       (cl-letf (((symbol-function 'eglot-current-server)
                  (lambda () 'mock-server))
                 ((symbol-function 'eglot-managed-p)
                  (lambda () t))
                 ((symbol-function 'eglot-colorizer--capable-p)
                  (lambda () ,capable))
                 ((symbol-function 'eglot--signal-textDocument/didChange)
                  #'ignore)
                 ((symbol-function 'eglot--TextDocumentIdentifier)
                  (lambda () '(:uri "file:///tmp/test.tsx")))
                 ((symbol-function 'jsonrpc-async-request)
                  (lambda (server method params &rest kwargs)
                    (funcall ,handler server method params
                             (plist-get kwargs :success-fn)))))
         (unwind-protect
             (progn ,@body)
           (when eglot-colorizer-mode
             (eglot-colorizer-mode -1)))))))

;;; Color math tests

(ert-deftest eglot-colorizer-parse-color ()
  (should (equal (eglot-colorizer--parse-color "#ff8000") '(255.0 128.0 0.0)))
  (should (equal (eglot-colorizer--parse-color "#0af") '(0.0 170.0 255.0)))
  (should (equal (eglot-colorizer--parse-color "#ABCDEF") '(171.0 205.0 239.0)))
  (should-not (eglot-colorizer--parse-color nil))
  (should-not (eglot-colorizer--parse-color "unspecified-bg"))
  (should-not (eglot-colorizer--parse-color "#12345")))

(ert-deftest eglot-colorizer-clamp-and-blend ()
  (should (= (eglot-colorizer--clamp-channel -0.5) 0))
  (should (= (eglot-colorizer--clamp-channel 1.5) 255))
  (should (= (eglot-colorizer--clamp-channel 0.5) 128))
  (should (= (eglot-colorizer--clamp-channel nil) 0))
  ;; 50% white over black -> #808080
  (let ((eglot-colorizer-backdrop "#000000"))
    (pcase-let ((`(,hex ,_fg ,alpha)
                 (eglot-colorizer--resolve-color
                  '(:red 1.0 :green 1.0 :blue 1.0 :alpha 0.5))))
      (should (equal hex "#808080"))
      (should (= alpha 0.5))))
  ;; 50% black over white -> #808080
  (let ((eglot-colorizer-backdrop "#ffffff"))
    (pcase-let ((`(,hex ,_fg ,_alpha)
                 (eglot-colorizer--resolve-color
                  '(:red 0.0 :green 0.0 :blue 0.0 :alpha 0.5))))
      (should (equal hex "#808080")))))

(ert-deftest eglot-colorizer-contrast-foreground ()
  (should (equal (eglot-colorizer--contrast-foreground 0 0 0) "#ffffff"))
  (should (equal (eglot-colorizer--contrast-foreground 255 255 255) "#000000"))
  (should (equal (eglot-colorizer--contrast-foreground 255 255 0) "#000000"))
  (should (equal (eglot-colorizer--contrast-foreground 0 0 255) "#ffffff"))
  (should (equal (eglot-colorizer--contrast-foreground 239 68 68) "#000000")))

;;; Rendering style tests

(ert-deftest eglot-colorizer-styles ()
  (let ((info (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0 1.0))
        (eglot-colorizer-backdrop "#000000"))
    ;; background style
    (let ((eglot-colorizer-style 'background)
          (eglot-colorizer-reveal-at-point nil))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500 text-white")
        (eglot-colorizer-mode 1)
        (let ((ovs (eglot-colorizer-test--overlays)))
          (should (= (length ovs) 1))
          (should (equal (overlay-get (car ovs) 'face)
                         '(:background "#ff0000" :foreground "#000000")))
          (should-not (overlay-get (car ovs) 'before-string)))))
    ;; swatch style (non-blank glyph -> :foreground)
    (let ((eglot-colorizer-style 'swatch)
          (eglot-colorizer-swatch-string "■ "))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (let* ((ov (car (eglot-colorizer-test--overlays)))
               (before (overlay-get ov 'before-string)))
          (should (stringp before))
          (should (equal (substring-no-properties before) "■ "))
          (should (equal (get-text-property 0 'face before)
                         '(:foreground "#ff0000")))
          (should-not (get-text-property 0 'cursor before))
          (should-not (overlay-get ov 'face)))))
    ;; swatch style (whitespace -> :background)
    (let ((eglot-colorizer-style 'swatch)
          (eglot-colorizer-swatch-string "  "))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (let* ((ov (car (eglot-colorizer-test--overlays)))
               (before (overlay-get ov 'before-string)))
          (should (equal (get-text-property 0 'face before)
                         '(:background "#ff0000"))))))
    ;; box style
    (let ((eglot-colorizer-style 'box))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (let ((ov (car (eglot-colorizer-test--overlays))))
          (should (equal (overlay-get ov 'face)
                         '(:box (:line-width -1 :color "#ff0000")))))))
    ;; underline style
    (let ((eglot-colorizer-style 'underline))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (let ((ov (car (eglot-colorizer-test--overlays))))
          (should (equal (overlay-get ov 'face)
                         '(:underline (:color "#ff0000" :style line)))))))
    ;; custom renderer function
    (let* ((captured nil)
           (eglot-colorizer-style
            (lambda (ov hex fg alpha raw)
              (setq captured (list hex fg alpha (plist-get raw :range)))
              (overlay-put ov 'face `(:foreground ,hex)))))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector info)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (let ((ov (car (eglot-colorizer-test--overlays))))
          (should (equal (overlay-get ov 'face) '(:foreground "#ff0000")))
          (should (equal (nth 0 captured) "#ff0000"))
          (should (= (nth 2 captured) 1.0)))))))

;;; Reveal-at-point tests

(ert-deftest eglot-colorizer-reveal-at-point ()
  (let ((eglot-colorizer-style 'background)
        (eglot-colorizer-reveal-at-point t)
        (eglot-colorizer-backdrop "#000000")
        (c1 (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0))
        (c2 (eglot-colorizer-test--color-info 0 11 22 0.0 0.0 1.0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (funcall cb (vector c1 c2)))
      (insert "bg-red-500 bg-blue-500")
      (goto-char (point-min))
      (eglot-colorizer-mode 1)
      (pcase-let ((`(,ov1 ,ov2) (eglot-colorizer-test--overlays)))
        ;; Point is inside ov1 -> ov1 is outlined, ov2 is filled.
        (should (equal (overlay-get ov1 'face)
                       (overlay-get ov1 'eglot-colorizer-face-box)))
        (should (equal (overlay-get ov2 'face)
                       (overlay-get ov2 'eglot-colorizer-face-fill)))
        ;; Point on the space right after ov1 (at overlay-end) -> both filled.
        (goto-char (overlay-end ov1))
        (eglot-colorizer--sync-point)
        (should (equal (overlay-get ov1 'face)
                       (overlay-get ov1 'eglot-colorizer-face-fill)))
        (should (equal (overlay-get ov2 'face)
                       (overlay-get ov2 'eglot-colorizer-face-fill)))
        ;; Point enters ov2 -> ov2 outlined, ov1 filled.
        (goto-char (overlay-start ov2))
        (eglot-colorizer--sync-point)
        (should (equal (overlay-get ov1 'face)
                       (overlay-get ov1 'eglot-colorizer-face-fill)))
        (should (equal (overlay-get ov2 'face)
                       (overlay-get ov2 'eglot-colorizer-face-box)))))))

;;; Async ordering, retries, narrowing, and theme changes

(ert-deftest eglot-colorizer-drops-stale-replies ()
  (let ((callbacks nil)
        (eglot-colorizer-reveal-at-point nil)
        (eglot-colorizer-backdrop "#000000")
        (c-old (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0))
        (c-new (eglot-colorizer-test--color-info 0 0 10 0.0 1.0 0.0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (push cb callbacks))
      (insert "bg-red-500")
      (eglot-colorizer-mode 1)
      (eglot-colorizer-refresh)
      (should (= (length callbacks) 2))
      (let ((cb-new (nth 0 callbacks))
            (cb-old (nth 1 callbacks)))
        ;; Newer response arrives first.
        (funcall cb-new (vector c-new))
        (should (equal (overlay-get (car (eglot-colorizer-test--overlays))
                                    'eglot-colorizer-color)
                       "#00ff00"))
        ;; Older response arrives late and must be ignored.
        (funcall cb-old (vector c-old))
        (should (equal (overlay-get (car (eglot-colorizer-test--overlays))
                                    'eglot-colorizer-color)
                       "#00ff00"))))))

(ert-deftest eglot-colorizer-edit-invalidates-in-flight-response ()
  (let ((red (eglot-colorizer-test--color-info 0 0 7 1 0 0))
        (shifted (eglot-colorizer-test--color-info 0 7 14 1 0 0))
        callback)
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (setq callback cb))
      (insert "#ff0000")
      (eglot-colorizer-mode 1)
      (goto-char (point-min))
      (insert "prefix ")
      ;; The reply arrives before the idle timer sends the next request.
      (funcall callback (vector red))
      (should-not (eglot-colorizer-test--overlays))
      (eglot-colorizer-refresh)
      (should-not eglot-colorizer--timer)
      ;; Fontification does not change LSP positions.
      (put-text-property 1 3 'face 'bold)
      (funcall callback (vector shifted))
      (should (= 8 (overlay-start (car (eglot-colorizer-test--overlays))))))))

(ert-deftest eglot-colorizer-rejects-replaced-server ()
  (let (callback)
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (setq callback cb))
      (insert "#ff0000")
      (eglot-colorizer-mode 1)
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () 'replacement)))
        (funcall callback (vector (eglot-colorizer-test--color-info 0 0 7 1 0 0))))
      (should-not (eglot-colorizer-test--overlays)))))

(ert-deftest eglot-colorizer-startup-coalesces-slow-requests ()
  (let ((red (eglot-colorizer-test--color-info 0 0 7 1 0 0))
        callbacks retries)
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (push cb callbacks))
      (let ((eglot-colorizer-startup-delays '(1 2 3)))
        (cl-letf (((symbol-function 'run-with-timer)
                   (lambda (_delay _repeat fn &rest args)
                     (push (lambda () (apply fn args)) retries))))
          (insert "#ff0000")
          (eglot-colorizer-mode 1)
          (should (= 3 (length retries)))
          (funcall (pop retries))
          (funcall (pop retries))
          (should (= 1 (length callbacks)))
          (funcall (car callbacks) [])
          (should (= 2 (length callbacks)))
          (funcall (pop retries))
          (funcall (car callbacks) (vector red))
          (should (= 2 (length callbacks)))
          (should (eglot-colorizer-test--overlays)))))))

(ert-deftest eglot-colorizer-immediate-result-skips-retries ()
  (let ((red (eglot-colorizer-test--color-info 0 0 7 1 0 0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (funcall cb (vector red)))
      (let ((eglot-colorizer-startup-delays '(60)))
        (insert "#ff0000")
        (eglot-colorizer-mode 1)
        (should-not eglot-colorizer--startup-timers)))))

(ert-deftest eglot-colorizer-startup-delays-per-buffer ()
  (eglot-colorizer-test--with-mock-eglot t #'ignore
    (let ((eglot-colorizer-startup-delays
           (lambda () (when (eq (eglot-current-server) 'mock-server) '(60)))))
      (eglot-colorizer-mode 1)
      (should (= (length eglot-colorizer--startup-timers) 1)))))

(ert-deftest eglot-colorizer-idle-refresh-waits-for-busy-server ()
  (let (callbacks idle)
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (push cb callbacks))
      (insert "#ff0000")
      (eglot-colorizer-mode 1)
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_delay _repeat fn &rest args)
                   (setq idle (lambda () (apply fn args))))))
        (goto-char 1)
        (insert "prefix ")
        (funcall idle))
      (should (= 1 (length callbacks)))
      (funcall (car callbacks) (vector (eglot-colorizer-test--color-info 0 0 7 1 0 0)))
      (should-not (eglot-colorizer-test--overlays))
      (should (= 2 (length callbacks)))
      (funcall (car callbacks) (vector (eglot-colorizer-test--color-info 0 7 14 1 0 0)))
      (should (= 8 (overlay-start (car (eglot-colorizer-test--overlays))))))))

(ert-deftest eglot-colorizer-failed-request-releases-queued-refresh ()
  (eglot-colorizer-test--with-mock-eglot t #'ignore
    (let (requests)
      (cl-letf (((symbol-function 'jsonrpc-async-request)
                 (lambda (_s _m _p &rest opts) (push opts requests))))
        (eglot-colorizer-mode 1)
        (eglot-colorizer--maybe-refresh (current-buffer))
        (should (= 1 (length requests)))
        (funcall (plist-get (car requests) :error-fn) '(:message "busy"))
        (should (= 2 (length requests)))
        (eglot-colorizer--maybe-refresh (current-buffer))
        (funcall (plist-get (car requests) :timeout-fn))
        (should (= 3 (length requests)))
        (eglot-colorizer--maybe-refresh (current-buffer))
        (eglot-colorizer-mode -1)
        (funcall (plist-get (car requests) :timeout-fn))
        (should (= 3 (length requests)))))))

(ert-deftest eglot-colorizer-startup-retries-cancel-on-results ()
  (let ((cb nil)
        (c1 (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p success-fn) (setq cb success-fn))
      (let ((eglot-colorizer-startup-delays '(60 120)))
        (insert "bg-red-500")
        (eglot-colorizer-mode 1)
        (should (= (length eglot-colorizer--startup-timers) 2))
        ;; Empty response keeps startup retries scheduled.
        (funcall cb [])
        (should (= (length eglot-colorizer--startup-timers) 2))
        ;; Non-empty response cancels remaining startup retries.
        (eglot-colorizer-refresh)
        (funcall cb (vector c1))
        (should (null eglot-colorizer--startup-timers))))))

(ert-deftest eglot-colorizer-narrowed-buffer ()
  (let ((eglot-colorizer-reveal-at-point nil)
        (eglot-colorizer-backdrop "#000000")
        (c1 (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0))
        (c2 (eglot-colorizer-test--color-info 1 0 11 0.0 0.0 1.0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (funcall cb (vector c1 c2)))
      (insert "bg-red-500\nbg-blue-500\n")
      ;; Narrow to line 2 only.
      (goto-char (point-min))
      (forward-line 1)
      (narrow-to-region (point) (point-max))
      (eglot-colorizer-mode 1)
      (let ((ovs (eglot-colorizer-test--overlays)))
        (should (= (length ovs) 2))
        (save-restriction
          (widen)
          (should (equal (buffer-substring (overlay-start (nth 0 ovs))
                                           (overlay-end (nth 0 ovs)))
                         "bg-red-500"))
          (should (equal (buffer-substring (overlay-start (nth 1 ovs))
                                           (overlay-end (nth 1 ovs)))
                         "bg-blue-500"))))
      ;; Disabling while still narrowed clears all overlays, even outside restriction.
      (eglot-colorizer-mode -1)
      (should (null (eglot-colorizer-test--overlays))))))

(ert-deftest eglot-colorizer-theme-change-reblends ()
  (let ((fake-bg "#000000")
        (eglot-colorizer-reveal-at-point nil)
        (eglot-colorizer-backdrop nil)
        (c1 (eglot-colorizer-test--color-info 0 0 11 1.0 1.0 1.0 0.5)))
    (cl-letf (((symbol-function 'face-background)
               (lambda (&rest _) fake-bg)))
      (eglot-colorizer-test--with-mock-eglot t
          (lambda (_s _m _p cb) (funcall cb (vector c1)))
        (insert "bg-white/50")
        (eglot-colorizer-mode 1)
        (should (equal (overlay-get (car (eglot-colorizer-test--overlays))
                                    'eglot-colorizer-color)
                       "#808080"))
        ;; Simulate switching to a white theme -> 50% white over white = #ffffff.
        (setq fake-bg "#ffffff")
        (eglot-colorizer--on-theme-change 'mock-theme)
        (should (equal (overlay-get (car (eglot-colorizer-test--overlays))
                                    'eglot-colorizer-color)
                       "#ffffff"))))))

(ert-deftest eglot-colorizer-setopt-rerenders-live ()
  (let ((orig-style eglot-colorizer-style)
        (orig-prio eglot-colorizer-overlay-priority)
        (eglot-colorizer-reveal-at-point nil)
        (eglot-colorizer-backdrop "#000000")
        (c1 (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0)))
    (unwind-protect
        (eglot-colorizer-test--with-mock-eglot t
            (lambda (_s _m _p cb) (funcall cb (vector c1)))
          (insert "bg-red-500")
          (eglot-colorizer-mode 1)
          (let ((ov (car (eglot-colorizer-test--overlays))))
            (should (equal (overlay-get ov 'face)
                           '(:background "#ff0000" :foreground "#000000")))
            (setopt eglot-colorizer-style 'swatch
                    eglot-colorizer-overlay-priority 42)
            (should-not (overlay-get ov 'face))
            (should (stringp (overlay-get ov 'before-string)))
            (should (= (overlay-get ov 'priority) 42))
            (setopt eglot-colorizer-overlay-priority nil)
            (should-not (overlay-get ov 'priority))))
      (setopt eglot-colorizer-style orig-style
              eglot-colorizer-overlay-priority orig-prio))))

;;; Global mode and eligibility tests

(ert-deftest eglot-colorizer-eligibility ()
  (eglot-colorizer-test--with-mock-eglot t #'ignore
    (let ((eglot-colorizer-modes t))
      (should (eglot-colorizer--eligible-p)))
    (let ((eglot-colorizer-modes '(text-mode)))
      (fundamental-mode)
      (should-not (eglot-colorizer--eligible-p))
      (text-mode)
      (should (eglot-colorizer--eligible-p)))
    (let ((eglot-colorizer-modes (lambda () (string-prefix-p "ok" (buffer-name)))))
      (should-not (eglot-colorizer--eligible-p))))
  ;; Incapable server is never eligible.
  (eglot-colorizer-test--with-mock-eglot nil #'ignore
    (let ((eglot-colorizer-modes t))
      (should-not (eglot-colorizer--eligible-p)))))

(ert-deftest eglot-colorizer-kill-last-buffer-removes-theme-hook ()
  (skip-unless (boundp 'enable-theme-functions))
  ;; `with-temp-buffer' suppresses kill-buffer-hook on recent Emacs.
  (let ((enable-theme-functions nil)
        (eglot-colorizer-startup-delays nil)
        (a (generate-new-buffer " *colorizer-a*"))
        (b (generate-new-buffer " *colorizer-b*")))
    (unwind-protect
        (progn
          (with-current-buffer a (eglot-colorizer-mode 1))
          (with-current-buffer b (eglot-colorizer-mode 1))
          (kill-buffer a)
          (should (memq #'eglot-colorizer--on-theme-change enable-theme-functions))
          (kill-buffer b)
          (should-not (memq #'eglot-colorizer--on-theme-change enable-theme-functions)))
      (when (buffer-live-p a) (kill-buffer a))
      (when (buffer-live-p b) (kill-buffer b)))))

(ert-deftest eglot-colorizer-change-major-mode-cleans-up ()
  (let ((red (eglot-colorizer-test--color-info 0 0 7 1 0 0)))
    (eglot-colorizer-test--with-mock-eglot t
        (lambda (_s _m _p cb) (funcall cb (vector red)))
      (insert "#ff0000")
      (eglot-colorizer-mode 1)
      (should (eglot-colorizer-test--overlays))
      (text-mode)
      (should-not eglot-colorizer-mode)
      (should-not (eglot-colorizer-test--overlays)))))

(ert-deftest eglot-colorizer-managed-mode-lifecycle ()
  (let ((managed t)
        (eglot-colorizer-startup-delays nil)
        (eglot-colorizer-modes t)
        (c1 (eglot-colorizer-test--color-info 0 0 10 1.0 0.0 0.0)))
    (with-temp-buffer
      (insert "bg-red-500")
      (cl-letf (((symbol-function 'eglot-current-server)
                 (lambda () (when managed 'mock-server)))
                ((symbol-function 'eglot-managed-p)
                 (lambda () managed))
                ((symbol-function 'eglot-colorizer--capable-p)
                 (lambda () managed))
                ((symbol-function 'eglot--signal-textDocument/didChange)
                 #'ignore)
                ((symbol-function 'eglot--TextDocumentIdentifier)
                 (lambda () '(:uri "file:///tmp/test.tsx")))
                ((symbol-function 'jsonrpc-async-request)
                 (lambda (_s _m _p &rest kwargs)
                   (funcall (plist-get kwargs :success-fn) (vector c1)))))
        (unwind-protect
            (progn
              (eglot-colorizer--managed-mode-hook)
              (should eglot-colorizer-mode)
              (should (= (length (eglot-colorizer-test--overlays)) 1))
              ;; Detaching Eglot disables the mode and removes overlays, even if
              ;; only `eglot--managed-mode-hook' fires (Emacs 29.1 bundled Eglot).
              (setq managed nil)
              (with-suppressed-warnings ((obsolete eglot--managed-mode-hook))
                (run-hooks 'eglot--managed-mode-hook))
              (should-not eglot-colorizer-mode)
              (should (null (eglot-colorizer-test--overlays))))
          (when eglot-colorizer-mode
            (eglot-colorizer-mode -1)))))))

;;; Live Eglot integration test

(defconst eglot-colorizer-test--mock-server
  (expand-file-name
   "mock-color-lsp.py"
   (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "Path to the minimal stdio LSP color server used by live integration tests.")

(ert-deftest eglot-colorizer-live-eglot ()
  "Exercise a real Eglot connection end to end against `mock-color-lsp.py'."
  (skip-unless (and (executable-find "python3")
                    (file-exists-p eglot-colorizer-test--mock-server)))
  (let* ((root (file-name-as-directory (make-temp-file "eglot-colorizer-" t)))
         (file (expand-file-name "palette.txt" root))
         (eglot-sync-connect t)
         (eglot-autoshutdown t)
         (eglot-colorizer-startup-delays nil)
         (eglot-colorizer-reveal-at-point nil)
         (eglot-colorizer-backdrop "#000000")
         (eglot-colorizer-modes t)
         (eglot-server-programs
          `((text-mode . ("python3" ,eglot-colorizer-test--mock-server))))
         (project-find-functions (list (lambda (_) (cons 'transient root))))
         (was-global global-eglot-colorizer-mode)
         buf)
    (with-temp-file file (insert "primary: #ff0000;\n"))
    (unwind-protect
        (progn
          (global-eglot-colorizer-mode 1)
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (text-mode)
            (call-interactively #'eglot)
            (should (eglot-managed-p))
            (should eglot-colorizer-mode)
            (with-timeout (5 (ert-fail "Timed out waiting for initial colors"))
              (while (null (eglot-colorizer-test--overlays))
                (accept-process-output nil 0.05)))
            (let ((ov (car (eglot-colorizer-test--overlays))))
              (should (equal (buffer-substring (overlay-start ov) (overlay-end ov))
                             "#ff0000"))
              (should (equal (overlay-get ov 'eglot-colorizer-color) "#ff0000")))
            ;; Edit buffer and refresh to verify didChange + updated documentColor.
            (goto-char (point-min))
            (search-forward "#ff0000")
            (replace-match "#00ff00")
            (eglot-colorizer-refresh)
            (with-timeout (5 (ert-fail "Timed out waiting for updated colors"))
              (while (not (equal (overlay-get (car (eglot-colorizer-test--overlays))
                                              'eglot-colorizer-color)
                                 "#00ff00"))
                (accept-process-output nil 0.05)))
            ;; Shutting down Eglot must disable the mode and clear overlays.
            (eglot-shutdown (eglot-current-server))
            (should-not (eglot-managed-p))
            (should-not eglot-colorizer-mode)
            (should (null (eglot-colorizer-test--overlays)))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (eglot-current-server)
            (ignore-errors (eglot-shutdown (eglot-current-server))))
          (set-buffer-modified-p nil))
        (kill-buffer buf))
      (unless was-global
        (global-eglot-colorizer-mode -1))
      (delete-directory root t))))

(provide 'eglot-colorizer-test)
;;; eglot-colorizer-test.el ends here
