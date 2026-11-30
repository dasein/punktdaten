;; Startup speed, annoyance suppression
(setq gc-cons-threshold 10000000)
(setq inhibit-startup-message t)
(setq byte-compile-warnings '(not obsolete))
(setq warning-suppress-log-types
      '((comp) (bytecomp) (files missing-lexbind-cookie)))
(setq native-comp-async-report-warnings-errors 'silent)
(setq inhibit-startup-echo-area-message (user-login-name))

;; Don't show the startup screen and disable menu
(menu-bar-mode -1)


;; Startup time
(defun efs/display-startup-time ()
  (message
   "Emacs loaded in %s with %d garbage collections."
   (format
    "%.2f seconds"
    (float-time
     (time-subtract after-init-time before-init-time)))
   gcs-done))

(add-hook 'emacs-startup-hook #'efs/display-startup-time)
