(defcustom kcats-babel-executable "kcats"
  "Location of the kcats binary."
  :type 'string
  :group 'kcats-babel)

(defcustom kcats-babel-prompt-seconds 2.0
  "Seconds to wait before showing `*kcats-output*' and asking whether to kill
a still-running kcats process (e.g. a suspected infinite loop)."
  :type 'number
  :group 'kcats-babel)

(defcustom kcats-kill-buffer-on-success t
  "Whether to automatically kill `*kcats-output*' when the process completes."
  :type 'boolean
  :group 'kcats-babel)

(defun kcats-babel--extract-output (buf)
  "Extract clean kcats stdout from BUF, stripping header and sentinel footer."
  (if (not (buffer-live-p buf))
      ""
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-min))
        (when (looking-at "Running kcats\\.\\.\\.\n\n")
          (goto-char (match-end 0)))
        (let ((start (point))
              (end (progn
                     (goto-char (point-max))
                     (if (re-search-backward "^--- Process " nil t)
                         (match-beginning 0)
                       (point-max)))))
          (string-trim (buffer-substring-no-properties start end)))))))

(defun org-babel-execute:kcats (body params)
  "Execute a block of kcats code with org-babel.
- Supports `:db /path/to/graph.db' header argument (`KCATS_DB').
- Runs silently if finished within `kcats-babel-prompt-seconds' (default 2.0s).
- If still running after 2.0s (or interrupted with `C-g'), shows `*kcats-output*'
  and lets you kill infinite loops cleanly without hanging Emacs."
  (let* ((db-param (cdr (assq :db params)))
         (timeout-param (cdr (assq :timeout params)))
         (prompt-after (if timeout-param
                           (if (numberp timeout-param)
                               timeout-param
                             (string-to-number (format "%s" timeout-param)))
                         kcats-babel-prompt-seconds))
         (keep-buffer (equal (cdr (assq :keep-buffer params)) "yes"))
         (kill-on-done (and (not keep-buffer) kcats-kill-buffer-on-success))
         (executable (or (executable-find kcats-babel-executable)
                         kcats-babel-executable))
         (process-environment
          (if db-param
              (cons (concat "KCATS_DB=" (expand-file-name db-param))
                    process-environment)
            process-environment)))
    (if noninteractive
        (with-temp-buffer
          (call-process executable nil t nil "-p" body)
          (string-trim (buffer-string)))
      (let ((output-buffer-name "*kcats-output*"))
        (when (get-buffer output-buffer-name)
          (let ((old-proc (get-buffer-process output-buffer-name)))
            (when (and old-proc (process-live-p old-proc))
              (set-process-query-on-exit-flag old-proc nil)
              (delete-process old-proc)))
          (kill-buffer output-buffer-name))
        (let* ((output-buffer (generate-new-buffer output-buffer-name))
               (start-time (float-time))
               (next-prompt-at (+ start-time prompt-after))
               (interrupted nil)
               (process nil))
          (with-current-buffer output-buffer
            (erase-buffer)
            (insert "Running kcats...\n\n"))
          (setq process
                (make-process
                 :name "kcats-process"
                 :buffer output-buffer
                 :command (list executable "-p" body)
                 :connection-type 'pipe
                 :noquery t
                 :sentinel (lambda (proc event)
                             (when (buffer-live-p (process-buffer proc))
                               (with-current-buffer (process-buffer proc)
                                 (let ((inhibit-read-only t))
                                   (goto-char (point-max))
                                   (insert (format "\n\n--- Process %s ---\n"
                                                   (string-trim event)))))))
                 :filter (lambda (proc output-str)
                           (when (buffer-live-p (process-buffer proc))
                             (with-current-buffer (process-buffer proc)
                               (let ((inhibit-read-only t))
                                 (goto-char (point-max))
                                 (insert output-str)))))))
          ;; Never let Emacs nag with its built-in "Buffer has a running process" dialog
          (set-process-query-on-exit-flag process nil)

          (condition-case nil
              (let ((inhibit-quit nil))
                (while (process-live-p process)
                  (accept-process-output process 0.05)
                  (when (and (process-live-p process)
                             (> prompt-after 0)
                             (>= (float-time) next-prompt-at))
                    (display-buffer output-buffer)
                    (let ((elapsed (- (float-time) start-time)))
                      (if (y-or-n-p
                           (format "kcats still running (%.1fs) — kill it? " elapsed))
                          (progn
                            (setq interrupted t)
                            (interrupt-process process)
                            (delete-process process))
                        ;; User chose to keep waiting; double the next check interval
                        (setq next-prompt-at (+ (float-time) (max prompt-after 5.0))))))))
            (quit
             (setq interrupted t)
             (when (process-live-p process)
               (interrupt-process process)
               (delete-process process))))

          ;; Drain any final buffered output right after process exit
          (accept-process-output nil 0.01)

          (let ((final-output (kcats-babel--extract-output output-buffer)))
            (when (and kill-on-done (buffer-live-p output-buffer))
              (kill-buffer output-buffer))
            (if (and interrupted (string-empty-p final-output))
                ";; [Interrupted]"
              final-output)))))))

(provide 'ob-kcats)
