(eval-when-compile (require 'cl-lib))
(require 'org) ;; for user-emacs-directory

(declare-function org-notify-todo-list "org-notify")
(declare-function org-notify-on-action "org-notify")

(defgroup org-notify-snooze nil
  "Snooze and expiry extensions for org-notify."
  :group 'org-notify)

(defcustom org-notify-snooze-expire-after-seconds nil
  "If non-nil, suppress notifications once an item is overdue by this many seconds.
Example: 86400 (1 day). Nil = never auto-expire."
  :type '(choice (const :tag "Never expire" nil)
                 (integer :tag "Seconds")))

(defcustom org-notify-snooze-persist-file
  (expand-file-name "org-notify-snooze.data" user-emacs-directory)
  "File used to persist snooze-until table across sessions, if enabled."
  :type 'file)

(defcustom org-notify-snooze-persist t
  "When non-nil, save/restore snooze state across Emacs sessions."
  :type 'boolean)

(defvar org-notify-snooze--until (make-hash-table :test 'equal)
  "UID -> UNIX time until which notifications are snoozed.")

(defun org-notify-snooze--save ()
  (when org-notify-snooze-persist
    (with-temp-file org-notify-snooze-persist-file
      (let ((print-length nil) (print-level nil))
        (prin1
         (cl-loop for k being the hash-keys of org-notify-snooze--until
                  using (hash-values v)
                  collect (cons k v))
         (current-buffer))))))

(defun org-notify-snooze--load ()
  (when (and org-notify-snooze-persist
             (file-readable-p org-notify-snooze-persist-file))
    (condition-case _
        (let ((data (with-temp-buffer
                      (insert-file-contents org-notify-snooze-persist-file)
                      (read (current-buffer)))))
          (setq org-notify-snooze--until (make-hash-table :test 'equal))
          (dolist (kv data)
            (puthash (car kv) (cdr kv) org-notify-snooze--until)))
      (error (message "org-notify-snooze: failed to load snoozes")))))

(defun org-notify-snooze--set (uid seconds &optional heading)
  (puthash uid (+ (float-time) seconds) org-notify-snooze--until)
  (when heading
    (message "Snoozed \"%s\" for %d min" heading (/ seconds 60)))
  (org-notify-snooze--save))

(defun org-notify-snooze--active-p (uid now)
  (let ((till (gethash uid org-notify-snooze--until)))
    (when till
      (if (>= now till)
          (progn (remhash uid org-notify-snooze--until)
                 (org-notify-snooze--save)
                 nil)
        t))))

(with-eval-after-load 'org-notify
  ;; 1) Add new snooze actions to the standard UI
  (when (boundp 'org-notify-actions)
    (setq org-notify-actions
          (append org-notify-actions
                  '("snooze10" "snooze 10 min"
                    "snooze60" "snooze 1 hour"))))

  ;; 2) Intercept action clicks
  (advice-add
   'org-notify-on-action :around
   (lambda (orig plist key)
     (let ((uid (plist-get plist :uid))
           (heading (plist-get plist :heading)))
       (pcase key
         ("snooze10" (org-notify-snooze--set uid (* 10 60) heading))
         ("snooze60" (org-notify-snooze--set uid (* 60 60) heading))
         (_ (funcall orig plist key))))))

  ;; 3) Filter todos: skip snoozed/expired
  (advice-add
   'org-notify-todo-list :filter-return
   (lambda (todos)
     (let ((now (float-time))
           (expire org-notify-snooze-expire-after-seconds)
           out)
       (dolist (td todos)
         (let* ((uid (plist-get td :uid))
                (secs-until (plist-get td :deadline))
                (overdue (and secs-until (< secs-until 0) (- secs-until))))
           (unless (or (org-notify-snooze--active-p uid now)
                       (and expire overdue (> overdue expire)))
             (push td out))))
       (nreverse out)))))

  ;; 4) Persistence
  (org-notify-snooze--load)
  (add-hook 'kill-emacs-hook #'org-notify-snooze--save)))

(provide 'org-notify-snooze)
;;; org-notify-snooze.el ends here
