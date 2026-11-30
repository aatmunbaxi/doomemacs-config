;;; lisp/setup-email.el -*- lexical-binding: t; -*-
(defun my/pizauth-refresh ()
  "Refresh pizauth credentials and sync remote
and local IMAP instances."
  (interactive)
  (shell-command "pizauth refresh personal && pizauth refresh school"))

;;; * `mu4e' configuration if enabled
(when (modulep! :email mu4e)
  (add-to-list 'load-path "~/.config/emacs/.local/straight/build-31.0.50/mu4e")
  ;; TODO Find a way to make this generic...
  (add-to-list 'load-path "/nix/store/gbv84mrxi3i0l9h0dzv6z65ch88h1xhc-emacs-mu4e-1.12.7/share/emacs/site-lisp/elpa/mu4e-1.12.7/")

  (setopt mu4e-maildir "/Documents/mail/"
         mu4e-get-mail-command "pizauth refresh personal && pizauth refresh school && mbsync --all --config \"/home/aatmun/.config/isyncrc\""
         mail-user-agent 'mu4e-user-agent)

  (setopt +mu4e-gmail-accounts '(("baxiaatmun@gmail.com" . "/personal")
                                ("abaxi@tamu.edu" . "/school")))

  (set-email-account! "baxiaatmun@gmail.com"
                      '((mu4e-sent-folder       . "/personal/sent")
                        (mu4e-drafts-folder     . "/personal/drafts")
                        (mu4e-trash-folder      . "/personal/Trash")
                        (mu4e-refile-folder     . "/personal/all-mail")
                        (smtpmail-smtp-user     . "baxiaatmun@gmail.com")
                        (user-full-name . "Aatmun Baxi"))
                      t)

  (set-email-account! "abaxi@tamu.edu"
                      '((mu4e-sent-folder       . "/school/sent")
                        (mu4e-drafts-folder     . "/school/drafts")
                        (mu4e-trash-folder      . "/school/Trash")
                        (mu4e-refile-folder     . "/school/all-mail")
                        (smtpmail-smtp-user     . "abaxi@tamu.edu")
                        (user-full-name . "Aatmun Baxi"))
                      t))

;;; *  `notmuch'configuration if enabled
(after! notmuch
  (setopt +notmuch-sync-backend 'gmi
         notmuch-show-all-tags-list t
         mail-user-agent 'notmuch-user-agent
         +notmuch-mail-folder '("~/Documents/mail/account.school" "~/Documents/mail/account.personal")

         notmuch-saved-searches
         '((:name "recent inbox" :query "tag:inbox date:1-month-ago..today not tag:trash" :key "i")
           (:name "all inbox" :query "tag:inbox not tag:trash" :key "a")
           (:name "unread" :query "tag:unread" :key "u")
           (:name "personal" :query "tag:inbox and to:baxiaatmun@gmail.com" :key "p")
           (:name "school" :query "tag:inbox and to:abaxi@tamu.edu" :key "S")
           (:name "flagged" :query "tag:flagged" :key "f")
           (:name "sent" :query "tag:sent" :key "s")
           (:name "drafts" :query "tag:draft" :key "d")
           (:name "today" :query "date:today not tag:trash" :key "t"))

         notmuch-tagging-keys '(("a" notmuch-archive-tags "Archive")
                                ("u" notmuch-show-mark-read-tags "Mark read") ("f" ("+flagged") "Flag")
                                ("s" ("+spam" "+trash" "-inbox") "Mark as spam") ("d" ("+trash" "-inbox") "Trash")))

  (defadvice! my/+notmuch-get-sync-command ()
    "Return a shell command string to synchronize your notmuch mail with."
    :override #'+notmuch-get-sync-command
    (let* ((afew-cmd "afew -n -t")
           (sync-cmd
            (pcase +notmuch-sync-backend
              (`gmi
               (if (listp +notmuch-mail-folder)
                   (let ((cmd ""))
                     (cl-loop for dir in +notmuch-mail-folder
                              do
                              (setq cmd (concat cmd "cd " dir " && gmi sync && "))
                              finally return (concat cmd "notmuch new")))
                 (concat "cd " +notmuch-mail-folder " && gmi sync && notmuch new")))
              ((or `mbsync
                   `mbsync-xdg) ; DEPRECATED `mbsync-xdg' is now just `mbsync'
               (format "mbsync %s -a && notmuch new"
                       (if-let* ((config-file
                                  (doom-glob (or (getenv "XDG_CONFIG_HOME")
                                                 "~/.config")
                                             "isync/mbsyncrc")))
                           (format "-c %S" (car config-file))
                         "")))
              (`offlineimap
               "offlineimap && notmuch new")
              ((and (pred stringp) it) it)
              (_ (user-error "Invalid notmuch backend specified: %S"
                             +notmuch-sync-backend)))))
      (if (modulep! :email notmuch +afew)
          (format "%s && %s" sync-cmd afew-cmd)
        sync-cmd)))
  (defadvice! my/notmuch-hello-insert-header ()
    "Insert the notmuch-hello header."
    :override #'notmuch-hello-insert-header
    (when notmuch-show-logo
      (let ((image notmuch-hello-logo))
        ;; The notmuch logo uses transparency. That can display poorly
        ;; when inserting the image into an emacs buffer (black logo on
        ;; a black background), so force the background colour of the
        ;; image. We use a face to represent the colour so that
        ;; `defface' can be used to declare the different possible
        ;; colours, which depend on whether the frame has a light or
        ;; dark background.
        (setq image (cons 'image
			  (append (cdr image)
				  (list :background
				        (face-background
				         'notmuch-hello-logo-background)))))
        (insert-image image))
      (widget-insert "  "))

    (widget-insert "Welcome to ")
    ;; Hack the display of the links used.
    (let ((widget-link-prefix "")
	  (widget-link-suffix ""))
      (widget-create 'link
		     :notify (lambda (&rest _ignore)
			       (browse-url notmuch-hello-url))
		     :help-echo "Visit the notmuch website."
		     "notmuch")
      (widget-insert ". ")
      (widget-insert "You have ")
      (widget-create 'link
		     :notify (lambda (&rest _ignore)
			       (notmuch-hello-update))
		     :help-echo "Refresh"
		     (notmuch-hello-nice-number
		      (string-to-number
		       (car (notmuch--process-lines notmuch-command "count" "--exclude=false")))))
      (widget-insert " messages. That's notmuch mail."))))


;;; * emacs-level configuration
(setopt send-mail-function 'sendmail-send-it
       sendmail-program (executable-find "msmtp")
       mail-specify-envelope-from t
       message-sendmail-envelope-from 'header
       mail-envelope-from 'header)
;;; * org-msg configuration
(use-package! org-msg
  :defer t
  :after (:or notmuch mu4e)
  :config
  (setopt org-msg-options "html-postamble:nil H:5 num:nil ^:{} toc:nil author:nil email:nil \\n:t"
         org-msg-startup "hidestars indent inlineimages"
         org-msg-greeting-fmt "\nHi%s,\n\n"
         org-msg-greeting-name-limit 3
         org-msg-default-alternatives '((new		. (text html))
				        (reply-to-html	. (text html))
				        (reply-to-text	. (text)))
         org-msg-convert-citation t
         org-msg-signature "

 Best,

 #+begin_signature
 --
 Aatmun B
 #+end_signature"))

(after! notmuch
  (org-msg-mode))

(provide 'setup-email)
