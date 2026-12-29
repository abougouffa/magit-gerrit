;;; magit-gerrit-repotool-test.el --- Tests for magit-gerrit-repotool  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Abdelhak Bougouffa

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;;; Commentary:

;; Run with "make test".  The tests using a repo client are skipped when
;; the package magit-repotool is not available.  The client "client" is
;; made without repo: its projects have the Git configuration written by
;; "repo sync", and `magit-repotool-executable' is test/fake-repo.

;;; Code:

(require 'ert)
(require 'magit-gerrit-test)
(require 'magit-gerrit-repotool)

(defvar magit-repotool-executable)
(defvar magit-repotool-display-process-buffer)

(defconst magit-gerrit-repotool-test--manifest
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<manifest>
  <remote name=\"corp\" fetch=\"https://mirror.example.com\" review=\"ssh://review.example.com:29418\"/>
  <remote name=\"ext\" fetch=\"https://ext.example.org\" review=\"https://ext.example.org/r/\" revision=\"dev\"/>
  <remote name=\"none\" fetch=\"https://mirror.example.com\"/>
  <default remote=\"corp\" revision=\"refs/heads/main\"/>
  <project name=\"foo/bar\" path=\"apps/bar\"/>
  <project name=\"foo/bar\" path=\"apps/stable\" revision=\"stable-1.0\"/>
  <project name=\"core/lib\" path=\"lib\" remote=\"ext\">
    <project name=\"sub\" path=\"third/sub\" revision=\"0123456789\" upstream=\"next\"/>
  </project>
  <project name=\"plain\" remote=\"none\"/>
</manifest>")

(defun magit-gerrit-repotool-test--client ()
  "Return the root of the test client, creating it if needed."
  (let ((root (magit-gerrit-test--dir 'client)))
    (unless (file-directory-p root)
      (pcase-dolist (`(,path ,name ,remote ,review)
                     '(("apps/bar" "foo/bar" "corp" "ssh://review.example.com:29418")
                       ("apps/stable" "foo/bar" "corp" "ssh://review.example.com:29418")
                       ("lib" "core/lib" "ext" "https://ext.example.org/r/")
                       ("plain" "plain" "none" nil)
                       (".repo/manifests" "manifests" "origin" nil)))
        (let ((dir (file-name-as-directory (expand-file-name path root))))
          (make-directory dir t)
          (magit-gerrit-test--git dir "init" "-q" "-b" "main")
          (magit-gerrit-test--git dir "config" "user.email" "tester@example.com")
          (magit-gerrit-test--git dir "commit" "-q" "--allow-empty" "-m" "init")
          ;; A remote named "gerrit" doesn't take precedence
          (magit-gerrit-test--git dir "remote" "add" "gerrit" "https://wrong.example.com/wrong")
          (magit-gerrit-test--git dir "remote" "add" remote
                                  (concat "https://mirror.example.com/mirrors/" name))
          (magit-gerrit-test--git dir "config" (format "remote.%s.projectname" remote) name)
          (when review
            (magit-gerrit-test--git dir "config" (format "remote.%s.review" remote) review))))
      (write-region magit-gerrit-repotool-test--manifest nil
                    (expand-file-name ".repo/manifests/default.xml" root) nil 'silent))
    root))

(defmacro magit-gerrit-repotool-test--with-client (&rest body)
  "Run BODY in the test client, `root', with the integration enabled."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (require 'magit-repotool nil t))
     (let* ((root (magit-gerrit-repotool-test--client))
            (default-directory root)
            (magit-repotool-executable (expand-file-name "fake-repo" magit-gerrit-test--source-dir))
            (magit-repotool-display-process-buffer nil))
       (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 140)))
         (unwind-protect
             (progn (magit-gerrit-repotool-mode 1)
                    ,@body)
           (magit-gerrit-repotool-mode -1)
           (dolist (hook '(magit-status-mode-hook magit-log-mode-hook magit-revision-mode-hook))
             (remove-hook hook #'magit-gerrit-check-enable))
           ;; Don't let the next tests refresh the buffers of the client
           (dolist (buffer (buffer-list))
             (when (and (buffer-live-p buffer)
                        (string-prefix-p root (buffer-local-value 'default-directory buffer))
                        (with-current-buffer buffer (derived-mode-p 'magit-section-mode)))
               (kill-buffer buffer))))))))

(defun magit-gerrit-repotool-test--last-repo-call (command)
  "Wait for the end of repo COMMAND, return its last command line."
  (let (call)
    (magit-gerrit-test--wait-for
     (lambda ()
       (and (not (seq-some (lambda (p) (string-prefix-p "repo " (process-name p))) (process-list)))
            (with-temp-buffer
              (insert-file-contents (magit-gerrit-test--state "repo.log"))
              (setq call (seq-find (lambda (args) (equal (car args) command))
                                   (reverse (mapcar (lambda (line) (json-parse-string line :array-type 'list))
                                                    (split-string (buffer-string) "\n" t)))))))))
    call))

(defun magit-gerrit-repotool-test--run (command)
  "Run COMMAND like the command loop does."
  (setq this-command command)
  (run-hooks 'pre-command-hook)
  (call-interactively command))

(defmacro magit-gerrit-repotool-test--in-changes (&rest body)
  "Run BODY in the buffer of the changes of the test client."
  (declare (indent 0) (debug t))
  `(progn
     ;; There is no REST server
     (cl-letf (((symbol-function 'magit-gerrit-rest--retrieve) (lambda (&rest _) (cons 0 "offline")))
               ((symbol-function 'url-retrieve) (lambda (&rest _) (error "Offline"))))
       (magit-gerrit-repotool-changes)
       (with-current-buffer (magit-gerrit-repotool--buffer-name root)
         (magit-gerrit-test--wait-for
          (lambda () (not (string-search "Loading..." (buffer-string)))))
         ,@body))))

(ert-deftest magit-gerrit-repotool-test-parse-review ()
  (pcase-dolist (`(,review . ,url)
                 '(("review.example.com" . "https://review.example.com")
                   ("review.example.com:8443" . "https://review.example.com:8443")
                   ("https://example.com/r/" . "https://example.com/r")
                   ("http://example.com/Gerrit" . "http://example.com")
                   ("https://example.com/ssh_info" . "https://example.com")
                   ("persistent-https://example.com" . "https://example.com")
                   ("ssh://me@example.com:29418/" . "ssh://me@example.com:29418")
                   ("sso://team" . nil)))
    (should (equal (magit-gerrit-repotool--parse-review review) url))))

(ert-deftest magit-gerrit-repotool-test-ssh-server ()
  (let ((config '(("user.email" . "jane.doe@example.com") ("review.r.username" . "jane"))))
    (should (equal (magit-gerrit-repotool--ssh-server "ssh://me@h:1234/p" "r" config) '("me@h" . 1234)))
    (should (equal (magit-gerrit-repotool--ssh-server "ssh://h/p" "r" config) '("jane@h" . 29418)))
    (should (equal (magit-gerrit-repotool--ssh-server "ssh://h/p" "s" config) '("jane.doe@h" . 29418)))
    (should-not (magit-gerrit-repotool--ssh-server "https://h/p" "r" config))
    (should-not (magit-gerrit-repotool--ssh-server "ssh://h/p" "r" nil))))

(ert-deftest magit-gerrit-repotool-test-choose-backend ()
  (cl-flet ((choose (review remote-url)
              (with-temp-buffer
                (magit-gerrit-repotool--configure-backend review remote-url '(("user.email" . "me@x")))
                (list magit-gerrit-backend magit-gerrit-ssh-creds magit-gerrit-rest-url))))
    ;; Fetched from Gerrit's SSH port, the manifest has no user
    (should (equal (choose "https://h" "ssh://h:29418/p") '(ssh "me@h" nil)))
    ;; Not fetched from Gerrit
    (should (equal (choose "https://h/r" "https://mirror/p") '(rest nil "https://h/r")))
    (should (equal (choose "https://h/r" "ssh://mirror:22/p") '(rest nil "https://h/r")))
    ;; The configuration of the user takes precedence
    (let ((magit-gerrit-rest-hosts '(("h" . "https://h/gerrit"))))
      (should (equal (choose "ssh://h:29418" "ssh://h:29418/p") '(rest nil "https://h/gerrit")))
      (let ((magit-gerrit-auto-backends '(ssh rest)))
        (should (equal (choose "ssh://h:29418" "ssh://h:29418/p") '(ssh "me@h" nil)))))))

(ert-deftest magit-gerrit-repotool-test-parse-manifest ()
  (should (equal (mapcar (lambda (project)
                           (list (magit-gerrit-repotool-project-path project)
                                 (magit-gerrit-repotool-project-name project)
                                 (magit-gerrit-repotool-project-review project)
                                 (magit-gerrit-repotool-project-branch project)))
                         (magit-gerrit-repotool--parse-manifest magit-gerrit-repotool-test--manifest))
                 '(("apps/bar" "foo/bar" "ssh://review.example.com:29418" "main")
                   ("apps/stable" "foo/bar" "ssh://review.example.com:29418" "stable-1.0")
                   ("lib" "core/lib" "https://ext.example.org/r/" "dev")
                   ("lib/third/sub" "core/lib/sub" "ssh://review.example.com:29418" "next")))))

(ert-deftest magit-gerrit-repotool-test-query-terms ()
  (let ((projects (mapcar (lambda (name) (magit-gerrit-repotool-project-create :name name))
                          '("a" "b" "a"))))
    (should (equal (magit-gerrit-repotool--query-terms "x OR y" projects)
                   '("(project:a OR project:b)" "(x OR y)")))
    (let ((magit-gerrit-repotool-max-query-projects 1))
      (should (equal (magit-gerrit-repotool--query-terms "x" projects) '("(x)"))))))

(ert-deftest magit-gerrit-repotool-test-upload-args ()
  (should (equal (magit-gerrit-repotool--upload-args
                  '("--branch=dev" "--topic=t" "--hashtag=a,b" "--reviewers=x,y" "--cc=z" "--wip"
                    "--message=Hello, you" "--notify=NONE" "--private"))
                 '("--dest=dev" "--topic=t" "--hashtag=a,b" "--reviewers=x,y" "--cc=z" "--wip"
                   "--patchset-description=Hello, you" "--no-emails" "--private")))
  (should (equal (magit-gerrit-repotool--upload-args
                  '("--notify=OWNER" "--remove-private" "--publish-comments"))
                 '("--push-option=notify=OWNER" "--push-option=remove-private"
                   "--push-option=publish-comments")))
  (should-error (magit-gerrit-repotool--upload-args '("--signed")) :type 'user-error))

(ert-deftest magit-gerrit-repotool-test-topic-specs ()
  (let ((deps '((1) (2 1) (3 2 1) (4)))
        (change (lambda (number path)
                  `((repotoolPath . ,path) (number . ,number) (currentPatchSet (number . 7))))))
    (cl-letf (((symbol-function 'magit-gerrit--get-change)
               (lambda (number)
                 `((dependsOn . ,(mapcar (lambda (n) `((number . ,n))) (cdr (assoc number deps))))))))
      (let ((changes (list (funcall change 3 "a") (funcall change 1 "a") (funcall change 2 "a")
                           (funcall change 9 "b"))))
        ;; Checking out the last change gets the other ones
        (should (equal (magit-gerrit-repotool--topic-specs "/r/" changes nil)
                       '(("a" "3/7") ("b" "9/7"))))
        (should (equal (magit-gerrit-repotool--topic-specs "/r/" changes '("--cherry-pick"))
                       '(("a" "1/7") ("a" "2/7") ("a" "3/7") ("b" "9/7"))))
        (should (equal (magit-gerrit-repotool--topic-specs "/r/" changes '("--revert"))
                       '(("a" "3/7") ("a" "2/7") ("a" "1/7") ("b" "9/7"))))
        ;; Independent changes can't be checked out together
        (should-error (magit-gerrit-repotool--topic-specs
                       "/r/" (cons (funcall change 4 "a") changes) nil)
                      :type 'user-error)))))

(ert-deftest magit-gerrit-repotool-test-configure ()
  (magit-gerrit-repotool-test--with-client
    (magit-gerrit-auto-enable)
    (with-current-buffer (magit-status-setup-buffer (expand-file-name "apps/bar/" root))
      (should magit-gerrit-mode)
      (should (equal magit-gerrit-remote "corp"))
      (should (equal (magit-gerrit-get-remote-url) "https://mirror.example.com/mirrors/foo/bar"))
      ;; Not the path of the mirror
      (should (equal (magit-gerrit-get-project) "foo/bar"))
      (should (equal (magit-gerrit-backend-key (magit-gerrit-current-backend))
                     "ssh:tester@review.example.com:29418"))
      (should (string-match-p "Reviews \\[status:open\\] (2)" (buffer-string))))
    (with-temp-buffer
      (setq default-directory (expand-file-name "lib/" root))
      (should (magit-gerrit-repotool-configure))
      (should (equal (magit-gerrit-backend-key (magit-gerrit-current-backend))
                     "rest:https://ext.example.org/r:")))
    ;; No review server
    (with-temp-buffer
      (setq default-directory (expand-file-name "plain/" root))
      (should-not (magit-gerrit-repotool-configure))
      (should-not magit-gerrit-force-enable))
    ;; Not in a client
    (with-temp-buffer
      (setq default-directory (magit-gerrit-test--dir 'gerrit))
      (should-not (magit-gerrit-repotool-configure))
      (should (equal magit-gerrit-remote "origin")))))

(ert-deftest magit-gerrit-repotool-test-dir-locals-take-precedence ()
  (magit-gerrit-repotool-test--with-client
    (with-temp-buffer
      (setq default-directory (expand-file-name "apps/bar/" root))
      (setq-local magit-gerrit-ssh-creds "other@host")
      (setq-local magit-gerrit-project "other")
      (magit-gerrit-repotool-configure)
      (should (equal magit-gerrit-ssh-creds "other@host"))
      (should (equal (magit-gerrit-get-project) "other")))))

(ert-deftest magit-gerrit-repotool-test-changes ()
  (magit-gerrit-repotool-test--with-client
    (magit-gerrit-repotool-test--in-changes
      (let ((text (buffer-string)))
        ;; The branch chooses among the checkouts of a project
        (should (string-match-p "^apps/bar (1)\n1234 " text))
        (should (string-match-p "^apps/stable (1)\n1240 " text))
        ;; The failure of a server doesn't hide the other ones
        (should (string-match-p "^https://ext.example.org/r/\n.*Offline" text)))
      (should (equal (magit-gerrit-test--last-argv)
                     '("gerrit" "query" "--format=JSON" "--current-patch-set" "--submit-records"
                       "(project:foo/bar)" "(status:open owner:self)")))
      (magit-gerrit-repotool-toggle-grouping)
      (should (string-match-p "^feat (1)\napps/bar (1)\n1234 " (buffer-string)))
      (should (string-match-p "^No topic (1)\napps/stable (1)\n1240 " (buffer-string))))))

(ert-deftest magit-gerrit-repotool-test-context-follows-point ()
  (magit-gerrit-repotool-test--with-client
    (magit-gerrit-repotool-test--in-changes
      (let ((buffer (current-buffer)))
        (goto-char (point-min))
        (search-forward "1240")
        (should (eq (key-binding (kbd "RET")) 'magit-gerrit-show-change))
        (should (eq (key-binding "_") 'magit-gerrit-dispatch))
        (magit-gerrit-repotool-test--run #'magit-gerrit-abandon-review)
        (should (equal default-directory (expand-file-name "apps/stable/" root)))
        ;; The changes remain visible while they are fetched again
        (should (plist-get (cdar magit-gerrit-repotool--results) :pending))
        (should (looking-at-p ".*Fix the broken thing"))
        ;; The change is shown in its project
        (goto-char (point-min))
        (search-forward "1234")
        (magit-gerrit-repotool-test--run #'magit-gerrit-show-change)
        (with-current-buffer (let ((default-directory (expand-file-name "apps/bar/" root)))
                               (magit-get-mode-buffer 'magit-gerrit-change-mode 1234))
          (should (equal default-directory (expand-file-name "apps/bar/" root)))
          (should (equal (magit-gerrit-get-project) "foo/bar")))
        ;; Outside of the projects, nothing remains of the last one
        (with-current-buffer buffer
          (goto-char (point-min))
          (setq this-command 'magit-gerrit-dispatch)
          (run-hooks 'pre-command-hook)
          (should (equal default-directory (expand-file-name ".repo/manifests/" root)))
          (should-not magit-gerrit-project)
          (should-not (magit-gerrit-current-backend t)))))))

(ert-deftest magit-gerrit-repotool-test-download ()
  (magit-gerrit-repotool-test--with-client
    (magit-gerrit-repotool-test--in-changes
      (goto-char (point-min))
      (search-forward "1240")
      (magit-gerrit-repotool-download '("--cherry-pick"))
      (should (equal (magit-gerrit-repotool-test--last-repo-call "download")
                     '("download" "--cherry-pick" "apps/stable" "1240/1"))))
    ;; From the status buffer of another project
    (let ((change '((number . 1234) (project . "foo/bar") (branch . "main")
                    (currentPatchSet (number . 3))))
          (default-directory (expand-file-name "lib/" root)))
      (cl-letf (((symbol-function 'magit-gerrit-change-at-point) (lambda () change)))
        (magit-gerrit-repotool-download nil)
        (should (equal (magit-gerrit-repotool-test--last-repo-call "download")
                       '("download" "apps/bar" "1234/3")))
        (setf (alist-get 'project change) "unknown")
        (should-error (magit-gerrit-repotool-download nil) :type 'user-error)))))

(ert-deftest magit-gerrit-repotool-test-upload ()
  (magit-gerrit-repotool-test--with-client
    (with-temp-buffer
      (setq default-directory (expand-file-name "apps/bar/" root))
      (magit-gerrit-repotool-upload '("--topic=t" "--branch=dev"))
      (should (equal (magit-gerrit-repotool-test--last-repo-call "upload")
                     '("upload" "--current-branch" "--topic=t" "--dest=dev" "apps/bar")))
      (cl-letf (((symbol-function 'magit-get-current-branch) #'ignore))
        (should-error (magit-gerrit-repotool-upload nil) :type 'user-error))
      (setq default-directory root)
      (should-error (magit-gerrit-repotool-upload nil) :type 'user-error))))

(ert-deftest magit-gerrit-repotool-test-mode ()
  (magit-gerrit-repotool-test--with-client
    (cl-flet ((suffixes ()
                (list (ignore-errors (transient-get-suffix 'magit-gerrit-dispatch "@"))
                      (ignore-errors (transient-get-suffix 'magit-gerrit-push "u"))
                      (ignore-errors (transient-get-suffix 'magit-repotool-dispatch "@")))))
      (should (seq-every-p #'identity (suffixes)))
      (magit-gerrit-repotool-mode -1)
      (should-not (seq-some #'identity (suffixes)))
      (should-not (memq #'magit-gerrit-repotool--configure-safely magit-status-mode-hook)))))

(ert-deftest magit-gerrit-repotool-test-missing-package ()
  (skip-unless (not (require 'magit-repotool nil t)))
  (should-error (magit-gerrit-repotool-mode 1) :type 'user-error)
  (should-not magit-gerrit-repotool-mode))

(provide 'magit-gerrit-repotool-test)

;;; magit-gerrit-repotool-test.el ends here
