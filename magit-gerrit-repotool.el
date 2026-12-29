;;; magit-gerrit-repotool.el --- Gerrit reviews in repo clients  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa
;; URL: https://github.com/abougouffa/magit-gerrit

;; This program is free software; you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details.

;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see http://www.gnu.org/licenses/.

;;; Commentary:

;; Optional integration of magit-gerrit with magit-repotool, for the projects
;; checked out with Google's repo tool.  It needs the magit-repotool package
;; (https://github.com/abougouffa/magit-repotool), magit-gerrit.el doesn't load
;; this file.
;;
;; Setup:
;;
;;   (with-eval-after-load 'magit
;;     (require 'magit-gerrit)
;;     (magit-gerrit-auto-enable)
;;     (magit-gerrit-repotool-mode))
;;
;; `magit-gerrit-repotool-mode' does the following:
;;
;; - The projects of repo clients are configured automatically: "repo sync"
;;   writes the review server and the name of the project on Gerrit in the Git
;;   configuration of each project.  They are used whatever the name and the URL
;;   of the remote (see `magit-gerrit-repotool-configure').
;; - `magit-gerrit-repotool-changes' lists the changes of all the projects of the
;;   client, by project or by topic.  The Gerrit menu and the Git commands act
;;   there in the project of the change at point.
;; - The change at point, or all the changes of its topic, are downloaded in the
;;   right projects with "repo download".
;; - The push menu can use "repo upload", which pushes to the review server of
;;   the manifest.
;; - `magit-gerrit-repotool-dispatch' is added to the menus of both packages.

;;; Code:

(require 'magit-gerrit)
(require 'magit-gerrit-ssh)
(require 'magit-gerrit-rest)
(require 'xml)
;; This package is optional, `magit-gerrit-repotool-mode' checks it
(require 'magit-repotool nil t)

(declare-function magit-repotool-toplevel "magit-repotool" (&optional directory))
(declare-function magit-repotool-project-alist "magit-repotool" (root &optional force))
(declare-function magit-repotool-status "magit-repotool" (&optional directory))
(declare-function magit-repotool-upload "magit-repotool" ())
(declare-function magit-repotool--cache-key "magit-repotool" (root))
(declare-function magit-repotool--call "magit-repotool" (root &rest args))
(declare-function magit-repotool--project-path-for-directory "magit-repotool"
                  (root &optional directory))
(declare-function magit-repotool--start "magit-repotool" (root args &rest keys) t)

(defvar magit-repotool-mode-map)


;;; Options

(defcustom magit-gerrit-repotool-query "status:open owner:self"
  "Default query of `magit-gerrit-repotool-changes'.
The changes of the projects that are not in the client are dropped
from the results."
  :group 'magit-gerrit
  :type 'string)

(defcustom magit-gerrit-repotool-group-by 'project
  "How `magit-gerrit-repotool-changes' groups the changes."
  :group 'magit-gerrit
  :type '(choice (const :tag "By project" project)
                 (const :tag "By topic" topic)))

(defcustom magit-gerrit-repotool-max-query-projects 30
  "Maximum number of projects named in a query.
When the client has more projects on a server, the query is not
restricted to them: the changes of the other projects are dropped
after the query, so they count in the limit of the number of results
set by the server."
  :group 'magit-gerrit
  :type 'integer)


;;; Configuration of the projects

;; Pass it on to the change buffers, like `magit-gerrit-remote'
(add-to-list 'magit-gerrit-backend-variables 'magit-gerrit-fallback-remote t)

(defun magit-gerrit-repotool--git-config ()
  "Return the Git configuration written by repo, as an alist of (KEY . VALUE)."
  (mapcar (lambda (item)
            (let ((pos (string-search "\n" item)))
              (cons (substring item 0 pos) (if pos (substring item (1+ pos)) ""))))
          (magit-git-items "config" "-z" "--get-regexp"
                           "^(remote\\..*\\.(review|projectname)|review\\..*\\.username|user\\.email)$")))

(defun magit-gerrit-repotool--config-get (config &rest key)
  "Return the last value of the KEY parts in CONFIG, nil if unset or empty.
The section and the variable name are case-insensitive in Git, which
returns them in lower case."
  (let ((value (cdr (assoc (string-join key ".") (reverse config)))))
    (unless (or (null value) (string-empty-p value)) value)))

(defun magit-gerrit-repotool--remote (config)
  "Return the remote of the current repository having a review server in CONFIG.
Prefer the remote of the current branch, then `magit-gerrit-remote'."
  (let ((remotes (seq-keep (lambda (entry)
                             (and (string-match "\\`remote\\.\\(.+\\)\\.review\\'" (car entry))
                                  (not (string-empty-p (cdr entry)))
                                  (match-string 1 (car entry))))
                           config)))
    (when remotes
      (or (car (member (when-let* ((branch (magit-get-current-branch)))
                         (magit-get "branch" branch "remote"))
                       remotes))
          (car (member magit-gerrit-remote remotes))
          (car remotes)))))

(defun magit-gerrit-repotool--parse-review (review)
  "Parse REVIEW, the review server of a repo remote.
Return the URL of the server, of scheme \"ssh\" or \"http(s)\", without
trailing slash, or nil when its scheme is not supported.  Like repo,
accept the URL of the \"ssh_info\" page and a host without scheme (but
use HTTPS for it, as credentials may be sent)."
  (let ((url (string-remove-prefix "persistent-" review)))
    (unless (string-search "://" url)
      (setq url (concat "https://" url)))
    (when (string-match-p "\\`\\(?:https?\\|ssh\\)://." url)
      (string-trim-right
       (replace-regexp-in-string "/\\(?:Gerrit\\|ssh_info\\)\\'" "" (string-trim-right url "/+"))
       "/+"))))

(defun magit-gerrit-repotool--ssh-server (url review config)
  "Return (CREDS . PORT) to run Gerrit's SSH commands on URL, or nil.
URL is an SSH URL.  Manifests are shared, their URLs usually have no
user: like repo, use then the option \"review.REVIEW.username\" of
CONFIG or the local part of the email of the user."
  (when url
    (let* ((parsed (url-generic-parse-url url))
           (user (or (url-user parsed)
                     (magit-gerrit-repotool--config-get config "review" review "username")
                     (car (split-string (or (magit-gerrit-repotool--config-get config "user.email") "")
                                        "@" t)))))
      (when (and user (equal (url-type parsed) "ssh") (url-host parsed))
        (cons (format "%s@%s" user (url-host parsed))
              (or (url-portspec parsed) magit-gerrit-port))))))

(defun magit-gerrit-repotool--set (variable value)
  "Set VARIABLE to VALUE in the buffer, unless the user already set it."
  (unless (or (null value) (local-variable-p variable))
    (set (make-local-variable variable) value)))

(defun magit-gerrit-repotool--configure-backend (review remote-url config)
  "Choose the backend for the server REVIEW and the remote REMOTE-URL.
CONFIG is the Git configuration.  Both backends are tried in the order
of `magit-gerrit-auto-backends': the SSH backend can be used when
REVIEW is an SSH URL or when the project is fetched from Gerrit's SSH
port, the REST backend when it is configured for the server (see
`magit-gerrit-rest-hosts').  Otherwise, use the REST API at REVIEW."
  (when-let* ((server (magit-gerrit-repotool--parse-review review)))
    (let* ((http (unless (string-prefix-p "ssh:" server) server))
           (remote (url-generic-parse-url (or remote-url "")))
           (ssh (magit-gerrit-repotool--ssh-server
                 (cond ((not http) server)
                       ((and (equal (url-type remote) "ssh")
                             (eql (url-portspec remote) magit-gerrit-port))
                        remote-url))
                 review config))
           (rest (or magit-gerrit-rest-url
                     (magit-gerrit-rest--url-for-remote server nil)))
           (backend (if (memq magit-gerrit-backend '(nil auto))
                        (or (seq-find (lambda (name) (pcase name ('ssh ssh) ('rest rest)))
                                      magit-gerrit-auto-backends)
                            (and http 'rest))
                      magit-gerrit-backend)))
      (magit-gerrit-repotool--set 'magit-gerrit-web-url (unless magit-gerrit-web-url http))
      (pcase backend
        ('ssh (unless magit-gerrit-ssh-creds
                (magit-gerrit-repotool--set 'magit-gerrit-ssh-creds (car ssh))
                (magit-gerrit-repotool--set 'magit-gerrit-port (cdr ssh))))
        ('rest (unless magit-gerrit-rest-url
                 (magit-gerrit-repotool--set 'magit-gerrit-rest-url (or rest http)))))
      (when (memq magit-gerrit-backend '(nil auto))
        (magit-gerrit-repotool--set 'magit-gerrit-backend backend)))))

(defun magit-gerrit-repotool-configure ()
  "Configure magit-gerrit for the current project, if it is in a repo client.
Set the variables of magit-gerrit in the current buffer from the Git
configuration written by \"repo sync\".  The variables set in
a .dir-locals.el file take precedence.  Return non-nil when the
project has a review server."
  (when-let* (((magit-repotool-toplevel))
              (config (magit-gerrit-repotool--git-config))
              (remote (magit-gerrit-repotool--remote config)))
    (unless (local-variable-p 'magit-gerrit-remote)
      (setq-local magit-gerrit-remote remote)
      ;; Don't use a remote named "gerrit" instead
      (setq-local magit-gerrit-fallback-remote remote))
    (when (equal magit-gerrit-remote remote)
      (magit-gerrit-repotool--set
       'magit-gerrit-project (magit-gerrit-repotool--config-get config "remote" remote "projectname"))
      (magit-gerrit-repotool--configure-backend
       (magit-gerrit-repotool--config-get config "remote" remote "review")
       (magit-gerrit-get-remote-url) config))
    (when (ignore-errors (magit-gerrit-current-backend t))
      (magit-gerrit-repotool--set 'magit-gerrit-force-enable t)
      t)))

(defun magit-gerrit-repotool--configure-safely ()
  "Run `magit-gerrit-repotool-configure' in a mode hook.
Errors are reported without preventing the buffer from being shown."
  (with-demoted-errors "magit-gerrit-repotool: %S"
    (magit-gerrit-repotool-configure)))


;;; Projects of the client

(cl-defstruct (magit-gerrit-repotool-project
               (:constructor magit-gerrit-repotool-project-create)
               (:copier nil))
  "A project of a repo client, reviewed on Gerrit."
  (path nil :documentation "The path of the project, relative to the client.")
  (name nil :documentation "The name of the project on Gerrit.")
  (review nil :documentation "The review server, as written in the manifest.")
  (branch nil :documentation "The branch the changes are uploaded to, or nil."))

(defvar magit-gerrit-repotool--projects-cache (make-hash-table :test #'equal)
  "Projects of the clients, as (KEY . PROJECTS), by root directory.
KEY is changed when the manifest is, see `magit-repotool--cache-key'.")

(defun magit-gerrit-repotool--root ()
  "Return the root of the current repo client, or signal an error."
  (magit-gerrit-repotool--check)
  (or (magit-repotool-toplevel)
      (user-error "Not inside a repo client checkout")))

(defun magit-gerrit-repotool--parse-manifest (xml)
  "Return the projects of the manifest XML, the output of \"repo manifest\".
Those without a review server are omitted."
  (let* ((root (with-temp-buffer
                 (insert xml)
                 (car (xml-parse-region (point-min) (point-max)))))
         (default (car (xml-get-children root 'default)))
         (attr (lambda (node name)
                 (let ((value (and node (xml-get-attribute-or-nil node name))))
                   (unless (equal value "") value))))
         (remotes (mapcar (lambda (node) (cons (funcall attr node 'name) node))
                          (xml-get-children root 'remote)))
         projects)
    (cl-labels
        ((add (node parent)
           (let* ((name (funcall attr node 'name))
                  (path (or (funcall attr node 'path) name))
                  (name (if parent (concat (car parent) "/" name) name))
                  (path (if parent (concat (cdr parent) "/" path) path))
                  (remote (cdr (assoc (or (funcall attr node 'remote) (funcall attr default 'remote))
                                      remotes)))
                  (branch (or (funcall attr node 'dest-branch) (funcall attr default 'dest-branch)
                              (funcall attr node 'upstream)
                              (funcall attr node 'revision) (funcall attr remote 'revision)
                              (funcall attr default 'revision))))
             (when-let* ((review (funcall attr remote 'review)))
               (push (magit-gerrit-repotool-project-create
                      :path path :name name :review review
                      :branch (and branch (string-remove-prefix "refs/heads/" branch)))
                     projects))
             (dolist (child (xml-get-children node 'project))
               (add child (cons name path))))))
      (dolist (node (xml-get-children root 'project))
        (add node nil)))
    (nreverse projects)))

(defun magit-gerrit-repotool--projects (root)
  "Return the projects checked out in the client ROOT and reviewed on Gerrit."
  (let ((key (magit-repotool--cache-key root))
        (cached (gethash root magit-gerrit-repotool--projects-cache)))
    (if (and cached (equal (car cached) key))
        (cdr cached)
      (let* ((paths (magit-repotool-project-alist root))
             (projects (seq-filter
                        (lambda (project) (assoc (magit-gerrit-repotool-project-path project) paths))
                        (magit-gerrit-repotool--parse-manifest
                         (magit-repotool--call root "manifest")))))
        (puthash root (cons key projects) magit-gerrit-repotool--projects-cache)
        projects))))

(defun magit-gerrit-repotool--candidates (change projects)
  "Return the paths among PROJECTS where CHANGE can be checked out.
A project of Gerrit can be checked out several times, on different
branches: when some of them are on the branch of CHANGE, return only
these ones."
  (let* ((same (seq-filter (lambda (project)
                             (equal (magit-gerrit-repotool-project-name project)
                                    (magit-gerrit-change-project change)))
                           projects))
         (branch (seq-filter (lambda (project)
                               (equal (magit-gerrit-repotool-project-branch project)
                                      (magit-gerrit-change-branch change)))
                             same)))
    (mapcar #'magit-gerrit-repotool-project-path (or branch same))))

(defun magit-gerrit-repotool--change-path (root change)
  "Return the path in the client ROOT of the project of CHANGE.
Ask for it when CHANGE can be checked out in several projects."
  (let ((paths (magit-gerrit-repotool--candidates change (magit-gerrit-repotool--projects root)))
        (current (magit-gerrit-repotool--current-path root)))
    (cond ((null paths)
           (user-error "The project %s is not in this repo client" (magit-gerrit-change-project change)))
          ((null (cdr paths)) (car paths))
          ((car (member current paths)))
          (t (completing-read (format "Project for the change %s: " (magit-gerrit-change-number change))
                              paths nil t)))))

(defun magit-gerrit-repotool--current-path (root)
  "Return the path of the current project in the client ROOT, or nil."
  (ignore-errors (magit-repotool--project-path-for-directory root)))

(defun magit-gerrit-repotool--client-p ()
  "Return non-nil in a repo client."
  (and (magit-repotool-toplevel) t))

(defun magit-gerrit-repotool--project-p ()
  "Return non-nil in a project of a repo client."
  (when-let* ((root (magit-repotool-toplevel)))
    (magit-gerrit-repotool--current-path root)))


;;; Changes of the client

(defvar-local magit-gerrit-repotool--root nil
  "Root of the repo client whose changes are shown.")

(defvar-local magit-gerrit-repotool--query nil
  "Query listing the changes, see `magit-gerrit-repotool-query'.")

(defvar-local magit-gerrit-repotool--group-by nil
  "How the changes are grouped, see `magit-gerrit-repotool-group-by'.")

(defvar-local magit-gerrit-repotool--results nil
  "Results of the queries, an alist of (REVIEW . PLIST).
PLIST has the properties :changes, :error and :pending.  While
a query is pending, :changes are the previous results of this query.")

(defvar-local magit-gerrit-repotool--results-query nil
  "Query of the results in `magit-gerrit-repotool--results'.")

(defvar-local magit-gerrit-repotool--generation 0
  "Number of the last fetch, the results of older ones are ignored.")

(defvar-local magit-gerrit-repotool--contexts nil
  "Configurations of the projects, as an alist of (PATH . VALUES).
VALUES are those of `magit-gerrit--inherited-values'.")

(defvar magit-gerrit-repotool--redisplay nil
  "Non-nil when refreshing to show fetched results, without fetching.")

(defvar-keymap magit-gerrit-repotool-project-section-map
  :doc "Keymap for the project sections of `magit-gerrit-repotool-changes-mode'."
  "<remap> <magit-visit-thing>" #'magit-gerrit-repotool-visit-project)

(defvar-keymap magit-gerrit-repotool-changes-mode-map
  :doc "Keymap for `magit-gerrit-repotool-changes-mode'."
  :parent magit-mode-map
  "/" #'magit-gerrit-repotool-set-query
  "@" #'magit-gerrit-repotool-dispatch)

(define-derived-mode magit-gerrit-repotool-changes-mode magit-mode "Gerrit Repo"
  "Mode for buffers showing the Gerrit changes of a repo client.

\\<magit-gerrit-repotool-changes-mode-map>\
Type \\[magit-visit-thing] on a change to show it, on a project to show its
status, \\[magit-refresh] to fetch the changes again and \\[magit-gerrit-repotool-set-query] to
change the query.  \\[magit-gerrit-repotool-dispatch] opens the menu of the client,
see `magit-gerrit-repotool-dispatch'.

The commands of Magit and of the Gerrit menu, `magit-gerrit-dispatch',
act in the project of the change at point.

\\{magit-gerrit-repotool-changes-mode-map}"
  :interactive nil
  :group 'magit-gerrit
  (set-keymap-parent magit-gerrit-repotool-changes-mode-map
                     (make-composed-keymap magit-gerrit-mode-map magit-mode-map))
  (add-hook 'pre-command-hook #'magit-gerrit-repotool--follow-point nil t))

(defun magit-gerrit-repotool--base-directory (root)
  "Return the directory of the reviews buffer of ROOT, outside of the projects.
This is the repository of the manifests, as Magit needs a repository."
  (file-name-as-directory (expand-file-name ".repo/manifests" root)))

(defun magit-gerrit-repotool--project-values (root path)
  "Return the configuration of magit-gerrit for the project PATH of ROOT.
See `magit-gerrit--inherited-values'."
  (with-temp-buffer
    (setq default-directory (file-name-as-directory (expand-file-name path root)))
    ;; Apply the .dir-locals.el files
    (delay-mode-hooks (magit-mode))
    (magit-gerrit-repotool-configure)
    (magit-gerrit-current-backend t)
    (magit-gerrit--inherited-values)))

(defun magit-gerrit-repotool--path-at-point ()
  "Return the path of the project of the section at point, or nil."
  (let ((section (magit-current-section))
        path)
    (while (and section (not path))
      (setq path (pcase (oref section type)
                   ('gerrit-change (alist-get 'repotoolPath (oref section value)))
                   ('gerrit-repotool-project (oref section value)))
            section (oref section parent)))
    path))

(defun magit-gerrit-repotool--set-context (path)
  "Make the commands act in the project PATH, or outside of them if nil."
  (let ((dir (if path
                 (file-name-as-directory (expand-file-name path magit-gerrit-repotool--root))
               (magit-gerrit-repotool--base-directory magit-gerrit-repotool--root))))
    (unless (equal dir default-directory)
      (let ((values (when path
                      (or (cdr (assoc path magit-gerrit-repotool--contexts))
                          (let ((values (magit-gerrit-repotool--project-values
                                         magit-gerrit-repotool--root path)))
                            (push (cons path values) magit-gerrit-repotool--contexts)
                            values)))))
        (mapc #'kill-local-variable (cons 'magit-gerrit--backend magit-gerrit-backend-variables))
        (magit-gerrit--inherit-values values)
        (setq default-directory dir)))))

(defun magit-gerrit-repotool--follow-point ()
  "Before a command of Magit, set the context to the project at point.
This is a `pre-command-hook', see `magit-gerrit-repotool--set-context'."
  (when (and (symbolp this-command)
             (or (eq this-command 'execute-extended-command)
                 (and (string-prefix-p "magit-" (symbol-name this-command))
                      (not (string-prefix-p "magit-section-" (symbol-name this-command))))))
    (condition-case err
        (magit-gerrit-repotool--set-context (magit-gerrit-repotool--path-at-point))
      ;; Don't stay in the project of the previous context
      (error (magit-gerrit-repotool--set-context nil)
             (message "%s" (error-message-string err))))))

(defun magit-gerrit-repotool--servers (projects)
  "Return PROJECTS grouped by review server, as an alist of (REVIEW . PROJECTS)."
  (seq-group-by #'magit-gerrit-repotool-project-review projects))

(defun magit-gerrit-repotool--query-terms (query projects)
  "Return the terms of QUERY, restricted to PROJECTS if there are not too many."
  (let ((names (seq-uniq (mapcar #'magit-gerrit-repotool-project-name projects))))
    (append
     (unless (length> names magit-gerrit-repotool-max-query-projects)
       (list (format "(%s)" (mapconcat (lambda (name) (concat "project:" name)) names " OR "))))
     ;; Parenthesized, so that an OR doesn't apply to the projects
     (list (format "(%s)" query)))))

(defun magit-gerrit-repotool--tag-changes (changes projects)
  "Return the reviews that are in PROJECTS, with their path.
CHANGES are the reviews to filter.  The path is the attribute
`repotoolPath' of the reviews."
  (seq-keep (lambda (change)
              (when-let* ((path (car (magit-gerrit-repotool--candidates change projects))))
                (cons (cons 'repotoolPath path) change)))
            changes))

(defun magit-gerrit-repotool--show-results (buffer)
  "Refresh BUFFER to show the fetched results.
The refresh is postponed while a buffer is being refreshed, see
`magit-gerrit--async-refresh-status'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (or (bound-and-true-p magit-insert-section--parent)
              (bound-and-true-p magit--refreshing-buffer-p))
          (run-at-time 0.1 nil #'magit-gerrit-repotool--show-results buffer)
        (let ((magit-gerrit-repotool--redisplay t))
          (magit-refresh-buffer))))))

(defun magit-gerrit-repotool--fetch-server (review projects generation)
  "Fetch the reviews of PROJECTS from the server REVIEW.
Return the result, a plist as in `magit-gerrit-repotool--results'.  With
a backend supporting it, the query runs in the background, the
result is then ignored unless GENERATION is still the last fetch."
  (let* ((path (magit-gerrit-repotool-project-path (car projects)))
         (backend (or (cdr (alist-get 'magit-gerrit--backend
                                      (magit-gerrit-repotool--project-values
                                       magit-gerrit-repotool--root path)))
                      (user-error "No Gerrit backend for %s, see `magit-gerrit-backend'" path)))
         (terms (magit-gerrit-repotool--query-terms magit-gerrit-repotool--query projects))
         (buffer (current-buffer))
         (result (lambda (changes error)
                   (mapc #'magit-gerrit--remember-accounts changes)
                   (if error
                       (list :error error)
                     (list :changes (magit-gerrit-repotool--tag-changes changes projects))))))
    (if (memq 'async (magit-gerrit-backend-features backend))
        (progn
          (magit-gerrit-backend-query-async
           backend terms magit-gerrit--reviews-query-options
           (lambda (changes error)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (eql generation magit-gerrit-repotool--generation)
                   (setf (alist-get review magit-gerrit-repotool--results nil nil #'equal)
                         (funcall result changes error))
                   (magit-gerrit-repotool--show-results buffer))))))
          (list :pending t
                :changes (plist-get (cdr (assoc review magit-gerrit-repotool--results)) :changes)))
      (funcall result (magit-gerrit-backend-query backend terms magit-gerrit--reviews-query-options)
               nil))))

(defun magit-gerrit-repotool--fetch ()
  "Fetch the reviews of the client from all its review servers."
  (let ((generation (cl-incf magit-gerrit-repotool--generation))
        (servers (magit-gerrit-repotool--servers
                  (magit-gerrit-repotool--projects magit-gerrit-repotool--root))))
    (unless servers
      (user-error "No project of this client has a review server in the manifest"))
    (setq magit-gerrit-repotool--contexts nil)
    (setq magit-gerrit-repotool--results
          (mapcar (lambda (server)
                    (or (and (equal magit-gerrit-repotool--results-query magit-gerrit-repotool--query)
                             (assoc (car server) magit-gerrit-repotool--results))
                        (list (car server) :pending t)))
                  servers))
    (setq magit-gerrit-repotool--results-query magit-gerrit-repotool--query)
    (pcase-dolist (`(,review . ,projects) servers)
      (setf (alist-get review magit-gerrit-repotool--results nil nil #'equal)
            (condition-case err
                (magit-gerrit-repotool--fetch-server review projects generation)
              (error (list :error (error-message-string err))))))))

(defun magit-gerrit-repotool--insert-projects (changes)
  "Insert a section for each project having reviews.
CHANGES are the reviews."
  (pcase-dolist (`(,path . ,changes)
                 (sort (seq-group-by (lambda (change) (alist-get 'repotoolPath change)) changes)
                       (lambda (a b) (string< (car a) (car b)))))
    (magit-insert-section (gerrit-repotool-project path)
      (magit-insert-heading
        (concat (propertize path 'font-lock-face 'magit-filename)
                (format " (%d)" (length changes))))
      (mapc #'magit-gerrit--insert-review changes))))

(defun magit-gerrit-repotool--insert-topics (changes)
  "Insert a section for each topic, with its reviews by project.
CHANGES are the reviews."
  (let ((topics (seq-group-by #'magit-gerrit-change-topic changes)))
    ;; The changes without topic are the last ones
    (pcase-dolist (`(,topic . ,changes) (append (seq-filter #'car topics) (seq-remove #'car topics)))
      (magit-insert-section (gerrit-repotool-topic topic)
        (magit-insert-heading
          (concat (if topic (propertize topic 'font-lock-face 'magit-tag) "No topic")
                  (format " (%d)" (length changes))))
        (magit-gerrit-repotool--insert-projects changes)
        (insert "\n")))))

(defun magit-gerrit-repotool-changes-refresh-buffer ()
  "Refresh the buffer of the reviews of the client."
  (magit-set-header-line-format
   (format "Gerrit changes of %s [%s]" (abbreviate-file-name magit-gerrit-repotool--root)
           magit-gerrit-repotool--query))
  (magit-insert-section (gerrit-repotool-changes)
    (condition-case err
        (progn
          (unless magit-gerrit-repotool--redisplay
            (magit-gerrit-repotool--fetch))
          (pcase-dolist (`(,review . ,result) magit-gerrit-repotool--results)
            (let ((changes (plist-get result :changes)))
              (magit-insert-section (gerrit-repotool-server review)
                (magit-insert-heading
                  (concat review
                          (when (or changes (not (or (plist-get result :pending)
                                                     (plist-get result :error))))
                            (format " (%d)" (length changes)))))
                (when changes
                  (insert (magit-gerrit-pretty-print-review-header)))
                (cond ((plist-get result :error)
                       (insert (propertize (format "%s\n" (plist-get result :error))
                                           'font-lock-face 'error)))
                      ((and (plist-get result :pending) (not changes))
                       (insert (propertize "Loading...\n" 'font-lock-face 'shadow)))
                      ((not changes)
                       (insert (propertize "No changes\n" 'font-lock-face 'shadow)))
                      ((eq magit-gerrit-repotool--group-by 'topic)
                       (magit-gerrit-repotool--insert-topics changes))
                      (t (magit-gerrit-repotool--insert-projects changes)))
                (insert "\n")))))
      (error (insert (propertize (error-message-string err) 'font-lock-face 'error) "\n")))))

(defun magit-gerrit-repotool--buffer-name (root)
  "Return the name of the buffer of the reviews of the client ROOT."
  (format "magit-gerrit-repotool: %s" (abbreviate-file-name (directory-file-name root))))

;;;###autoload
(defun magit-gerrit-repotool-changes (&optional query)
  "Show the Gerrit reviews of all the projects of the current repo client.
QUERY is a Gerrit query, by default the last one used in this client
or `magit-gerrit-repotool-query'.  The changes are fetched from all
the review servers of the manifest."
  (interactive)
  (let* ((root (magit-gerrit-repotool--root))
         (buffer (get-buffer-create (magit-gerrit-repotool--buffer-name root))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'magit-gerrit-repotool-changes-mode)
        (setq default-directory (magit-gerrit-repotool--base-directory root))
        (magit-gerrit-repotool-changes-mode)
        (setq magit-gerrit-repotool--root root)
        (setq magit-gerrit-repotool--group-by magit-gerrit-repotool-group-by))
      (setq magit-gerrit-repotool--query
            (or query magit-gerrit-repotool--query magit-gerrit-repotool-query)))
    (magit-display-buffer buffer)
    (with-current-buffer buffer
      (magit-refresh-buffer))))

(defun magit-gerrit-repotool-changes-incoming ()
  "Show my incoming reviews in the repo client."
  (interactive)
  (magit-gerrit-repotool-changes "status:open reviewer:self -owner:self -is:wip"))

(defun magit-gerrit-repotool-changes-mine ()
  "Show my open reviews in the repo client."
  (interactive)
  (magit-gerrit-repotool-changes "status:open owner:self"))

(defun magit-gerrit-repotool-changes-open ()
  "Show all the open reviews of the projects of the repo client."
  (interactive)
  (magit-gerrit-repotool-changes "status:open"))

(defun magit-gerrit-repotool-changes-topic (topic)
  "Show the reviews of TOPIC in the repo client, whatever their status.
The default is the topic of the change at point."
  (interactive (list (magit-gerrit-repotool--read-topic)))
  (magit-gerrit-repotool-changes (format "topic:{%s}" topic)))

(defun magit-gerrit-repotool-set-query (query)
  "Show the reviews of the repo client matching the Gerrit QUERY.
An empty QUERY means the default, `magit-gerrit-repotool-query'."
  (interactive
   (list (read-string "Query: " (or magit-gerrit-repotool--query magit-gerrit-repotool-query)
                      'magit-gerrit-query-filters-history)))
  (let ((query (string-trim query)))
    (magit-gerrit-repotool-changes
     (if (string-empty-p query) magit-gerrit-repotool-query query))))

(defun magit-gerrit-repotool-toggle-grouping ()
  "Group the reviews of the repo client by topic, or by project."
  (interactive)
  (unless (derived-mode-p 'magit-gerrit-repotool-changes-mode)
    (user-error "Not in a buffer of the changes of a repo client"))
  (setq magit-gerrit-repotool--group-by
        (if (eq magit-gerrit-repotool--group-by 'topic) 'project 'topic))
  (let ((magit-gerrit-repotool--redisplay t))
    (magit-refresh-buffer)))

(defun magit-gerrit-repotool-visit-project ()
  "Show the Magit status of the project of the change or section at point."
  (interactive)
  (let* ((root (magit-gerrit-repotool--root))
         (path (or (magit-gerrit-repotool--path-at-point)
                   (magit-gerrit-repotool--change-path
                    root (magit-gerrit--change-at-point-or-error)))))
    (magit-status-setup-buffer (file-name-as-directory (expand-file-name path root)))))

(defun magit-gerrit-repotool--refresh-changes (root)
  "Fetch again the reviews shown for the client ROOT, if any."
  (when-let* ((buffer (get-buffer (magit-gerrit-repotool--buffer-name root))))
    (with-current-buffer buffer
      (magit-refresh-buffer))))


;;; Download

(defun magit-gerrit-repotool--read-topic ()
  "Read a topic, by default the one of the change at point."
  (let* ((default (when-let* ((change (magit-gerrit-change-at-point)))
                    (magit-gerrit-change-topic change)))
         (topic (string-trim (read-string (format-prompt "Topic" default) nil nil default))))
    (if (string-empty-p topic) (user-error "No topic") topic)))

(defun magit-gerrit-repotool--download-args ()
  "Return the arguments of \"repo download\" set in the menu."
  (transient-args 'magit-gerrit-repotool-dispatch))

(defun magit-gerrit-repotool--change-spec (change &optional patchset)
  "Return the argument of \"repo download\" for PATCHSET of CHANGE.
PATCHSET is a number, by default the current one."
  (format "%s/%s" (magit-gerrit-change-number change)
          (or patchset (magit-gerrit-change-patchset-number change))))

(defun magit-gerrit-repotool-download (args)
  "Download the change at point in its project with \"repo download\".
In a change buffer, download the patchset at point.  ARGS are the
arguments of the command, by default the change is checked out."
  (interactive (list (magit-gerrit-repotool--download-args)))
  (let* ((change (magit-gerrit--change-at-point-or-error))
         (root (magit-gerrit-repotool--root))
         (path (or (alist-get 'repotoolPath change)
                   (magit-gerrit-repotool--change-path root change))))
    (magit-repotool--start
     root (list "download" args path
                (magit-gerrit-repotool--change-spec
                 change (alist-get 'number (magit-gerrit-patchset-at-point)))))))

(defun magit-gerrit-repotool--sort-changes (changes)
  "Sort the reviews of a same project, the dependencies first.
CHANGES are the reviews.  Return (SORTED . TIPS), TIPS being the
changes the other ones don't depend on."
  (if (null (cdr changes))
      (cons changes changes)
    (let* ((numbers (mapcar #'magit-gerrit-change-number changes))
           (deps (mapcar
                  (lambda (number)
                    (cons number
                          (seq-intersection
                           (mapcar (lambda (dep) (alist-get 'number dep))
                                   (alist-get 'dependsOn (magit-gerrit--get-change number)))
                           (remove number numbers))))
                  numbers))
           (needed (mapcan (lambda (entry) (copy-sequence (cdr entry))) deps))
           (tips (seq-remove (lambda (c) (member (magit-gerrit-change-number c) needed)) changes))
           sorted)
      (while changes
        (let ((next (or (seq-find (lambda (change)
                                    (null (seq-intersection
                                           (cdr (assoc (magit-gerrit-change-number change) deps))
                                           (mapcar #'magit-gerrit-change-number changes))))
                                  changes)
                        (car changes))))
          (push next sorted)
          (setq changes (remq next changes))))
      (cons (nreverse sorted) tips))))

(defun magit-gerrit-repotool--topic-specs (root changes args)
  "Return the arguments to download reviews in the client ROOT.
CHANGES are the reviews.  Return a list of (PATH CHANGE).  Checking
out a change also gets its dependencies, so only the last change of
each project is returned, unless ARGS tell to cherry-pick or revert
the changes."
  (let ((each (seq-intersection '("--cherry-pick" "--revert") args)))
    (mapcan
     (pcase-lambda (`(,path . ,changes))
       (pcase-let ((`(,sorted . ,tips) (magit-gerrit-repotool--sort-changes changes)))
         (when (and (not each) (cdr tips))
           (user-error "The changes %s of %s don't depend on each other, use --cherry-pick"
                       (mapconcat (lambda (c) (format "%s" (magit-gerrit-change-number c))) tips ", ")
                       path))
         (mapcar (lambda (change) (list path (magit-gerrit-repotool--change-spec change)))
                 (cond ((member "--revert" args) (reverse sorted))
                       (each sorted)
                       (t tips)))))
     (seq-group-by (lambda (change)
                     (or (alist-get 'repotoolPath change)
                         (magit-gerrit-repotool--change-path root change)))
                   changes))))

(defun magit-gerrit-repotool-download-topic (topic args)
  "Download the open reviews of TOPIC in their projects with \"repo download\".
The default is the topic of the change at point, whose server is
used.  ARGS are the arguments of the command.  The changes of the
projects that are not in the client are ignored."
  (interactive (list (magit-gerrit-repotool--read-topic) (magit-gerrit-repotool--download-args)))
  (let* ((root (magit-gerrit-repotool--root))
         (projects (magit-gerrit-repotool--projects root))
         (found (magit-gerrit--query-changes (list (format "topic:{%s}" topic) "status:open")
                                             :current-patch-set))
         (changes (seq-filter (lambda (change) (magit-gerrit-repotool--candidates change projects))
                              found))
         (specs (if changes
                    (magit-gerrit-repotool--topic-specs root changes args)
                  (user-error "No open change of the topic %s in this client" topic)))
         (ignored (- (length found) (length changes))))
    (when (y-or-n-p (format "Download %s%s? "
                            (mapconcat (lambda (spec) (format "%s in %s" (cadr spec) (car spec)))
                                       specs ", ")
                            (if (zerop ignored) ""
                              (format " (ignoring %d outside of this client)" ignored))))
      (magit-repotool--start root (list "download" args specs)))))


;;; Upload

(defun magit-gerrit-repotool--upload-args (args)
  "Convert ARGS, the arguments of `magit-gerrit-push', for \"repo upload\"."
  (when (member "--signed" args)
    (user-error "\"repo upload\" doesn't support signed pushes"))
  (mapcar (lambda (arg)
            (cond
             ((string-prefix-p "--branch=" arg) (concat "--dest=" (substring arg 9)))
             ((string-prefix-p "--message=" arg) (concat "--patchset-description=" (substring arg 10)))
             ((equal arg "--notify=NONE") "--no-emails")
             ;; Gerrit also accepts its options as Git push options
             ((string-prefix-p "--notify=" arg) (concat "--push-option=" (substring arg 2)))
             ((member arg '("--remove-private" "--publish-comments"))
              (concat "--push-option=" (substring arg 2)))
             (t arg)))
          args))

(defun magit-gerrit-repotool-upload (args)
  "Upload the current branch of the current project with \"repo upload\".
ARGS are the arguments of `magit-gerrit-push'.  Unlike the other
commands of this menu, this pushes to the review server of the
manifest, even when the project is fetched from another server, and
runs the pre-upload hooks.  Answer the questions of repo in its
process buffer."
  (interactive (list (transient-args 'magit-gerrit-push)))
  (let* ((root (magit-gerrit-repotool--root))
         (path (or (magit-gerrit-repotool--current-path root)
                   (user-error "Not inside a project of the repo client")))
         (args (magit-gerrit-repotool--upload-args args)))
    (unless (magit-get-current-branch)
      (user-error "No current branch in %s, create one with \"repo start\"" path))
    (magit-repotool--start root (list "upload" "--current-branch" args path)
                           :on-success (lambda () (magit-gerrit-repotool--refresh-changes root)))))


;;; Menu and minor mode

;;;###autoload (autoload 'magit-gerrit-repotool-dispatch "magit-gerrit-repotool" nil t)
(transient-define-prefix magit-gerrit-repotool-dispatch ()
  "Transient menu for the Gerrit changes of a repo client."
  :incompatible '(("--cherry-pick" "--revert" "--ff-only"))
  ["Arguments for download"
   ("-c" "Cherry-pick instead of checkout" "--cherry-pick")
   ("-r" "Revert instead of checkout"      "--revert")
   ("-f" "Fast-forward only"               "--ff-only")
   ("-b" "Create a branch"                 "--branch=")]
  [["Changes of the client"
    ("c" "Show"                            magit-gerrit-repotool-changes)
    ("m" "My changes"                      magit-gerrit-repotool-changes-mine)
    ("i" "Incoming reviews"                magit-gerrit-repotool-changes-incoming)
    ("a" "All open changes"                magit-gerrit-repotool-changes-open)
    ("t" "Topic"                           magit-gerrit-repotool-changes-topic)
    ("/" "Edit query"                      magit-gerrit-repotool-set-query)
    ("g" "Toggle grouping by topic"        magit-gerrit-repotool-toggle-grouping
     :inapt-if-not-mode magit-gerrit-repotool-changes-mode)]
   ["Change at point"
    ("d" "Download (repo download)"        magit-gerrit-repotool-download
     :inapt-if-not magit-gerrit-change-at-point)
    ("D" "Download the topic"              magit-gerrit-repotool-download-topic
     :inapt-if-not magit-gerrit-change-at-point)
    ("v" "Status of the project"           magit-gerrit-repotool-visit-project
     :inapt-if-not magit-gerrit-change-at-point)]
   ["Client"
    ("P" "Upload (repo upload)"            magit-repotool-upload)
    ("s" "Overview"                        magit-repotool-status)]])

(defun magit-gerrit-repotool--check ()
  "Signal an error when magit-repotool is not available."
  (unless (require 'magit-repotool nil t)
    (user-error "This needs the package magit-repotool, see https://github.com/abougouffa/magit-repotool")))

(defconst magit-gerrit-repotool--suffixes
  '((magit-gerrit-dispatch "H" ("@" "Repo client" magit-gerrit-repotool-dispatch
                                :if magit-gerrit-repotool--client-p))
    (magit-gerrit-push "w" ("u" "the current branch, with repo upload" magit-gerrit-repotool-upload
                            :if magit-gerrit-repotool--project-p))
    (magit-repotool-dispatch "$" ("@" "Gerrit changes" magit-gerrit-repotool-dispatch)))
  "Suffixes added to the menus, as (PREFIX LOCATION SUFFIX).")

;;;###autoload
(define-minor-mode magit-gerrit-repotool-mode
  "Integrate magit-gerrit with the clients of the repo tool.

Configure magit-gerrit in the Magit buffers of the projects of repo
clients (it is enabled there by `magit-gerrit-auto-enable'), and add
`magit-gerrit-repotool-dispatch' to `magit-gerrit-dispatch',
`magit-repotool-dispatch' and the overview of the client, under the
key \"@\", and \"repo upload\" to `magit-gerrit-push'.

This needs the package magit-repotool."
  :global t
  :group 'magit-gerrit
  (when magit-gerrit-repotool-mode
    (condition-case err
        (magit-gerrit-repotool--check)
      (error (setq magit-gerrit-repotool-mode nil)
             (signal (car err) (cdr err)))))
  (dolist (hook '(magit-status-mode-hook magit-log-mode-hook magit-revision-mode-hook))
    ;; `magit-gerrit-check-enable' is run after it, at the end of the hooks
    (if magit-gerrit-repotool-mode
        (add-hook hook #'magit-gerrit-repotool--configure-safely)
      (remove-hook hook #'magit-gerrit-repotool--configure-safely)))
  (pcase-dolist (`(,prefix ,location ,suffix) magit-gerrit-repotool--suffixes)
    (when (fboundp prefix)
      (ignore-errors (transient-remove-suffix prefix (nth 2 suffix)))
      (when magit-gerrit-repotool-mode
        (transient-append-suffix prefix location suffix))))
  (when (boundp 'magit-repotool-mode-map)
    (keymap-set magit-repotool-mode-map "@"
                (when magit-gerrit-repotool-mode #'magit-gerrit-repotool-dispatch))))

(provide 'magit-gerrit-repotool)

;;; magit-gerrit-repotool.el ends here
