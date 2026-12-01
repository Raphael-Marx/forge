;;; forge-forgejo.el --- Forgejo support  -*- lexical-binding:t -*-

;; Copyright (C) 2018-2026 Jonas Bernoulli

;; Author: Jonas Bernoulli <emacs.forge@jonas.bernoulli.dev>
;; Maintainer: Jonas Bernoulli <emacs.forge@jonas.bernoulli.dev>

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; REST API support for Forgejo instances, including Codeberg.

;;; Code:

(require 'forge)
(require 'forge-client)

;;; Class

(defclass forge-forgejo-repository (forge-repository)
  ((issues-url-format         :initform "https://%h/%o/%n/issues")
   (issue-url-format          :initform "https://%h/%o/%n/issues/%i")
   ;; The anchor for the issue itself is .../%i#issue-%i
   (issue-post-url-format     :initform "https://%h/%o/%n/issues/%i#issuecomment-%I")
   (pullreqs-url-format       :initform "https://%h/%o/%n/pulls")
   (pullreq-url-format        :initform "https://%h/%o/%n/pulls/%i")
   (pullreq-post-url-format   :initform "https://%h/%o/%n/pulls/%i#issuecomment-%I")
   (commit-url-format         :initform "https://%h/%o/%n/commit/%r")
   (branch-url-format         :initform "https://%h/%o/%n/commits/branch/%r")
   (remote-url-format         :initform "https://%h/%o/%n")
   (blob-url-format           :initform "https://%h/%o/%n/src/%r/%f")
   (create-issue-url-format   :initform "https://%h/%o/%n/issues/new")
   (create-pullreq-url-format :initform "https://%h/%o/%n/pulls") ; sic
   (pullreq-refspec :initform "+refs/pull/*/head:refs/pullreqs/*")))

;;; Requests

(defun forge--forgejo-get (object path callback
                                 &optional params unpaginate errorback)
  (forge--rest object "GET" path params
    :unpaginate unpaginate
    :callback (lambda (data &rest _) (funcall callback data))
    :errorback (or errorback t)))

(defun forge--forgejo-get-optional (repo path callback errorback)
  (forge--forgejo-get
   repo path callback nil nil
   (lambda (err headers status req)
     (if (equal (seq-take (cdr err) 2) '(http 404))
         (funcall callback nil)
       (funcall errorback err headers status req)))))

(cl-defmethod forge--identify-repo ((_class (subclass forge-forgejo-repository))
                                    host owner name)
  (pcase-let ((`(,_ ,apihost ,hostid ,_) (forge--get-forge-host host t)))
    (let-alist (ghub-get (format "/repos/%s/%s"
                                (url-hexify-string owner)
                                (url-hexify-string name))
                 nil :host apihost :auth 'forge :forge 'forgejo :noerror t)
      (when .id
        (let ((forge-id (number-to-string .id)))
          (list (or (forge-sql1 [:select [id] :from repository
                                :where (and (= forge $s1)
                                            (= forge-id $s2))]
                               hostid forge-id)
                    (base64-encode-string (format "%s:%s" hostid forge-id) t))
                .owner.login .name forge-id))))))

;;; Pull

(cl-defmethod forge--pull ((repo forge-forgejo-repository)
                           &optional callback since)
  (let ((buffer (current-buffer))
        (api-repo repo)
        (since (and since (date-to-time since)))
        (snapshot nil)
        (changed-comments nil)
        (comment-counts nil)
        (metadata nil)
        (topics nil)
        (resources (if (magit-get-boolean "forge.omitExpensive")
                       '((milestones . "milestones"))
                     '((assignees . "assignees")
                       (labels . "labels")
                       (milestones . "milestones"))))
        (errorback (lambda (err headers status req)
                     (forge--msg repo nil t "Pulling REPO")
                     (ghub--errorback err headers status req))))
    (setq forge--mode-line-buffer buffer)
    (forge--msg repo t nil "Pulling REPO")
    (cl-labels
        ((finish ()
           (forge--forgejo-reconcile-repository-location repo metadata buffer)
           (closql-with-transaction (forge-db)
             (forge--forgejo-store-repository repo metadata)
             (dolist (data topics)
               (forge--forgejo-store-topic repo data))
             ;; Forgejo uses this timestamp for the repository comment feed.
             ;; Individual topic pulls must not advance it.
             (when (and snapshot (not since) (not (oref repo selective-p)))
               (oset repo issues-until snapshot))
             (oset repo condition :tracked))
           (forge--msg repo t t "Pulling REPO")
           (cond (callback (funcall callback repo))
                 ((oref repo selective-p))
                 (t (forge--maybe-git-fetch repo buffer))))
         (details (remaining)
           (catch 'request
             (while remaining
               (let* ((data (pop remaining))
                      (number (alist-get 'number data))
                      (count (alist-get 'comments data))
                      (fetch-comments
                       (and (not (eq count 0))
                            (or (not changed-comments)
                                (gethash number changed-comments)
                                (not (equal count (gethash number comment-counts)))))))
                 (if (or fetch-comments
                         (and (assq 'base data)
                              (not (assq 'requested_reviewers data))))
                     (throw 'request
                            (forge--forgejo-fetch-topic-details
                             api-repo data (lambda (data)
                                         (push data topics)
                                         (details remaining))
                             errorback (not fetch-comments)))
                   (push (if (eq count 0) (cons '(comments-data) data) data)
                         topics))))
             (finish)))
         (pulls (issues)
           (if (alist-get 'has_pull_requests metadata)
               (forge--forgejo-get
                api-repo "/repos/:owner/:repo/pulls"
                (lambda (pulls)
                  (details
                   (append issues
                           (seq-filter
                            (lambda (pull)
                              (or (not since)
                                  (not (time-less-p
                                        (date-to-time (alist-get 'updated_at pull))
                                        since))))
                            pulls))))
                '((state . "all")) t errorback)
             (details issues)))
         (issues ()
           (cond ((oref repo selective-p) (finish))
                 ((alist-get 'has_issues metadata)
                  (forge--forgejo-get
                   api-repo "/repos/:owner/:repo/issues" #'pulls
                   `((state . "all") (type . "issues")
                     ,@(and since
                            `((since . ,(format-time-string
                                         "%FT%TZ" since t)))))
                   t errorback))
                 (t (pulls nil))))
         (get-changed-comments ()
           (if-let ((cutoff (and (not since)
                                 (not (oref repo selective-p))
                                 (oref repo issues-until))))
               (forge--forgejo-get
                api-repo "/repos/:owner/:repo/issues/comments"
                (lambda (comments)
                  (let ((numbers (mapcar (lambda (comment)
                                          (forge--forgejo-url-number
                                           (alist-get 'issue_url comment)))
                                        comments)))
                    (unless (memq nil numbers)
                      (setq changed-comments (make-hash-table :test #'eql)
                            comment-counts (forge--forgejo-comment-counts repo))
                      (dolist (number numbers)
                        (puthash number t changed-comments))))
                  (issues))
                `((since . ,cutoff)) t
                (lambda (err headers status req)
                  (if (equal (seq-take (cdr err) 2) '(http 404))
                      (issues)
                    (funcall errorback err headers status req))))
             (issues)))
         (get-pullreq-template ()
           (if (and (alist-get 'has_pull_requests metadata)
                    (not (alist-get 'empty metadata)))
               (forge--forgejo-fetch-pullreq-template
                api-repo (lambda (template)
                       (push (cons 'pullreq-template template) metadata)
                       (get-changed-comments))
                errorback)
             (get-changed-comments)))
         (get-issue-templates ()
           (if (alist-get 'has_issues metadata)
               (forge--forgejo-get-optional
                api-repo "/repos/:owner/:repo/issue_templates"
                (lambda (rows)
                  (push (cons 'issue-templates rows) metadata)
                  (forge--forgejo-get-optional
                   api-repo "/repos/:owner/:repo/issue_config"
                   (lambda (config)
                     (push (cons 'issue-config config) metadata)
                     (get-pullreq-template))
                   errorback))
                errorback)
             (get-pullreq-template)))
         (get-metadata ()
           (if-let ((resource (pop resources)))
               (forge--forgejo-get
                api-repo (concat "/repos/:owner/:repo/" (cdr resource))
                (lambda (rows)
                  (push (cons (car resource) rows) metadata)
                  (get-metadata))
                (and (eq (car resource) 'milestones) '((state . "all")))
                t errorback)
             (get-issue-templates)))
         (received-repository (data headers &rest _)
           (setq metadata data)
           (let-alist data
             (let ((id (oref repo forge-id)))
               (when (and (forge--forgejo-numeric-id-p id)
                          (not (equal id (number-to-string .id))))
                 (forge--msg repo nil t "Pulling REPO")
                 (user-error "The remote now points to a different Forgejo repository")))
             ;; The canonical path keeps child requests working after a rename,
             ;; including when the user declines to update the Git remote.
             (unless (and (equal (oref repo owner) .owner.login)
                          (equal (oref repo name) .name))
               (setq api-repo (forge-forgejo-repository
                               :forge (oref repo forge) :apihost (oref repo apihost)
                               :owner .owner.login :name .name))))
           ;; Begin the next scan just before this request.  An edit during
           ;; the current pull must still be considered on the next pull.
           (when-let ((date (cdr (assoc-string "Date" headers t)))
                      (time (ignore-errors (date-to-time date))))
             (setq snapshot (format-time-string "%FT%TZ" (time-subtract time 1) t)))
           (if (or (alist-get 'has_issues data)
                   (alist-get 'has_pull_requests data))
               (get-metadata)
             (finish)))
         (get-repo-by-name ()
           (forge--rest repo "GET" "/repos/:owner/:repo" nil
             :callback #'received-repository
             :errorback errorback)))
      (let ((id (oref repo forge-id)))
        (if (forge--forgejo-numeric-id-p id)
            (forge--rest repo "GET" (concat "/repositories/" id) nil
              :callback #'received-repository
              :errorback (lambda (err headers status req)
                           (if (equal (seq-take (cdr err) 2) '(http 404))
                               (get-repo-by-name)
                             (funcall errorback err headers status req))))
          (get-repo-by-name))))))

(defun forge--forgejo-numeric-id-p (id)
  (and (stringp id) (string-match-p "\\`[0-9]+\\'" id)))

(defun forge--forgejo-reconcile-repository-location (repo data buffer)
  (let-alist data
    (let ((remote (oref repo remote))
          (previous (oref repo slug))
          (current (concat .owner.login "/" .name)))
      (when (and (not (equal previous current))
                 (or (not remote)
                     (and (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (and
                             (yes-or-no-p
                              (format "Moved to %s on Forgejo.  Update remote.%s.url?"
                                      current remote))
                             (let* ((url (magit-get "remote" remote "url"))
                                    (suffix (concat (regexp-quote previous)
                                                    "\\(\\.git\\)?\\'"))
                                    (new (if (and url (string-match suffix url))
                                             (concat (substring url 0 (match-beginning 0))
                                                     current (match-string 1 url))
                                           .clone_url)))
                               (zerop (magit-call-git "remote" "set-url" remote new))))))))
        (oset repo owner .owner.login)
        (oset repo name .name)))))

(defun forge--forgejo-url-number (url)
  (and url (string-match "/\\([0-9]+\\)\\'" url)
       (string-to-number (match-string 1 url))))

(defun forge--forgejo-comment-counts (repo)
  (let ((counts (make-hash-table :test #'eql)))
    (pcase-dolist (`(,number ,count)
                   (forge-sql
                    [:select [issue:number (funcall count *)] :from issue
                     :join issue-post :on (= issue:id issue-post:issue)
                     :where (= issue:repository $s1) :group-by issue:number
                     :union-all
                     :select [pullreq:number (funcall count *)] :from pullreq
                     :join pullreq-post :on (= pullreq:id pullreq-post:pullreq)
                     :where (= pullreq:repository $s1) :group-by pullreq:number]
                    (oref repo id)))
      (puthash number count counts))
    counts))

(cl-defmethod forge--pull-topic ((repo forge-forgejo-repository) topic
                                 &optional (callback #'forge-refresh-buffer))
  (let* ((object (if (stringp topic) (forge-get-topic topic) topic))
         (number (if (numberp object) object (oref object number)))
         (inhibit-unread forge--inhibit-unread-discussion-status))
    (cl-labels ((received (data)
                  (forge--forgejo-fetch-topic-details
                   repo data
                   (lambda (data)
                     (let ((forge--inhibit-unread-discussion-status inhibit-unread))
                       (closql-with-transaction (forge-db)
                         (forge--forgejo-store-topic repo data)))
                     (when callback (funcall callback)))))
                (pullreq ()
                  (forge--forgejo-get repo
                    (format "/repos/:owner/:repo/pulls/%s" number) #'received)))
      (if (forge-pullreq-p object)
          (pullreq)
        (forge--forgejo-get
         repo (format "/repos/:owner/:repo/issues/%s" number)
         (lambda (data)
           (if (alist-get 'pull_request data)
               (pullreq)
             (received data)))
         nil nil
         (lambda (err headers status req)
           (if (and (numberp object)
                    (equal (seq-take (cdr err) 2) '(http 404)))
               (pullreq)
             (ghub--errorback err headers status req))))))))

(defun forge--forgejo-fetch-topic-details
    (repo data callback &optional errorback skip-comments)
  (let ((number (alist-get 'number data)))
    (cl-labels
        ((comments (data)
           (cond ((eq (alist-get 'comments data) 0)
                  (funcall callback (cons '(comments-data) data)))
                 (skip-comments (funcall callback data))
                 (t
                  (forge--forgejo-get
                   repo (format "/repos/:owner/:repo/issues/%s/comments" number)
                   (lambda (comments)
                     (funcall callback (cons (cons 'comments-data comments) data)))
                   nil t errorback)))))
      (if (and (assq 'base data) (not (assq 'requested_reviewers data)))
          (forge--forgejo-get
           repo (format "/repos/:owner/:repo/pulls/%s/reviews" number)
           (lambda (reviews)
             (comments (cons (cons 'requested_reviewers
                                   (forge--forgejo-requested-reviewers reviews))
                             data)))
           nil t errorback)
        (comments data)))))

(defun forge--forgejo-requested-reviewers (reviews)
  (seq-keep (lambda (review)
              (when (equal (alist-get 'state review) "REQUEST_REVIEW")
                (alist-get 'user review)))
            reviews))

(defun forge--forgejo-store-repository (repo data)
  (let-alist data
    (oset repo forge-id       (number-to-string .id))
    (oset repo created        .created_at)
    (oset repo updated        .updated_at)
    (oset repo parent         .parent.full_name)
    (oset repo description    .description)
    (oset repo homepage       .website)
    (oset repo default-branch .default_branch)
    (oset repo archived-p     .archived)
    (oset repo fork-p         .fork)
    (oset repo mirror-p       .mirror)
    (oset repo private-p      .private)
    (oset repo issues-p       .has_issues)
    (oset repo wiki-p         .has_wiki)
    (oset repo stars          .stars_count)
    (oset repo watchers       .watchers_count)
    (let ((id (oref repo id)))
      (when (assq 'assignees data)
        (oset repo assignees
              (mapcar (apply-partially #'forge--forgejo-assignee-row id) .assignees)))
      (when (assq 'labels data)
        (oset repo labels
              (mapcar (apply-partially #'forge--forgejo-label-row id) .labels)))
      (oset repo milestones
            (mapcar (apply-partially #'forge--forgejo-milestone-row id) .milestones)))
    (forge--forgejo-store-templates
     repo .issue-templates .issue-config .pullreq-template)))

(defun forge--forgejo-assignee-row (repo-id user)
  (let-alist user
    (list (forge--object-id repo-id .id) .login .full_name .id)))

(defun forge--forgejo-label-row (repo-id label)
  (let-alist label
    (list (forge--object-id repo-id .id) .name
          (concat "#" (downcase (string-remove-prefix "#" .color)))
          .description)))

(defun forge--forgejo-milestone-row (repo-id milestone)
  (let-alist milestone
    (list (forge--object-id repo-id .id) .id .title .created_at .updated_at
          .due_on .closed_at .description)))

(defun forge--forgejo-ensure-topic-metadata (repo-id table row-function data)
  ;; A notification or individual topic may be fetched before its repository.
  (when data
    (forge-sql [:insert-or-ignore-into $i1 :values $v2] table
               (mapcar (lambda (item)
                         (vconcat (cons repo-id (funcall row-function repo-id item))))
                       data))))

(defun forge--forgejo-fetch-pullreq-template (repo callback errorback)
  (let ((resource "/repos/:owner/:repo/contents"))
    (cl-labels
        ((find-template (entries)
           (seq-find (lambda (entry)
                       (let-alist entry
                         (and (equal .type "file")
                              (equal (downcase .name)
                                     "pull_request_template.md"))))
                     entries))
         (read-template (entry)
           (let-alist entry
             (forge--forgejo-get-optional
              repo (concat resource "/"
                           (mapconcat #'url-hexify-string
                                      (split-string .path "/") "/"))
              callback errorback)))
         (search-dirs (dirs root)
           (if-let ((dir (car dirs)))
               (forge--forgejo-get-optional
                repo (concat resource "/" dir)
                (lambda (entries)
                  (if-let ((entry (find-template entries)))
                      (read-template entry)
                    (search-dirs (cdr dirs) root)))
                errorback)
             (if-let ((entry (find-template root)))
                 (read-template entry)
               (funcall callback nil)))))
      (forge--forgejo-get-optional
       repo resource
       (lambda (entries)
         (let ((dirs (seq-keep (lambda (entry)
                                 (let-alist entry
                                   (and (equal .type "dir") .name)))
                               entries)))
           (search-dirs (seq-filter (lambda (dir) (member dir dirs))
                                    '(".forgejo" ".gitea" ".github" "docs"))
                        entries)))
       errorback))))

(defun forge--forgejo-store-templates (repo templates config pullreq)
  (let ((id (oref repo id))
        (links (alist-get 'contact_links config)))
    (oset repo topic-templates
          (append
           (mapcar
            (lambda (template)
              (let-alist template
                (let ((url (and .body
                                (concat
                                 (forge--format repo 'create-issue-url-format)
                                 "?template=" (url-hexify-string .file_name)))))
                  (list (forge--object-id id .file_name)
                        (if url 'link 'issue) .file_name .name .about .title
                        (unless url (concat "# " .title "\n\n" .content))
                        url nil nil nil .labels))))
            templates)
           (when (and (or templates links)
                      (alist-get 'blank_issues_enabled config t))
             (list (list (forge--object-id id "blank-issue")
                         'issue "zzz" "Blank issue" nil nil nil nil nil nil nil nil)))
           (mapcar (lambda (link)
                     (let-alist link
                       (list (forge--object-id id (concat "contact:" .url))
                             'link "zzz" .name .about nil nil .url nil nil nil nil)))
                   links)
           (let-alist pullreq
             (when (and .content (equal .encoding "base64"))
               (let* ((path .path)
                      (content (decode-coding-string (base64-decode-string .content)
                                                     'utf-8))
                      (parts (condition-case nil
                                 (forge--split-yaml-frontmatter content)
                               (error (list content)))))
                 (let-alist (cdr parts)
                   (list (list (forge--object-id id (concat "pullreq:" path))
                               'pullreq path (or .name "Pull request")
                               .about .title
                               (concat "# " .title "\n\n" (car parts))
                               nil nil nil nil .labels))))))))))

(defun forge--forgejo-store-topic (repo data)
  (let-alist data
    (let* ((pullreq-p (assq 'base data))
           (class (if pullreq-p 'forge-pullreq 'forge-issue))
           (id (forge--object-id class repo .number))
           (repo-id (oref repo id))
           (topic (or (closql-get (forge-db) id class)
                      (closql-insert (forge-db)
                                     (funcall class :id id :repository repo-id
                                              :number .number))))
           (updated (or .updated_at .created_at)))
      (let* ((previous (oref topic updated))
             (order (and previous updated
                         (time-subtract (date-to-time updated)
                                        (date-to-time previous))))
             (changed (and order (time-less-p 0 order))))
        ;; An individual refresh can finish while a repository pull is in flight.
        (unless (and order (time-less-p order 0))
          (oset topic their-id .id)
          (oset topic slug (format "#%s" .number))
          (oset topic state
                (cond (.merged 'merged)
                      ((equal .state "open") 'open)
                      (pullreq-p 'rejected)
                      (t 'completed)))
          (oset topic author .user.login)
          (oset topic title .title)
          (oset topic created .created_at)
          (oset topic closed (or .closed_at (and (equal .state "closed") 1)))
          (oset topic locked-p .is_locked)
          (oset topic milestone (forge--object-id repo-id .milestone.id))
          (oset topic body (forge--sanitize-string .body))
          (cond ((not (oref topic status))
                 (oset topic status 'done))
                ((and (not forge--inhibit-unread-discussion-status)
                      changed
                      (eq (oref topic status) 'done))
                 (oset topic status 'pending)))
          (oset topic updated updated)
          (forge--forgejo-ensure-topic-metadata
           repo-id 'label #'forge--forgejo-label-row .labels)
          (forge--forgejo-ensure-topic-metadata
           repo-id 'assignee #'forge--forgejo-assignee-row
           (append .assignees .requested_reviewers))
          (when .milestone
            (forge--forgejo-ensure-topic-metadata
             repo-id 'milestone #'forge--forgejo-milestone-row (list .milestone)))
          (forge--set-connections repo topic 'assignees .assignees)
          (forge--set-connections repo topic 'labels .labels)
          (when pullreq-p
            (oset topic merged (or .merged_at (and .merged 1)))
            (oset topic draft-p (if (assq 'draft data)
                                  .draft
                                (forge--forgejo-draft-p .title)))
            (oset topic editable-p .allow_maintainer_edit)
            (oset topic cross-repo-p (not (equal .base.repo_id .head.repo_id)))
            (oset topic base-ref .base.ref)
            (oset topic base-rev .base.sha)
            (oset topic base-repo .base.repo.full_name)
            (oset topic head-ref (and .head.repo .head.ref))
            (oset topic head-rev .head.sha)
            (oset topic head-user .head.repo.owner.login)
            (oset topic head-repo .head.repo.full_name)
            (forge--set-connections repo topic 'review-requests .requested_reviewers))
          (when (assq 'comments-data data)
            (forge--forgejo-store-comments topic .comments-data))))
      topic)))

(defun forge--forgejo-store-comments (topic comments)
  (let* ((pullreq-p (forge-pullreq-p topic))
         (class (if pullreq-p 'forge-pullreq-post 'forge-issue-post))
         (parent (if pullreq-p :pullreq :issue))
         (topic-id (oref topic id))
         (numbers (make-hash-table :test #'eql)))
    (dolist (comment comments)
      (let-alist comment
        (puthash .id t numbers)
        (closql-insert (forge-db)
                       (funcall class parent topic-id
                                :id (forge--object-id topic-id .id)
                                :number .id
                                :author .user.login
                                :created .created_at
                                :updated .updated_at
                                :body (forge--sanitize-string .body))
                       t)))
    (dolist (post (oref topic posts))
      (unless (gethash (oref post number) numbers)
        (closql-delete post)))))

;;; Notifications

(cl-defmethod forge--pull-notifications
  ((_class (subclass forge-forgejo-repository)) githost &optional callback)
  (let ((buffer (current-buffer))
        (host (forge--as-apihost githost)))
    (forge--msg nil t nil "Pulling notifications")
    (forge--forgejo-get
     host "/notifications"
     (lambda (notifications)
       (cl-labels
           ((next ()
              (if notifications
                  (let-alist (pop notifications)
                    (if-let ((type (pcase .subject.type
                                     ("Issue" 'issue)
                                     ((or "Pull" "PullRequest") 'pullreq)))
                             (number (forge--forgejo-url-number .subject.url)))
                        (let ((repo (forge-get-repository
                                     (list githost .repository.owner.login
                                           .repository.name) nil :valid?)))
                            (if repo
                                (forge--forgejo-fetch-notification
                                 (forge-get-repository repo nil :insert!)
                                 number type .id .subject.url .updated_at
                                 .unread #'next)
                              (next)))
                      (next)))
                (forge--msg nil t t "Pulling notifications")
                (when (buffer-live-p buffer)
                  (forge-refresh-buffer buffer))
                (when callback (funcall callback)))))
         (next)))
     '((status-types . "unread") (status-types . "read")
       (status-types . "pinned"))
     t)))

(defun forge--forgejo-fetch-notification
    (repo number type thread url updated unread callback)
  (forge--forgejo-get
   repo (format "/repos/:owner/:repo/%s/%s"
                (if (eq type 'issue) "issues" "pulls") number)
   (lambda (data)
     (forge--forgejo-fetch-topic-details
      repo data
      (lambda (data)
        (let ((forge--inhibit-unread-discussion-status t))
          (closql-with-transaction (forge-db)
            (let* ((topic (forge--forgejo-store-topic repo data))
                   (id (forge--object-id (oref repo id) thread))
                   (old (forge-get-notification id)))
              (cond ((and unread
                          (or (not old) (oref old last-read)
                              (not (equal (oref old updated) updated))))
                     (oset topic status 'unread))
                    ((and (not unread) old (not (oref old last-read))
                          (eq (oref topic status) 'unread))
                     (oset topic status 'pending)))
              (closql-insert (forge-db)
                             (forge-notification
                              :id id :thread-id thread :repository (oref repo id)
                              :type type :topic (oref topic id) :url url
                              :title (oref topic title) :reason nil
                              :updated updated :last-read (unless unread updated))
                             t))))
        (funcall callback))))
   nil nil
   (lambda (err headers status req)
     (if (equal (seq-take (cdr err) 2) '(http 404))
         (funcall callback)
       (ghub--errorback err headers status req)))))

;;; Repository discovery

(cl-defmethod forge--add-user-repos
  ((_class (subclass forge-forgejo-repository)) host user)
  (forge--forgejo-add-repositories host user "users"))

(cl-defmethod forge--add-organization-repos
  ((_class (subclass forge-forgejo-repository)) host org)
  (forge--forgejo-add-repositories host org "orgs"))

(defun forge--forgejo-add-repositories (host owner kind)
  (forge--forgejo-get
   (forge--as-apihost host)
   (format "/%s/%s/repos" kind (url-hexify-string owner))
   (lambda (data)
     (forge--batch-add-callback
      (forge--as-githost host) owner
      (mapcar (lambda (repo) (alist-get 'name repo)) data)))
   nil t))

;;; Mutations

(defun forge--forgejo-submit (object method resource params &optional callback)
  (forge--rest object method resource params
    :callback (or callback (forge--post-submit-callback))
    :errorback (forge--post-submit-errorback)))

(defun forge--forgejo-topic-resource (topic)
  (if (forge-pullreq-p topic)
      "/repos/:owner/:repo/pulls/:number"
    "/repos/:owner/:repo/issues/:number"))

(defun forge--forgejo-label-ids (repo labels)
  (vconcat (mapcar (lambda (label)
                     (string-to-number (forge--their-id label 'label repo)))
                   labels)))

(defun forge--forgejo-milestone-id (repo milestone)
  (if (and milestone (not (string-empty-p milestone)))
      (or (forge-sql1 [:select [number] :from milestone
                       :where (and (= repository $s1)
                                   (= title $s2))]
                      (oref repo id) milestone)
          (user-error "Unknown milestone %s" milestone))
    0))

(defun forge--forgejo-new-topic-fields (repo)
  (append
   (when forge--buffer-labels
     `((labels . ,(forge--forgejo-label-ids repo forge--buffer-labels))))
   (when forge--buffer-assignees
     `((assignees . ,(vconcat forge--buffer-assignees))))
   (when forge--buffer-milestone
     `((milestone . ,(forge--forgejo-milestone-id repo forge--buffer-milestone))))))

(cl-defmethod forge--submit-create-issue ((repo forge-forgejo-repository) _)
  (pcase-let ((`(,title . ,body) (forge--post-buffer-text)))
    (forge--forgejo-submit
     repo "POST" "/repos/:owner/:repo/issues"
     `((title . ,title)
       (body . ,body)
       ,@(forge--forgejo-new-topic-fields repo)))))

(cl-defmethod forge--create-pullreq-from-issue
  ((_repo forge-forgejo-repository) (issue forge-issue) source target)
  (let ((number (oref issue number))
        (title (oref issue title)))
    (forge--setup-post-buffer 'new-pullreq #'forge--submit-create-pullreq
      (format "new-pullreq-for-issue-%s" number)
      (format "Create pull-request for #%s on %%p" number)
      `((forge--buffer-base-branch ,target)
        (forge--buffer-head-branch ,source))
      (lambda ()
        (when (equal (buffer-string) "# ")
          (goto-char (point-max))
          (insert (format "%s\n\nCloses #%s\n" title number)))))))

(cl-defmethod forge--submit-create-pullreq ((repo forge-forgejo-repository) _)
  (pcase-let* ((`(,title . ,body) (forge--post-buffer-text))
               (`(,_base-remote . ,base)
                (magit-split-branch-name forge--buffer-base-branch))
               (`(,head-remote . ,head)
                (magit-split-branch-name forge--buffer-head-branch))
               (head-repo (forge-get-repository :stub head-remote))
               (cross-repo (not (forge-repository-equal repo head-repo))))
    (unless (equal (oref repo apihost) (oref head-repo apihost))
      (user-error "The source repository must be on the same Forgejo instance"))
    (forge--forgejo-submit
     repo "POST" "/repos/:owner/:repo/pulls"
     `((title . ,(if forge--buffer-draft-p
                     (forge--forgejo-draft-title title t)
                   title))
       (body . ,body)
       (base . ,base)
       (head . ,(if cross-repo (concat (oref head-repo owner) ":" head) head))
       ,@(forge--forgejo-new-topic-fields repo))
     (and cross-repo
          (apply-partially #'forge--forgejo-allow-maintainer-edit
                           repo (forge--post-submit-callback))))))

(defun forge--forgejo-allow-maintainer-edit (repo callback pullreq &rest args)
  (let-alist pullreq
    (if .allow_maintainer_edit
        (apply callback pullreq args)
      ;; The create endpoint does not accept this option.  Even when
      ;; editing it fails, submit the successful creation to the caller.
      (forge-rest repo "PATCH" (format "/repos/:owner/:repo/pulls/%s" .number)
        ((allow_maintainer_edit t))
        :callback (lambda (&rest _) (apply callback pullreq args))
        :errorback
        (lambda (&rest _)
          (message "Pull request #%s created, but enabling maintainer edits failed"
                   .number)
          (apply callback pullreq args))))))

(cl-defmethod forge--submit-create-post
  ((_repo forge-forgejo-repository) (topic forge-topic))
  (forge--forgejo-submit
   topic "POST" "/repos/:owner/:repo/issues/:number/comments"
   `((body . ,(string-trim (forge--buffer-substring-no-properties))))))

(cl-defmethod forge--submit-edit-post
  ((_repo forge-forgejo-repository) (post forge-post))
  (if (cl-typep post 'forge-topic)
      (pcase-let ((`(,title . ,body) (forge--post-buffer-text)))
        (forge--forgejo-submit post "PATCH" (forge--forgejo-topic-resource post)
                               `((title . ,title) (body . ,body))))
    (forge--forgejo-submit
     post "PATCH" "/repos/:owner/:repo/issues/comments/:number"
     `((body . ,(string-trim (forge--buffer-substring-no-properties)))))))

(cl-defmethod forge--delete-comment
  ((_repo forge-forgejo-repository) (post forge-post))
  (forge-rest post "DELETE" "/repos/:owner/:repo/issues/comments/:number")
  (closql-delete post)
  (forge-refresh-buffer))

(defun forge--forgejo-set-topic (topic method resource data)
  (forge--rest topic method resource data
    :callback (forge--set-field-callback topic)
    :errorback t))

(defun forge--forgejo-set-topic-field (topic field value)
  (forge--forgejo-set-topic topic "PATCH" (forge--forgejo-topic-resource topic)
                           (list (cons field value))))

(cl-defmethod forge--set-topic-title
  ((_repo forge-forgejo-repository) (topic forge-topic) title)
  (forge--forgejo-set-topic-field topic 'title title))

(cl-defmethod forge--set-topic-state
  ((_repo forge-forgejo-repository) (topic forge-topic) state)
  (forge--forgejo-set-topic-field
   topic 'state
   (pcase state
     ('open "open")
     ((or 'completed 'rejected) "closed")
     (_ (user-error "Forgejo cannot set the topic state to %s" state)))))

(defconst forge--forgejo-draft-prefix-regexp
  (concat "\\`" (regexp-opt '("WIP:" "[WIP]:")) "[[:space:]]*"))

(defun forge--forgejo-draft-p (title)
  (let ((case-fold-search t))
    (and title (string-match-p forge--forgejo-draft-prefix-regexp title))))

(defun forge--forgejo-draft-title (title draft)
  (let ((case-fold-search t))
    (if draft
        (if (forge--forgejo-draft-p title) title (concat "WIP: " title))
      (replace-regexp-in-string forge--forgejo-draft-prefix-regexp "" title))))

(cl-defmethod forge--set-topic-draft
  ((_repo forge-forgejo-repository) (topic forge-pullreq) draft)
  (forge--forgejo-set-topic-field
   topic 'title (forge--forgejo-draft-title (oref topic title) draft)))

(cl-defmethod forge--set-topic-labels
  ((repo forge-forgejo-repository) (topic forge-topic) labels)
  (forge--forgejo-set-topic topic "PUT" "/repos/:owner/:repo/issues/:number/labels"
                           `((labels . ,(forge--forgejo-label-ids repo labels)))))

(cl-defmethod forge--set-topic-milestone
  ((repo forge-forgejo-repository) (topic forge-topic) milestone)
  (forge--forgejo-set-topic topic "PATCH" "/repos/:owner/:repo/issues/:number"
                           `((milestone . ,(forge--forgejo-milestone-id repo milestone)))))

(cl-defmethod forge--set-topic-assignees
  ((_repo forge-forgejo-repository) (topic forge-topic) assignees)
  (forge--forgejo-set-topic-field topic 'assignees (vconcat assignees)))

(cl-defmethod forge--set-topic-review-requests
  ((_repo forge-forgejo-repository) (topic forge-pullreq) reviewers)
  (let* ((resource "/repos/:owner/:repo/pulls/:number/requested_reviewers")
         (data (forge-rest topic "GET" "/repos/:owner/:repo/pulls/:number"))
         (old (mapcar (lambda (user) (alist-get 'login user))
                      (if (assq 'requested_reviewers data)
                          (alist-get 'requested_reviewers data)
                        (forge--forgejo-requested-reviewers
                         (forge-rest topic "GET" "/repos/:owner/:repo/pulls/:number/reviews"
                           nil :unpaginate t)))))
         (add (cl-set-difference reviewers old :test #'equal))
         (remove (cl-set-difference old reviewers :test #'equal)))
    (when add
      (forge-rest topic "POST" resource ((reviewers (vconcat add)))))
    (when remove
      (forge-rest topic "DELETE" resource ((reviewers (vconcat remove)))))
    (funcall (forge--set-field-callback topic))))

(cl-defmethod forge--submit-approve-pullreq
  ((_repo forge-forgejo-repository) (topic forge-pullreq))
  (forge--forgejo-submit
   topic "POST" "/repos/:owner/:repo/pulls/:number/reviews"
   `((event . "APPROVED")
     (body . ,(string-trim (forge--buffer-substring-no-properties))))))

(cl-defmethod forge--submit-request-changes
  ((_repo forge-forgejo-repository) (topic forge-pullreq))
  (forge--forgejo-submit
   topic "POST" "/repos/:owner/:repo/pulls/:number/reviews"
   `((event . "REQUEST_CHANGES")
     (body . ,(string-trim (forge--buffer-substring-no-properties))))))

(cl-defmethod forge--merge-pullreq
  ((_repo forge-forgejo-repository) (topic forge-pullreq) hash method)
  (forge-rest topic "POST" "/repos/:owner/:repo/pulls/:number/merge"
    ((Do (symbol-name method))
     (and hash (head_commit_id hash))))
  (funcall (forge--set-field-callback topic)))

(cl-defmethod forge--fork-repository ((repo forge-forgejo-repository) fork _all)
  (let* ((owner (url-hexify-string fork))
         (name (url-hexify-string (oref repo name)))
         (resource (format "/repos/%s/%s" owner name)))
    (unless (forge--rest repo "GET" resource nil :noerror t)
      (forge--rest repo "POST" "/repos/:owner/:repo/forks"
        (if (equal fork (ghub--username repo))
            "{}"
          `((organization . ,fork)))))
    (ghub-wait resource nil :auth 'forge :forge 'forgejo
               :host (oref repo apihost))))

(cl-defmethod forge--set-default-branch ((repo forge-forgejo-repository) branch)
  (forge-rest repo "PATCH" "/repos/:owner/:repo" ((default_branch branch)))
  (oset repo default-branch branch)
  (magit-call-git "remote" "set-head" "--auto" (oref repo remote)))

(cl-defmethod forge--rename-branch
  ((repo forge-forgejo-repository) new old)
  (forge-rest repo "PATCH"
    (concat "/repos/:owner/:repo/branches/" (url-hexify-string old))
    ((name new)))
  (when (equal (oref repo default-branch) old)
    (oset repo default-branch new))
  (magit-call-git "fetch" "--prune" (oref repo remote)))

;;; _
(provide 'forge-forgejo)
;;; forge-forgejo.el ends here
