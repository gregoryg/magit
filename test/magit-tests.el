;;; magit-tests.el --- Tests for Magit  -*- lexical-binding:t; coding:utf-8 -*-

;; Copyright (C) 2008-2026 The Magit Project Contributors

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Magit is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; Magit is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Magit.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tramp)
(require 'tramp-sh)

(require 'magit)

(defun magit-test-init-repo (dir &rest args)
  (let ((magit-git-global-arguments
         (nconc (list "-c" "init.defaultBranch=master")
                magit-git-global-arguments)))
    (magit-git "init" args dir)))

(defmacro magit-with-test-directory (&rest body)
  (declare (indent 0) (debug t))
  (let ((dir (make-symbol "dir")))
    `(let ((,dir (file-name-as-directory (make-temp-file "magit-" t)))
           (magit-git-global-arguments
            (nconc (list "-c" "protocol.file.allow=always")
                   (list "-c" "tag.gpgsign=false")
                   (list "-c" "user.name=\"A U Thor\"")
                   (list "-c" "user.email=\"a.u.thor@example.com\"")
                   magit-git-global-arguments)))
       (let ((default-directory (file-truename ,dir)))
         ,@(static-if (fboundp 'handler-bind) ;Emacs >= 30.1
               `((handler-bind
                     ((error (lambda (_)
                               (message "Keeping test directory:\n  %s" ,dir))))
                   ,@body))
             body))
       (delete-directory ,dir t))))

(defmacro magit-with-test-repository (&rest body)
  (declare (indent 0) (debug t))
  `(magit-with-test-directory (magit-test-init-repo ".") ,@body))

(defmacro magit-with-bare-test-repository (&rest body)
  (declare (indent 1) (debug t))
  `(magit-with-test-directory (magit-test-init-repo "." "--bare") ,@body))

(defun magit-test-visible-text (&optional raw)
  (save-excursion
    (let (chunks)
      (goto-char (point-min))
      (while (let ((to (next-single-char-property-change (point) 'invisible)))
               (unless (invisible-p (point))
                 (push (buffer-substring-no-properties (point) to) chunks))
               (goto-char to)
               (< (point) (point-max))))
      (let ((result (string-join (nreverse chunks))))
        (unless raw
          (setq result (string-trim result)))
        result))))

;;; Git

(ert-deftest magit--with-safe-default-directory ()
  (magit-with-test-directory
    (let ((find-file-visit-truename nil))
      (should (equal (magit-toplevel "repo/")
                     (magit-toplevel (expand-file-name "repo/"))))
      (should (equal (magit-toplevel "repo")
                     (magit-toplevel (expand-file-name "repo/")))))))

(ert-deftest magit-toplevel:basic ()
  (let ((find-file-visit-truename nil))
    (magit-with-test-directory
      (magit-test-init-repo "repo")
      (magit-test-magit-toplevel)
      (should (equal (magit-toplevel   "repo/.git/")
                     (expand-file-name "repo/")))
      (should (equal (magit-toplevel   "repo/.git/objects/")
                     (expand-file-name "repo/")))
      (should (equal (magit-toplevel   "repo-link/.git/")
                     (expand-file-name "repo-link/")))
      (should (equal (magit-toplevel   "repo-link/.git/objects/")
                     ;; We could theoretically return "repo-link/"
                     ;; here by going up until `--git-dir' gives us
                     ;; "." .  But that would be a bit risky and Magit
                     ;; never goes there anyway, so it's not worth it.
                     ;; But in the doc-string we say we cannot do it.
                     (expand-file-name "repo/"))))))

(ert-deftest magit-toplevel:submodule ()
  (let ((find-file-visit-truename nil))
    (magit-with-test-directory
      (magit-test-init-repo "remote")
      (let ((default-directory (expand-file-name "remote/")))
        (magit-git "commit" "-m" "init" "--allow-empty"))
      (magit-test-init-repo "super")
      (setq default-directory (expand-file-name "super/"))
      (magit-git "submodule" "add" "../remote" "repo/")
      (magit-test-magit-toplevel)
      (should (equal (magit-toplevel   ".git/modules/repo/")
                     (expand-file-name "repo/")))
      (should (equal (magit-toplevel   ".git/modules/repo/objects/")
                     (expand-file-name "repo/"))))))

(defun magit-test-magit-toplevel ()
  ;; repo
  (make-directory "repo/subdir/subsubdir" t)
  (should (equal (magit-toplevel   "repo/")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "repo/")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "repo/subdir/")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "repo/subdir/subsubdir/")
                 (expand-file-name "repo/")))
  ;; repo-link
  (make-symbolic-link "repo" "repo-link")
  (should (equal (magit-toplevel   "repo-link/")
                 (expand-file-name "repo-link/")))
  (should (equal (magit-toplevel   "repo-link/subdir/")
                 (expand-file-name "repo-link/")))
  (should (equal (magit-toplevel   "repo-link/subdir/subsubdir/")
                 (expand-file-name "repo-link/")))
  ;; *subdir-link
  (make-symbolic-link "repo/subdir"           "subdir-link")
  (make-symbolic-link "repo/subdir/subsubdir" "subsubdir-link")
  (should (equal (magit-toplevel   "subdir-link/")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "subdir-link/subsubdir/")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "subsubdir-link")
                 (expand-file-name "repo/")))
  ;; subdir-link-indirect
  (make-symbolic-link "subdir-link" "subdir-link-indirect")
  (should (equal (magit-toplevel   "subdir-link-indirect")
                 (expand-file-name "repo/")))
  ;; wrap/*link
  (magit-test-init-repo "wrap")
  (make-symbolic-link "../repo"                  "wrap/repo-link")
  (make-symbolic-link "../repo/subdir"           "wrap/subdir-link")
  (make-symbolic-link "../repo/subdir/subsubdir" "wrap/subsubdir-link")
  (should (equal (magit-toplevel   "wrap/repo-link/")
                 (expand-file-name "wrap/repo-link/")))
  (should (equal (magit-toplevel   "wrap/subdir-link")
                 (expand-file-name "repo/")))
  (should (equal (magit-toplevel   "wrap/subsubdir-link")
                 (expand-file-name "repo/"))))

(ert-deftest magit-in-bare-repo ()
  "Test `magit-bare-repo-p' in a bare repository."
  (magit-with-bare-test-repository
    (should (magit-bare-repo-p))))

(ert-deftest magit-in-non-bare-repo ()
  "Test `magit-bare-repo-p' in a non-bare repository."
  (magit-with-test-repository
    (should-not (magit-bare-repo-p))))

(defun magit-test-magit-get ()
  (should (equal (magit-get-all "a.b") '("val1" "val2")))
  (should (equal (magit-get "a.b") "val2"))
  (let ((default-directory (expand-file-name "../remote/")))
    (should (equal (magit-get "a.b") "remote-value")))
  (should (equal (magit-get "CAM.El.Case.VAR") "value"))
  (should (equal (magit-get "a.b2") "line1\nline2")))

(ert-deftest magit-get ()
  (magit-with-test-directory
   (magit-test-init-repo "remote")
   (let ((default-directory (expand-file-name "remote/")))
     (magit-git "commit" "-m" "init" "--allow-empty")
     (magit-git "config" "a.b" "remote-value"))
   (magit-test-init-repo "super")
   (setq default-directory (expand-file-name "super/"))
   ;; Some tricky cases:
   ;; Multiple config values.
   (magit-git "config" "a.b" "val1")
   (magit-git "config" "--add" "a.b" "val2")
   ;; CamelCase variable names.
   (magit-git "config" "Cam.El.Case.Var" "value")
   ;; Values with newlines.
   (magit-git "config" "a.b2" "line1\nline2")
   ;; Config variables in submodules.
   (magit-git "submodule" "add" "../remote" "repo/")

   (magit-test-magit-get)
   (let ((magit--refresh-cache (list (cons 0 0))))
     (magit-test-magit-get))))

(ert-deftest magit-get-boolean ()
  (magit-with-test-repository
    (magit-git "config" "a.b" "true")
    (should     (magit-get-boolean "a.b"))
    (should     (magit-get-boolean "a" "b"))
    (magit-git "config" "a.b" "false")
    (should-not (magit-get-boolean "a.b"))
    (should-not (magit-get-boolean "a" "b"))
    ;; Multiple values, last one wins.
    (magit-git "config" "--add" "a.b" "true")
    (should     (magit-get-boolean "a.b"))
    (let ((magit--refresh-cache (list (cons 0 0))))
     (should    (magit-get-boolean "a.b")))))

(ert-deftest magit-get-{current|next}-tag ()
  (magit-with-test-repository
    (magit-git "commit" "-m" "1" "--allow-empty")
    (should (equal (magit-get-current-tag) nil))
    (should (equal (magit-get-next-tag)    nil))
    (magit-git "tag" "1")
    (should (equal (magit-get-current-tag) "1"))
    (should (equal (magit-get-next-tag)    nil))
    (magit-git "commit" "-m" "2" "--allow-empty")
    (magit-git "tag" "2")
    (should (equal (magit-get-current-tag) "2"))
    (should (equal (magit-get-next-tag)    nil))
    (magit-git "commit" "-m" "3" "--allow-empty")
    (should (equal (magit-get-current-tag) "2"))
    (should (equal (magit-get-next-tag)    nil))
    (magit-git "commit" "-m" "4" "--allow-empty")
    (magit-git "tag" "4")
    (magit-git "reset" "HEAD~")
    (should (equal (magit-get-current-tag) "2"))
    (should (equal (magit-get-next-tag)    "4"))))

(ert-deftest magit-list-{|local-|remote-}branch-names ()
  (magit-with-test-repository
    (magit-git "commit" "-m" "init" "--allow-empty")
    (magit-git "update-ref" "refs/remotes/foobar/master" "master")
    (magit-git "update-ref" "refs/remotes/origin/master" "master")
    (should (equal (magit-list-branch-names)
                   (list "master" "foobar/master" "origin/master")))
    (should (equal (magit-list-local-branch-names)
                   (list "master")))
    (should (equal (magit-list-remote-branch-names)
                   (list "foobar/master" "origin/master")))
    (should (equal (magit-list-remote-branch-names "origin")
                   (list "origin/master")))
    (should (equal (magit-list-remote-branch-names "origin" t)
                   (list "master")))))

;;; Prompts

(ert-deftest magit-process:match-prompt-nil-when-no-match ()
  (should (null (magit-process-match-prompt '("^foo: ?$") "bar: "))))

(ert-deftest magit-process:match-prompt-non-nil-when-match ()
  (should (magit-process-match-prompt '("^foo: ?$") "foo: ")))

(ert-deftest magit-process:match-prompt-match-non-first-prompt ()
  (should (magit-process-match-prompt '("^bar: ?$ " "^foo: ?$") "foo: ")))

(ert-deftest magit-process:match-prompt-suffixes-prompt ()
  (let ((prompts '("^foo: ?$")))
    (should (equal (magit-process-match-prompt prompts "foo:")  "foo: "))
    (should (equal (magit-process-match-prompt prompts "foo: ") "foo: "))))

(ert-deftest magit-process:match-prompt-preserves-match-group ()
  (let* ((prompts '("^foo '\\(?99:.*\\)': ?$"))
         (prompt (magit-process-match-prompt prompts "foo 'bar':")))
    (should (equal prompt "foo 'bar': "))
    (should (equal (match-str 99 "foo 'bar':") "bar"))))

(ert-deftest magit-process:password-prompt-regexps ()
  (cl-flet ((m (prompt)
              (and (magit-process-match-prompt
                    magit-process-password-prompt-regexps prompt)
                   (or (match-str 99 prompt) t))))
    ;; History of `magit-process-password-prompt-regexps':
    ;; a36a801cc2 Initial noisy version.
    ;; 2a3bbc3c53 First cleanup.
    ;;   "^\\(Enter \\)?[Pp]assphrase\\( for key '.*'\\)?: ?$"
    ;;   "^\\(Enter \\)?[Pp]assword\\( for '.*'\\)?: ?$"
    ;;   "^.*'s password: ?$"
    ;;   "^Yubikey for .*: ?$")
    (should (eq (m "Passphrase: ") t))
    (should (eq (m "Enter passphrase: ") t))
    (should (eq (m "Enter passphrase for key '/home/me/.ssh/id_rsa': ") t))
    (should (eq (m "Password: ") t))
    (should (equal (m "Password for 'https://example.com': ") "example.com"))
    (should (eq (m "Yubikey for foobar: ") t))
    ;; 272f2069a3 Support for "RSA " in passphrase prompt.
    ;;   $ strings $(which ssh) | grep -i passphrase
    ;;   Nowadays this only gives:
    ;;   Enter passphrase for key '%.100s':
    ;;   So this is only necessary for historic versions.
    (should (eq (m "Enter passphrase for RSA key '/home/me/.ssh/id_rsa': ") t))
    ;; #2736 Support pcsc-lite (version 1.8.14 on NixOS).
    (should (eq (m "Enter PIN for 'PIV_II (PIV Card Holder pin)':") t))
    ;; #3651 Don't include "https://" in host match.
    (should (equal (m "Password for 'https://me@magit.vc':") "me@magit.vc"))
    ;; #4025 Don't require quotes around host match.
    (should (equal (m "Password for ahihi@foo:") "ahihi@foo"))
    ;; #4076 Support GnuPG for PGP and SSH keys.
    (should (eq (m "│ Please enter the passphrase to unlock the OpenPGP secret key:  │") t))
    (should (eq (m "│ Please enter the passphrase for the ssh key: │") t))
    ;; #4318 Support git-credential-manager-core.
    (should (eq (m "Token: ") t))
    ;; #4992 Support openssh (version 9.1p1).
    (should (equal (m "(user@host) Password for user@host: ") "user@host"))
    ;; #5257 Support another prompt (by what?).
    (should (equal (m "volumio@192.168.0.211's password: ") "volumio@192.168.0.211"))
    ;; #5288 Major rewrite, adding this test and history.
    ))

(ert-deftest magit-process:password-prompt ()
  (let ((magit-process-find-password-functions
         (list (lambda (host) (and (string= host "www.host.com") "mypasswd")))))
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (_process string) string)))
      (should (string-equal (magit-process-password-prompt
                             nil "Password for 'www.host.com':")
                            "mypasswd\n")))))

(ert-deftest magit-process:password-prompt-observed ()
  (with-temp-buffer
    (cl-letf* ((test-proc (start-process
                           "dummy-proc" (current-buffer)
                           (concat invocation-directory invocation-name)
                           "-Q" "--batch" "--eval" "(read-string \"\")"))
               ((symbol-function 'read-passwd)
                (lambda (_) "mypasswd"))
               (sent-strings nil)
               ((symbol-function 'process-send-string)
                (lambda (_proc string) (push string sent-strings))))
      ;; Don't get stuck when we close the buffer.
      (set-process-query-on-exit-flag test-proc nil)
      ;; Try some example passphrase prompts, reported by users.
      (dolist (prompt '("
Enter passphrase for key '/home/user/.ssh/id_rsa': "
                        ;; Openssh 8.0 sends carriage return.
                        "\
\rEnter passphrase for key '/home/user/.ssh/id_ed25519': "))
        (magit-process-filter test-proc prompt)
        (should (equal (pop sent-strings) "mypasswd\n")))
      (should (null sent-strings)))))

;;; Clone

(ert-deftest magit-clone:--name-to-url-format-defaults ()
  (magit-with-test-repository
   (magit-git "config" "--add" "sourcehut.user" "~shuser")
   (magit-git "config" "--add" "github.user" "ghuser")
   (magit-git "config" "--add" "gitlab.user" "gluser")
   ;; No explicit service
   (should (string-equal (magit-clone--name-to-url "a/b")
                         "git@github.com:a/b.git"))
   (should (string-equal (magit-clone--name-to-url "b")
                         "git@github.com:ghuser/b.git"))
   ;; User in config
   (should (string-equal (magit-clone--name-to-url "gh:b")
                         "git@github.com:ghuser/b.git"))
   (should (string-equal (magit-clone--name-to-url "gl:n")
                         "git@gitlab.com:gluser/n.git"))
   (should (string-equal (magit-clone--name-to-url "sh:l")
                         "git@git.sr.ht:~shuser/l"))
   ;; Explicit user (abbreviated service names)
   (should (string-equal (magit-clone--name-to-url "gh:a/b")
                         "git@github.com:a/b.git"))
   (should (string-equal (magit-clone--name-to-url "gl:t/s")
                         "git@gitlab.com:t/s.git"))
   (should (string-equal (magit-clone--name-to-url "sh:~x/y")
                         "git@git.sr.ht:~x/y"))
   ;; Explicit user (long service names)
   (should (string-equal (magit-clone--name-to-url "github:a1/b1")
                         "git@github.com:a1/b1.git"))
   (should (string-equal (magit-clone--name-to-url "gitlab:t1/s1")
                         "git@gitlab.com:t1/s1.git"))
   (should (string-equal (magit-clone--name-to-url "sourcehut:~x1/y1")
                         "git@git.sr.ht:~x1/y1"))))

(ert-deftest magit-clone:--name-to-url-format-single-string ()
  (let ((magit-clone-url-format "bird@%h:%n.git")
        (magit-clone-name-alist
         '(("\\`\\(?:github:\\|gh:\\)?\\([^:]+\\)\\'" "github.com" "u")
           ("\\`\\(?:gitlab:\\|gl:\\)\\([^:]+\\)\\'" "gitlab.com" "u"))))
    (should (string-equal (magit-clone--name-to-url "gh:a/b")
                          "bird@github.com:a/b.git"))
    (should (string-equal (magit-clone--name-to-url "gl:a/b")
                          "bird@gitlab.com:a/b.git"))
    (should (string-equal (magit-clone--name-to-url "github:c/d")
                          "bird@github.com:c/d.git"))
    (should (string-equal (magit-clone--name-to-url "gitlab:c/d")
                          "bird@gitlab.com:c/d.git"))))

(ert-deftest magit-clone:--name-to-url-format-bad-type-throws-error ()
  (let ((magit-clone-url-format 3))
    (should-error (magit-clone--name-to-url "gh:a/b")
                  :type 'user-error)))

(ert-deftest magit-clone:--name-to-url-format-alist-different-urls-per-hostname ()
  (let ((magit-clone-name-alist
         '(("\\`\\(?:example:\\|ex:\\)\\([^:]+\\)\\'" "git.example.com" "foouser")
           ("\\`\\(?:gh:\\)?\\([^:]+\\)\\'" "github.com" "u")))
        (magit-clone-url-format
         '(("git.example.com" . "cow@%h:~%n")
           (t . "git@%h:%n.git"))))
    (should (string-equal (magit-clone--name-to-url "gh:a/b")
                          "git@github.com:a/b.git"))
    (should (string-equal (magit-clone--name-to-url "ex:a/b")
                          "cow@git.example.com:~a/b"))
    (should (string-equal (magit-clone--name-to-url "example:x/y")
                          "cow@git.example.com:~x/y"))
    (should (string-equal (magit-clone--name-to-url "ex:c")
                          "cow@git.example.com:~foouser/c"))))

(ert-deftest magit-clone:--name-to-url-format-alist-no-fallback-throws-error ()
  (let ((magit-clone-url-format '(("fail.example.com" . "git@%h:~%n"))))
    (should-error (magit-clone--name-to-url "gh:a/b")
                  :type 'user-error)))

;;; Status

(defun magit-test-get-section (list file)
  (magit-status-setup-buffer default-directory)
  (magit-section-show-level-4-all)
  (seq-find (##equal (oref % value) file)
            (oref (magit-get-section `(,list (status)))
                  children)))

(ert-deftest magit-status:file-sections ()
  (magit-with-test-repository
    (cl-flet ((modify (file) (with-temp-file file
                               (insert (make-temp-name "content")))))
      (modify "file")
      (modify "file with space")
      (modify "file with äöüéλ")
      (should (magit-test-get-section '(untracked) "file"))
      (should (magit-test-get-section '(untracked) "file with space"))
      (should (magit-test-get-section '(untracked) "file with äöüéλ"))
      (magit-stage-modified t)
      (should (magit-test-get-section '(staged) "file"))
      (should (magit-test-get-section '(staged) "file with space"))
      (should (magit-test-get-section '(staged) "file with äöüéλ"))
      (magit-git "add" ".")
      (modify "file")
      (modify "file with space")
      (modify "file with äöüéλ")
      (should (magit-test-get-section '(unstaged) "file"))
      (should (magit-test-get-section '(unstaged) "file with space"))
      (should (magit-test-get-section '(unstaged) "file with äöüéλ")))))

(ert-deftest magit-status:log-sections ()
  (magit-with-test-repository
    (magit-git "commit" "-m" "common" "--allow-empty")
    (magit-git "commit" "-m" "unpulled" "--allow-empty")
    (magit-git "remote" "add" "origin" "/origin")
    (magit-git "update-ref" "refs/remotes/origin/master" "master")
    (magit-git "branch" "--set-upstream-to=origin/master")
    (magit-git "reset" "--hard" "HEAD~")
    (magit-git "commit" "-m" "unpushed" "--allow-empty")
    (should (magit-test-get-section
             '(unpulled . "..@{upstream}")
             (magit-rev-parse "--short" "origin/master")))
    (should (magit-test-get-section
             '(unpushed . "@{upstream}..")
             (magit-rev-parse "--short" "master")))))

(ert-deftest magit-status:section-commands ()
  (magit-with-test-repository
    (magit-git "commit" "-m" "dummy" "--allow-empty")
    (with-current-buffer (magit-status-setup-buffer)
      (magit-section-show-level-1-all)
      (should (string-match-p
               "\\`Head:[[:space:]]+master dummy\n\nRecent commits\\'"
               (magit-test-visible-text)))
      (magit-section-show-level-2-all)
      (should (string-match-p
               "\\`Head:[[:space:]]+master dummy\n
Recent commits\n[[:xdigit:]]\\{7,\\} master dummy\\'"
               (magit-test-visible-text)))
      (goto-char (point-min))
      (search-forward "Recent")
      (magit-section-show-level-1)
      (should (string-match-p
               "\\`Head:[[:space:]]+master dummy\n\nRecent commits\\'"
               (magit-test-visible-text))))))

;;; Reading a Repository

(ert-deftest magit-list-repos-uniquify:tramp ()
  (let* ((uniquify-separator "/")
         (local "/home/user/src/repo/")
         (remote (concat "/ssh:host:" local))
         (other (concat "/ssh:jump|ssh:host:" local))
         (repos (magit-list-repos-uniquify
                 `(("repo" . ,local)
                   ("repo" . ,remote)
                   ("repo" . ,other)))))
    (should (equal (cdr (assoc "repo/src/user/home/" repos)) local))
    (should (equal (cdr (assoc "repo/src/user/home//ssh:host:" repos)) remote))
    (should (equal (cdr (assoc "repo/src/user/home//ssh:jump|ssh:host:" repos))
                   other))))

(ert-deftest magit-list-repos-uniquify:separator ()
  (let* ((uniquify-separator " :: ")
         (repos (magit-list-repos-uniquify
                 '(("repo" . "/one/src/repo/")
                   ("repo" . "/two/src/repo/")
                   ("repo" . "/three/repo/")
                   ("repo" . "/three/repo/")
                   ("other" . "/one/other/")))))
    (should (length= repos 4))
    (should (equal (cdr (assoc "repo :: src :: one" repos)) "/one/src/repo/"))
    (should (equal (cdr (assoc "repo :: src :: two" repos)) "/two/src/repo/"))
    (should (equal (cdr (assoc "repo :: three" repos)) "/three/repo/"))
    (should (equal (cdr (assoc "other" repos)) "/one/other/"))))

(ert-deftest magit-list-repos-uniquify:ambiguous-name ()
  ;; Appending "src" yields the basename of the third repository.
  (let* ((uniquify-separator "")
         (repos (magit-list-repos-uniquify
                 '(("repo" . "/src/repo/")
                   ("repo" . "/lib/repo/")
                   ("reposrc" . "/reposrc/")))))
    (should (length= repos 3))
    (dolist (dir '("/src/repo/" "/lib/repo/" "/reposrc/"))
      (should (equal (cdr (assoc (car (rassoc dir repos)) repos)) dir)))))

;;; Repository List

(defmacro magit-test-with-repolist (&rest body)
  "Evaluate BODY in a list of the repositories \"a\", \"b\" and \"c\"."
  (declare (indent 0) (debug t))
  `(magit-with-test-directory
     (dolist (name '("a" "b" "c"))
       (magit-test-init-repo name))
     (let ((magit-repository-directories (list (cons default-directory 1))))
       (with-temp-buffer
         (magit-repolist-mode)
         (magit-repolist-setup-1)
         (magit-repolist-refresh)
         ,@body))))

(defun magit-test-repolist-name ()
  "Return the name of the repository at point, or nil."
  (and-let* ((id (tabulated-list-get-id)))
    (file-name-nondirectory (directory-file-name id))))

(defun magit-test-repolist-mark (fn &rest names)
  "Call FN on the line of each repository in NAMES."
  (dolist (name names)
    (goto-char (point-min))
    (while (and (not (equal (magit-test-repolist-name) name))
                (zerop (forward-line))))
    (should (equal (magit-test-repolist-name) name))
    (funcall fn)))

(defun magit-test-repolist-marked ()
  "Return the sorted names of the repositories marked with \"*\"."
  (sort (mapcar (lambda (id) (file-name-nondirectory (directory-file-name id)))
                (magit-repolist--marked-repos ?*))
        #'string<))

(ert-deftest magit-repolist-mark:redraw ()
  (magit-test-with-repolist
    (magit-test-repolist-mark #'magit-repolist-mark "a" "c")
    (should (equal (magit-test-repolist-marked) '("a" "c")))
    (revert-buffer)
    (should (equal (magit-test-repolist-marked) '("a" "c")))
    (tabulated-list-sort 0)
    (should (equal (magit-test-repolist-marked) '("a" "c")))))

(ert-deftest magit-repolist-mark:fetch ()
  ;; Running Git in a repository refreshes the list, as fetching
  ;; synchronously did.  Do that directly, so that this test neither
  ;; depends on how `magit-repolist-fetch' works nor leaves a process.
  (magit-test-with-repolist
    (magit-test-repolist-mark #'magit-repolist-mark "b")
    (magit-repolist--mapc (##magit-run-git "remote" "update")
                          (magit-repolist--get-repos ?*))
    (should (equal (magit-test-repolist-marked) '("b")))))

(ert-deftest magit-repolist-unmark-all ()
  (magit-test-with-repolist
    (magit-repolist-unmark-all)
    (should-not (magit-test-repolist-marked))
    (magit-test-repolist-mark #'magit-repolist-mark "a" "b" "c")
    (magit-test-repolist-mark #'magit-repolist-unmark "b")
    (revert-buffer)
    (should (equal (magit-test-repolist-marked) '("a" "c")))
    (magit-repolist-unmark-all)
    (should-not (magit-test-repolist-marked))
    (revert-buffer)
    (should-not (magit-test-repolist-marked))))

(defun magit-test-repolist-group ()
  "Show \"a\" and \"b\" in group \"First group\", and \"c\" in \"Second group\"."
  (setq tabulated-list-groups
        (lambda ()
          (let ((first (list "First group"))
                (second (list "Second group")))
            (dolist (entry tabulated-list-entries)
              (push entry (cdr (if (equal (file-name-nondirectory
                                           (directory-file-name (car entry)))
                                          "c")
                                   second
                                 first))))
            (list first second))))
  (tabulated-list-print))

(defun magit-test-repolist-goto-heading (heading)
  "Move to the line showing HEADING."
  (goto-char (point-min))
  (re-search-forward (concat "^" (regexp-quote heading) "$"))
  (goto-char (pos-bol)))

(defun magit-test-repolist-line ()
  "Return the text of the current line."
  (buffer-substring-no-properties (pos-bol) (pos-eol)))

(ert-deftest magit-repolist-mark:group ()
  (skip-unless (boundp 'tabulated-list-groups))
  (magit-test-with-repolist
    (magit-test-repolist-group)
    (magit-test-repolist-goto-heading "First group")
    (magit-repolist-mark)
    (should (equal (magit-test-repolist-marked) '("a" "b")))
    (should (equal (magit-test-repolist-line) "Second group"))
    (magit-repolist-mark)
    (should (equal (magit-test-repolist-marked) '("a" "b" "c")))
    (should (eobp))
    (magit-test-repolist-goto-heading "First group")
    (magit-repolist-unmark)
    (should (equal (magit-test-repolist-marked) '("c")))
    (should (equal (magit-test-repolist-line) "Second group"))
    (magit-test-repolist-goto-heading "First group")
    (should (equal (magit-test-repolist-line) "First group"))
    (revert-buffer)
    (should (equal (magit-test-repolist-marked) '("c")))))

(ert-deftest magit-repolist-mark:group-padding ()
  ;; The first mark prints the list again to make room for marks.
  (skip-unless (boundp 'tabulated-list-groups))
  (magit-test-with-repolist
    (magit-test-repolist-group)
    (should (zerop tabulated-list-padding))
    (magit-test-repolist-goto-heading "Second group")
    (magit-repolist-mark)
    (should (equal (magit-test-repolist-marked) '("c")))))

(ert-deftest magit-repolist-mark:group-entry ()
  (skip-unless (boundp 'tabulated-list-groups))
  (magit-test-with-repolist
    (magit-test-repolist-group)
    (magit-test-repolist-mark #'magit-repolist-mark "a")
    (should (equal (magit-test-repolist-marked) '("a")))
    (should (magit-test-repolist-name))
    (magit-test-repolist-mark #'magit-repolist-unmark "a")
    (should-not (magit-test-repolist-marked))))

(ert-deftest magit-repolist-column-version:no-commits ()
  (magit-with-test-repository
    (should-not (magit-repolist-column-version nil))))

(ert-deftest magit-repolist-column-version:no-commits-staged ()
  (magit-with-test-repository
    (with-temp-file "file" (insert "content\n"))
    (magit-git "add" "file")
    (should-not (magit-repolist-column-version nil))))

(defun magit-test-repolist-insert-groups ()
  "List three fake repositories in two groups in the current buffer.
Like the mark, the group headings begin with \"*\"."
  (magit-repolist-mode)
  (setq tabulated-list-format [("Name" 10 t)])
  (tabulated-list-init-header)
  (setq-local tabulated-list-groups
              '(("* One" ("/a/" ["a"]) ("/b/" ["b"]))
                ("* Two" ("/c/" ["c"]))))
  (tabulated-list-print))

(defun magit-test-repolist-goto (id)
  "Move to the line of the repository with ID."
  (goto-char (point-min))
  (while (and (not (equal (tabulated-list-get-id) id))
              (zerop (forward-line))))
  (should (equal (tabulated-list-get-id) id)))

(ert-deftest magit-repolist--marked-repos:groups ()
  (skip-unless (boundp 'tabulated-list-groups))
  (with-temp-buffer
    (magit-test-repolist-insert-groups)
    (dolist (id '("/a/" "/c/"))
      (magit-test-repolist-goto id)
      (magit-repolist-mark))
    (should (equal (sort (magit-repolist--marked-repos ?*) #'string<)
                   '("/a/" "/c/")))
    (should (equal (sort (magit-repolist--marked-repos)
                         (lambda (a b) (string< (cdr a) (cdr b))))
                   '((?* . "/a/") (?* . "/c/"))))))

(ert-deftest magit-repolist--mapc:groups ()
  (skip-unless (boundp 'tabulated-list-groups))
  (with-temp-buffer
    (magit-test-repolist-insert-groups)
    (let (dirs)
      (magit-repolist--mapc (lambda () (push default-directory dirs)) 'all)
      (should (equal (nreverse dirs) '("/a/" "/b/" "/c/"))))))

(defmacro magit-test-with-fetch-repolist (&rest body)
  "Evaluate BODY in a list of repositories with different remotes.
Fetching in \"good\" succeeds, in \"bad\" it fails, in \"prompt\" ssh asks
for a passphrase in two pieces and then hangs, and in \"slow\" it
only hangs."
  (declare (indent 0) (debug t))
  `(magit-with-test-directory
     (magit-test-init-repo "origin")
     (dolist (name '("good" "bad" "prompt" "slow"))
       (magit-test-init-repo name))
     (let ((origin (expand-file-name "origin")))
       (magit-git "-C" "good" "remote" "add" "origin" origin)
       (magit-git "-C" "bad" "remote" "add" "origin" (concat origin "-missing"))
       (dolist (name '("prompt" "slow"))
         (magit-git "-C" name "remote" "add" "origin" "ssh://example.invalid/x")
         ;; Otherwise Git first runs the command to detect its variant.
         (magit-git "-C" name "config" "ssh.variant" "ssh")))
     ;; Emacs receives the prompt in two pieces of output.
     (magit-git "-C" "prompt" "config" "core.sshCommand"
                (concat "printf 'Enter passphrase' >&2; sleep 1;"
                        " printf ' for key x: ' >&2; sleep 30 #"))
     (magit-git "-C" "slow" "config" "core.sshCommand" "sleep 30 #")
     (let ((magit-repository-directories (list (cons default-directory 1))))
       (with-temp-buffer
         (magit-repolist-mode)
         (magit-repolist-setup-1)
         (magit-repolist-refresh)
         ,@body))))

(defun magit-test-repolist-fetch-wait ()
  "Wait for the fetch in the current buffer, failing after 10 seconds."
  (let ((deadline (+ (float-time) 10)))
    (while (and (magit-repolist--fetch-running-p)
                (< (float-time) deadline))
      (accept-process-output nil 0.1)))
  (should-not (magit-repolist--fetch-running-p)))

(defun magit-test-repolist-fetch-marked ()
  "Return the sorted names of the repositories marked with \"*\"."
  (sort (mapcar (lambda (id) (file-name-nondirectory (directory-file-name id)))
                (magit-repolist--marked-repos ?*))
        #'string<))

(ert-deftest magit-repolist-fetch:async ()
  (magit-test-with-fetch-repolist
    (let ((start (float-time))
          (ids (seq-remove (##string-suffix-p "/slow/" %)
                           (mapcar #'car tabulated-list-entries))))
      (magit-repolist-fetch ids)
      ;; Fetching does not block.
      (should (magit-repolist--fetch-running-p))
      (magit-test-repolist-fetch-wait)
      ;; The prompt was answered by stopping that fetch, not by waiting.
      (should (< (- (float-time) start) 10))
      ;; Only failures remain marked, so fetching again retries them.
      (should (equal (magit-test-repolist-fetch-marked) '("bad" "prompt"))))))

(ert-deftest magit-repolist-fetch:quiet ()
  (magit-test-with-fetch-repolist
    (let ((magit-process-raise-error t)
          (ids (seq-filter (##string-match-p "/\\(bad\\|good\\)/\\'" %)
                           (mapcar #'car tabulated-list-entries))))
      (with-current-buffer (messages-buffer)
        (let ((inhibit-read-only t))
          (erase-buffer)))
      (magit-repolist-fetch ids)
      (magit-test-repolist-fetch-wait)
      ;; A failure neither stops the queue nor logs its own error.
      (should (equal (magit-test-repolist-fetch-marked) '("bad")))
      (should-not (with-current-buffer (messages-buffer)
                    (string-search "Git error" (buffer-string)))))))

(ert-deftest magit-repolist-fetch:cancel ()
  (magit-test-with-fetch-repolist
    (let ((ids (seq-filter (##string-match-p "/\\(good\\|slow\\)/\\'" %)
                           (mapcar #'car tabulated-list-entries))))
      (magit-repolist-fetch ids)
      (should (magit-repolist--fetch-running-p))
      ;; Calling the command again offers to cancel.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (magit-repolist-fetch nil))
      (magit-test-repolist-fetch-wait)
      ;; "good" may already be done; "slow" is not.
      (should (member "slow" (magit-test-repolist-fetch-marked))))))

(ert-deftest magit-repolist-refresh:no-commits ()
  (magit-with-test-repository
    (let ((magit-repository-directories (list (cons default-directory 0))))
      (with-temp-buffer
        (magit-repolist-mode)
        (magit-repolist-setup-1)
        (magit-repolist-refresh)
        (should (= (length tabulated-list-entries) 1))
        (should (equal (caar tabulated-list-entries) default-directory))
        (should (equal (aref (cadar tabulated-list-entries) 1) ""))))))

(defun magit-test-repolist-setup (&optional force-global)
  "Call `magit-repolist-setup' and return the buffer it displays."
  (let ((orig (window-buffer)))
    (magit-repolist-setup magit-repolist-columns force-global)
    (prog1 (window-buffer)
      (set-window-buffer nil orig))))

(ert-deftest magit-repolist-setup:global ()
  (magit-with-test-repository
    (let ((magit-repository-directories (list (cons default-directory 0))))
      (with-temp-buffer
        (should-not (local-variable-p 'magit-repository-directories))
        (let ((buffer (magit-test-repolist-setup)))
          (unwind-protect
              (should (equal (buffer-name buffer) "*Magit Repositories*"))
            (kill-buffer buffer)))))))

(ert-deftest magit-repolist-setup:dir-locals ()
  (magit-with-test-repository
    (let ((dir default-directory))
      (with-temp-file ".dir-locals.el"
        (prin1 `((nil . ((magit-repository-directories . ((,dir . 0))))))
               (current-buffer)))
      (with-temp-buffer
        (setq default-directory dir)
        (hack-dir-local-variables-non-file-buffer)
        (should (local-variable-p 'magit-repository-directories))
        (let ((buffer (magit-test-repolist-setup)))
          (unwind-protect
              (with-current-buffer buffer
                (should-not (equal (buffer-name) "*Magit Repositories*"))
                (should (equal default-directory dir))
                (should (equal (mapcar #'car tabulated-list-entries)
                               (list dir))))
            (kill-buffer buffer)))
        (let ((buffer (magit-test-repolist-setup t)))
          (unwind-protect
              (should (equal (buffer-name buffer) "*Magit Repositories*"))
            (kill-buffer buffer)))))))

(ert-deftest magit-repolist-setup:subdirectories ()
  (magit-with-test-repository
    (let ((dir default-directory))
      (with-temp-file ".dir-locals.el"
        (prin1 `((nil . ((magit-repository-directories . ((,dir . 0))))))
               (current-buffer)))
      (let ((buffers
             (mapcar (lambda (sub)
                       (make-directory sub)
                       (with-temp-buffer
                         (setq default-directory (expand-file-name sub dir))
                         (hack-dir-local-variables-non-file-buffer)
                         (magit-test-repolist-setup)))
                     '("a/" "b/"))))
        (unwind-protect
            ;; The buffer is named after the list's directory, so
            ;; invoking from either subdirectory shows the same buffer.
            (progn
              (should (eq (car buffers) (cadr buffers)))
              (should (string-search (abbreviate-file-name dir)
                                     (buffer-name (car buffers)))))
          (mapc #'kill-buffer (delete-dups buffers)))))))

(ert-deftest magit-repolist--get-repos:at-point ()
  (magit-with-test-repository
    (let ((magit-repository-directories (list (cons default-directory 0)))
          (asked nil)
          (answer nil))
      (cl-letf (((symbol-function 'magit-confirm)
                 (lambda (&rest _) (setq asked t) answer)))
        (with-temp-buffer
          (magit-repolist-mode)
          (magit-repolist-setup-1)
          (magit-repolist-refresh)
          (let ((id (caar tabulated-list-entries)))
            ;; Nothing marked: the repository at point, without asking.
            (goto-char (point-min))
            (should (equal (magit-repolist--get-repos ?*) (list id)))
            (should-not asked)
            ;; No repository at point: ask about all of them.
            (goto-char (point-max))
            (should-error (magit-repolist--get-repos ?*) :type 'user-error)
            (should asked)
            (setq asked nil answer t)
            (should (eq (magit-repolist--get-repos ?*) 'all))
            (should asked)
            ;; Marked repositories take precedence over point.
            (goto-char (point-min))
            (magit-repolist-mark)
            (setq asked nil)
            (goto-char (point-max))
            (should (equal (magit-repolist--get-repos ?*) (list id)))
            (should-not asked)))))))

;;; Utils

(ert-deftest magit-utils:add-face-text-property ()
  (let ((str (concat (propertize "ab" 'font-lock-face 'highlight) "cd")))
    (magit--add-face-text-property 0 (length str) 'bold nil str)
    (should (equal (get-text-property 0 'font-lock-face str) '(bold highlight)))
    (should (equal (get-text-property 2 'font-lock-face str) '(bold)))))

(ert-deftest magit-base:ellipsis-default-values ()
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
    (should (equal "…" (magit--ellipsis 'margin)))
    (should (equal "…" (magit--ellipsis))))
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) nil)))
    (should (equal ">" (magit--ellipsis 'margin)))
    (should (equal "..." (magit--ellipsis)))))

(ert-deftest magit-base:ellipsis-customisations-are-respected ()
  (let ((magit-ellipsis '((margin (?· . "!")) (t (?. . ">")))))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
      (should (equal "·" (magit--ellipsis 'margin)))
      (should (equal "." (magit--ellipsis))))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) nil)))
      (should (equal "!" (magit--ellipsis 'margin)))
      (should (equal ">" (magit--ellipsis))))))

(ert-deftest magit-base:ellipsis-fancy-nil-defaults-to-universal ()
  (let ((magit-ellipsis '((margin (nil . "...")) (t (nil . "^^^")))))
    (should (equal "..." (magit--ellipsis 'margin)))
    (should (equal "^^^" (magit--ellipsis)))))

(ert-deftest magit-base:ellipsis-legacy-type-allowed ()
  (let ((magit-ellipsis "⋮"))
    (should (equal "⋮" (magit--ellipsis 'margin)))
    (should (equal "⋮" (magit--ellipsis)))))

(ert-deftest magit-base:ellipsis-malformed-customisation-no-default ()
  (let ((magit-ellipsis '((margin (?· . "!")))))
    (should-error (magit--ellipsis)
                  :type 'user-error)))

(ert-deftest magit-base:ellipsis-unknown-use-case-defaults-to-default ()
  (let ((magit-ellipsis '((margin (?· . "!")) (t (?. . ">")))))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
      (should (equal (magit--ellipsis 'foo) (magit--ellipsis))))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) nil)))
      (should (equal (magit--ellipsis 'foo) (magit--ellipsis))))))

;;; Tramp

(defun magit--filter-envvars-like-tramp ()
  ;; Like in tramp-handle-make-process:
  (seq-filter (lambda (arg)
                (and (string-search "=" arg)
                     (not
                      ;; Inline tramp-local-environment-variable-p:
                      (or (ignore-error (void-variable void-function)
                            (member arg (tramp-compat-funcall
                                            'buffer-local-toplevel-value
		                          'process-environment)))
                          (member arg (default-toplevel-value
                                       'process-environment))))))
              process-environment))

(ert-deftest magit--with-temp-process-buffer:already-buffer-local ()
  :expected-result (if (>= emacs-major-version 31) :passed :failed)
  (should (equal (with-temp-buffer
                   ;; Emulate another package doing that:
                   (make-local-variable 'process-environment)
                   (setenv "SECRET" "12345")
                   (with-environment-variables (("EXPORT" "value"))
                     (magit--with-temp-process-buffer
                       (magit--filter-envvars-like-tramp))))
                 '("EXPORT=value"))))

(ert-deftest magit--with-temp-process-buffer:not-buffer-local ()
  (should (equal (with-temp-buffer
                   (setenv "SECRET" "12345")
                   (with-environment-variables (("EXPORT" "value"))
                     (magit--with-temp-process-buffer
                       (magit--filter-envvars-like-tramp))))
                 '("EXPORT=value"))))

(defun magit-test-add-mock-tramp-method ()
  "Add the \"mock\" Tramp method, which runs a local shell as a remote one."
  (unless (assoc "mock" tramp-methods)
    (add-to-list 'tramp-methods
                 '("mock"
                   (tramp-login-program "sh")
                   (tramp-login-args (("-i")))
                   (tramp-remote-shell "/bin/sh")
                   (tramp-remote-shell-args ("-c"))
                   (tramp-connection-timeout 10)))))

(ert-deftest magit-toplevel:remote-linked-worktree-gitdir ()
  ;; While committing, `default-directory' is the gitdir of the linked
  ;; worktree, whose "gitdir" file names the worktree with a local path.
  (skip-unless (executable-find "sh"))
  (magit-test-add-mock-tramp-method)
  (magit-with-test-repository
    (magit-git "commit" "--allow-empty" "-m" "dummy")
    (magit-git "worktree" "add" "wt")
    (let ((worktree (file-name-as-directory (expand-file-name "wt")))
          (default-directory (concat "/mock::" (expand-file-name
                                                ".git/worktrees/wt/"))))
      (unwind-protect
          (let ((toplevel (magit-toplevel)))
            (should (file-name-absolute-p (magit-file-line "gitdir")))
            (should (file-remote-p toplevel))
            (should (equal (file-local-name toplevel) worktree)))
        (tramp-cleanup-all-connections)))))

;;; _
(provide 'magit-tests)
;; Local Variables:
;; read-symbol-shorthands: (
;;   ("and$"         . "cond-let--and$")
;;   ("thread$"      . "cond-let--thread$")
;;   ("when$"        . "cond-let--when$")
;;   ("and-let*"     . "cond-let--and-let*")
;;   ("and-let"      . "cond-let--and-let")
;;   ("if-let*"      . "cond-let--if-let*")
;;   ("if-let"       . "cond-let--if-let")
;;   ("when-let*"    . "cond-let--when-let*")
;;   ("when-let"     . "cond-let--when-let")
;;   ("while-let*"   . "cond-let--while-let*")
;;   ("while-let"    . "cond-let--while-let")
;;   ("match-string" . "match-string")
;;   ("match-str"    . "match-string-no-properties"))
;; End:
;;; magit-tests.el ends here
