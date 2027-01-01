;;; sisyphus.el --- Create releases of Emacs packages  -*- lexical-binding:t -*-

;; Copyright (C) 2022-2026 Jonas Bernoulli

;; Author: Jonas Bernoulli <emacs.sisyphus@jonas.bernoulli.dev>
;; Homepage: https://github.com/magit/sisyphus
;; Keywords: git tools vc

;; Package-Version: 1.0.0
;; Package-Requires: (
;;     (emacs   "31.1")
;;     (compat  "31.1")
;;     (cond-let "1.1")
;;     (llama    "1.0")
;;     (magit    "4.7"))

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

;; Create releases of Emacs packages and watch them roll down the hill
;; again.

;; This package defines the following three commands.  The latter two
;; are also added to the `magit-tag' menu.

;; `sisyphus-bump-package-requires' bumps the versions of dependencies
;; in the "Package-Requires" header of the visited library.

;; `sisyphus-bump-copyright' bumps the copyright years in libraries,
;; test files and manuals, and commits the result.

;; `sisyphus-create-release' reads the new version from the user and
;; bumps version strings in libraries, test files and manuals.  It
;; also performs the same tasks as the previous two commands.

;; This package is opinionated, but it does provide several options, so
;; it can be tuned to work for people other than me.  However, the focus
;; was, and continues to be, to make my life easier, so it caters to my
;; own packaging idiosyncrasies, and I do not intend to invest a lot of
;; time, making it the right tool for everyone.

;;; Code:

(require 'compat)
(require 'cond-let)
(require 'llama)

(require 'copyright)
(require 'lisp-mnt)
(require 'magit-tag)
(require 'package)

(declare-function borg-worktree "ext:borg" (clone))

;;; Options

(defgroup sisyphus nil
  "Create releases of Emacs packages."
  :group 'maint)

(defcustom sisyphus-add-default-bindings t
  "Whether to add Sisyphus commands to the `magit-tag' menu."
  :type 'boolean
  :set (lambda (symbol value)
         (cond (value
                (transient-append-suffix 'magit-tag "r"
                  '("e" "elisp release" sisyphus-create-release))
                (transient-append-suffix 'magit-tag "p"
                  '("c" "bump copyright" sisyphus-bump-copyright)))
               (t
                (transient-remove-suffix 'magit-tag 'sisyphus-create-release)
                (transient-remove-suffix 'magit-tag 'sisyphus-bump-copyright)))
         (set-default-toplevel-value symbol value)))

(defcustom sisyphus-changelog-file "CHANGELOG"
  "The file that contains the changelog."
  :safe 'stringp
  :type 'file)

(defcustom sisyphus-changelog-heading-regexp "^\\* v\\([^ ]+\\) +\\(.+\\)$"
  "Regexp used to match a changelog heading.

The file is searched from the beginning.  I.e., it is assumed
that the first entry concerns either the unreleased development
version or the latest release.

The first match group must match the version string, without any
prefix such as \"v\".  The second match group must match a date
string.

The default value matches Org mode headings like these:

* v2.0.0    UNRELEASED

Description of upcoming changes.

* v1.0.0    2024/01/05

Description of changes in v1.0.0.

The regexp specified here, must match the format specified by
`sisyphus-changelog-heading-format'."
  :safe 'stringp
  :type 'regexp)

(defcustom sisyphus-changelog-heading-format "* v%-8v %d\n\n"
  "Format string used to insert changelog headings.
The format specified here, must match the regexp specified by
`sisyphus-changelog-heading-regexp'."
  :safe 'stringp
  :type 'string)

(defcustom sisyphus-bump-dependencies-function
  #'sisyphus-elpa-bump-dependencies
  "Function used to determine current versions of dependencies.

This function is called with three arguments DEPS, VERSION and SIBLINGS.
DEPS is the list of dependencies extracted from the Package-Requires
header and has the form ((DEP VER ALIGNMENT)...).  This function must
update each VER if appropriate, and return the updated list.  SIBLINGS
is a list of packages maintained in the same repository.  VERSION is
the version to be used for this package and its siblings."
  :safe (##memq % '(sisyphus-self-bump-dependencies
                    sisyphus-elpa-bump-dependencies
                    sisyphus-borg-bump-dependencies))
  :type '(choice (function-item sisyphus-self-bump-dependencies)
                 (function-item sisyphus-elpa-bump-dependencies)
                 (function-item sisyphus-borg-bump-dependencies)
                 function))

(defcustom sisyphus-sort-dependencies-function
  #'sisyphus-default-sort-dependencies
  "Function used to sort dependencies.

This function is called with one argument ((NAME VERSION ALIGNMENT)...)
and must return a list of the same form.  The default function sorts
the dependencies alphabetically, except that \"emacs\" and \"compat\"
are placed before other dependencies."
  :safe (##memq % '(sisyphus-default-sort-dependencies))
  :type '(choice (function-item sisyphus-default-sort-dependencies)
                 function))

;;;###autoload(put 'sisyphus-libraries 'safe-local-variable #'listp)
(defvar-local sisyphus-libraries nil
  "List of libraries to be modified by Sisyphus commands.

If nil, use the default set.  If t is a member of the list, also use
the default set.")

;;;###autoload(put 'sisyphus-tests 'safe-local-variable #'listp)
(defvar-local sisyphus-tests nil
  "List of test files to be modified by Sisyphus commands.

If nil, use the default set.  If t is a member of the list, also use
the default set.")

;;;###autoload(put 'sisyphus-manuals 'safe-local-variable #'listp)
(defvar-local sisyphus-manuals nil
  "List of manuals in Org format to be modified by Sisyphus commands.

If nil, use the default set.  If t is a member of the list, also use
the default set.

The default set consists of all files with suffix \".org\" from the
\"docs/\" directory, if that directory exists, else all such files
from the top directory, except \"README.org\".")

;;; Commands

;;;###autoload
(defun sisyphus-create-release (version &optional nocommit)
  "Create a release (commit and tag), bumping version strings.

With a prefix argument NOCOMMIT, do not create a commit and a tag.

Read the new version string from the user, showing the previous version
for convenience.  If a changelog file is used and it contains an entry
for an unreleased version, default to that.  If a changelog file exists
but lacks the expected entry, add a stub and abort.

Update the version string in libraries, test files, manuals authored in
Org mode files, and the constant `PACKAGE-version'.

Also bump dependencies as for `sisyphus-bump-package-requires' and
copyright years as for `sisyphus-bump-copyright'.

Initiate a commit, allowing the user to confirm the changes and to
change the commit message.  Once they confirm create the commit and an
annotated tag.

The variables `sisyphus-changelog-file', `sisyphus-libraries' and
`sisyphus-manuals' give some control over which files are modified.
If this is not enough, consider advising `sisyphus-list-libraries',
`sisyphus-list-tests' and/or `sisyphus-list-manuals'."
  (interactive (list (sisyphus--read-version)))
  (magit-with-toplevel
    (let ((magit-inhibit-refresh t))
      (sisyphus--bump-copyright)
      (sisyphus--bump-changelog version)
      (sisyphus--bump-version version))
    (if nocommit
        (magit-refresh)
      (let ((date (format-time-string "%F %T %z")))
        (sisyphus--commit (format "Release version %s" version) date)
        (sisyphus--tag (concat "v" version)
                       (concat (capitalize (sisyphus-package-name)) " " version)
                       date)))))

;;;###autoload
(defun sisyphus-bump-package-requires ()
  "Bump versions in the visited library's Package-Requires header.

Option `sisyphus-bump-dependencies-function' controls how these versions
are determined, and option `sisyphus-sort-dependencies-function' controls
ordering.

Preserve the format of the header, including whether it is split across
multiple lines and the alignment of the version strings, if any."
  (interactive)
  (magit-with-toplevel
    (let ((libs (sisyphus-list-libraries)))
      (unless (and buffer-file-name
                   (member (expand-file-name buffer-file-name) libs))
        (user-error "Not visiting a library"))
      (sisyphus--bump-package-requires
       (sisyphus--previous-version)
       (mapcar (##intern (file-name-base %)) libs)))))

;;;###autoload
(defun sisyphus-bump-copyright (&optional nocommit)
  "Bump copyright years and commit the result.
With prefix argument NOCOMMIT, do not create a commit."
  (interactive "P")
  (magit-with-toplevel
    (let ((magit-inhibit-refresh t))
      (sisyphus--bump-copyright))
    (if nocommit
        (magit-refresh)
      (sisyphus--commit "Bump copyright years"))))

;;; Functions

(defmacro sisyphus--with-file (file &rest body)
  "Visit FILE in a buffer, evaluate BODY, and save and kill the buffer.
If FILE was already being visited in an existing buffer, do not kill it."
  (declare (indent 1))
  (let ((file* (gensym "file"))
        (open* (gensym "open")))
    `(let* ((,file* ,file)
            (,open* (find-buffer-visiting ,file*)))
       (with-current-buffer (find-file-noselect ,file*)
         (save-excursion
           (goto-char (point-min))
           (prog1 (progn ,@body)
             (save-buffer)
             (unless ,open*
               (kill-buffer))))))))

(defun sisyphus-list-libraries ()
  "Return a list of libraries.

If the directory \"lisp/\" exists, return Elisp files found in it.
Otherwise return libraries found in the top directory.  Exclude files
whose names end in \"-pkg.el\", \"tests.el\" or \"-autoloads.el\".

If `sisyphus-libraries' is non-nil, return that instead.  If the
value contains t, expand that to the default set described above."
  (let ((files (seq-remove
                (##or (string-suffix-p "-pkg.el" %)
                      (string-suffix-p "-tests.el" %)
                      (string-suffix-p "-autoloads.el" %))
                (directory-files
                 (if (file-directory-p "lisp") "lisp" ".") t "\\.el\\'"))))
    (cond ((not sisyphus-libraries) files)
          ((memq t sisyphus-libraries)
           (delq t (nconc files sisyphus-libraries)))
          (sisyphus-libraries))))

(defun sisyphus-list-tests ()
  "Return a list of test files.

If the directory \"test/\" exists, return Elisp files found in it.
Otherwise if the file \"NAME-tests.el\" exists in the top directory,
return a list consisting of just that file.  Otherwise return nil.

If `sisyphus-tests' is non-nil, return that instead.  If the
value contains t, expand that to the default set described above."
  (let ((files (cond-let
                 ((file-directory-p "test")
                  (directory-files "test" t "\\.el\\'"))
                 [[file (concat (sisyphus-package-name) "-tests.el")]]
                 ((file-exists-p file)
                  (list file)))))
    (cond ((not sisyphus-tests) files)
          ((memq t sisyphus-tests)
           (delq t (nconc files sisyphus-tests)))
          (sisyphus-tests))))

(defun sisyphus-list-manuals ()
  "Return a list of manuals.

If the directory \"docs/\" exists, return Org mode files found in it.
Otherwise return Org mode files found in the top directory, excluding
\"README.org\".

If `sisyphus-manuals' is non-nil, return that instead.  If the
value contains t, expand that to the default set described above."
  (let ((files (if (file-directory-p "docs")
                   (directory-files "docs" t "\\.org\\'")
                 (seq-remove (##equal (file-name-nondirectory %) "README.org")
                             (directory-files "." t "\\.org\\'")))))
    (cond ((not sisyphus-manuals) files)
          ((memq t sisyphus-manuals)
           (delq t (nconc files sisyphus-manuals)))
          (sisyphus-manuals))))

(defun sisyphus-package-name ()
  "Return the name of the current package.
This assumes that the name of the repository matches that of the
package.  If that isn't the case, then add an override advise for
this function."
  (file-name-nondirectory (directory-file-name (magit-toplevel))))

(defun sisyphus--package-requires ()
  (save-excursion
    (let (deps beg end indent)
      (pcase (prog1 (lm-header "Package-Requires")
               (setq beg (point)))
        ('nil)
        ("("
         (forward-line 1)
         (while (looking-at "\
^;;\\(\s\\{3,\\}\\)(\\([^\s]+\\)\\([\s]+\\)\"\\([^\"]+\\)\")")
	   (push (list (intern (match-str 2)) (match-str 4) (match-str 3)) deps)
           (setq indent (match-str 1))
	   (forward-line 1))
         (setq deps (nreverse deps))
         (setq end (line-end-position 0)))
        (_
         (setq deps (read (current-buffer)))
         (setq end (point))))
      (and deps
           (list (lm--prepare-package-dependencies deps)
                 (1+ beg) (1- end) indent)))))

(defun sisyphus--previous-version ()
  (caar (magit--list-releases)))

(defun sisyphus--changelog-version ()
  (let ((file (expand-file-name sisyphus-changelog-file)))
    (and (file-exists-p file)
         (sisyphus--with-file file
           (and (re-search-forward sisyphus-changelog-heading-regexp nil t)
                (match-str 1))))))

(defun sisyphus--read-version (&optional prompt)
  (let* ((prev (sisyphus--previous-version))
         (next (sisyphus--changelog-version))
         (version (read-string
                   (if prev
                       (format "%s (previous was %s): "
                               (or prompt "Create release")
                               prev)
                     "Create first release: ")
                   (cond ((and next
                               (or (not prev)
                                   (magit--version> next prev)))
                          next)
                         (prev
                          (let ((v (version-to-list prev)))
                            (mapconcat #'number-to-string
                                       (nconc (butlast v)
                                              (list (1+ (car (last v)))))
                                       ".")))))))
    (when (and prev (not (magit--version> version prev)))
      (user-error "Version must increase, but %s is not greater than %s"
                  version prev))
    version))

(defun sisyphus--bump-changelog (version &optional stub)
  (let ((file (expand-file-name sisyphus-changelog-file))
        (err nil))
    (when (file-exists-p file)
      (sisyphus--with-file file
        (if (re-search-forward sisyphus-changelog-heading-regexp nil t)
            (let ((vers (match-str 1))
                  (date (match-str 2))
                  (prev (sisyphus--previous-version))
                  (today (format-time-string "%F")))
              (goto-char (line-beginning-position))
              (cond
                (stub
                 (sisyphus--bump-changelog-insert-heading version "UNRELEASED"))
                ((equal vers prev)
                 (sisyphus--bump-changelog-insert-heading version today)
                 (setq err "CHANGELOG entry missing; inserting stub"))
                ((equal vers version)
                 (when (and (not (equal date today))
                            (match-beginning 2))
                   (replace-match today nil t nil 2)))
                ((y-or-n-p
                  (format "%sCHANGELOG version is %s, change%s to %s?"
                          (if prev (format "Previous version is %s, " prev) "")
                          vers
                          (if prev " latter" "")
                          version))
                 (delete-region (point) (line-end-position))
                 (when (re-search-forward "\\=\n+" nil t)
                   (delete-region (match-beginning 0) (match-end 0)))
                 (sisyphus--bump-changelog-insert-heading version today))
                ((user-error "Abort"))))
          (user-error "Unsupported CHANGELOG format")))
      (when err
        (magit-refresh)
        (user-error err)))))

(defun sisyphus--bump-changelog-insert-heading (version date)
  (insert (format-spec sisyphus-changelog-heading-format
                       `((?v . ,version)
                         (?d . ,date)))))

(defun sisyphus--bump-version (version)
  (let* ((libs (sisyphus-list-libraries))
         (siblings (mapcar (##intern (file-name-base %)) libs)))
    (dolist (lib libs)
      (sisyphus--bump-version-lib lib version siblings))
    (dolist (org (sisyphus-list-manuals))
      (sisyphus--bump-version-org org version))))

(defun sisyphus--bump-version-lib (file version siblings)
  (sisyphus--with-file file
    (when (lm-header "\\(Package-\\)?Version")
      (delete-region (point) (line-end-position))
      (insert version)
      (goto-char (point-min)))
    (when (re-search-forward
           (format "(defconst %s-version \"\\([^\"]+\\)\""
                   (file-name-base file))
           nil t)
      (replace-match version nil t nil 1)
      (goto-char (point-min)))
    (sisyphus--bump-package-requires version siblings)
    (let ((prev (sisyphus--previous-version)))
      (while (re-search-forward
              ":package-version '([^ ]+ +\\. +\"\\([^\"]+\\)\")" nil t)
        (let ((found (match-str 1)))
          (when (and (magit--version> found prev)
                     (version< found version))
            (replace-match version nil t nil 1)))))))

(defun sisyphus--bump-version-org (file version)
  (let ((modified nil))
    (sisyphus--with-file file
      (while (re-search-forward "{{{version(\\([^)]+\\))}}}" nil t)
        (replace-match version t t nil 1)
        (setq modified t))
      (unless modified
        (save-excursion
          (when (re-search-forward
                 "^#\\+subtitle: for version \\(.+\\)$" nil t)
            (replace-match version t t nil 1)
            (setq modified t))
          (when (re-search-forward
                 "^This manual is for [^ ]+ version \\(.+\\)\\.$" nil t)
            (replace-match version t t nil 1)
            (setq modified t)))))
    (when modified
      (magit-call-process "make" "texi"))))

(defun sisyphus--bump-package-requires (version siblings)
  (when-let ((deps (sisyphus--package-requires)))
    (pcase-let*
        ((`(,deps ,beg ,end ,indent) deps)
         (deps (funcall sisyphus-bump-dependencies-function
                        (funcall sisyphus-sort-dependencies-function deps)
                        version siblings)))
      (save-excursion
        (goto-char beg)
        (delete-region beg end)
        (if indent
            (pcase-dolist (`(,pkg ,version ,align) deps)
              (insert (format "\n;;%s(%s%s\"%s\")" indent pkg align version)))
          (insert (mapconcat (pcase-lambda (`(,pkg ,version))
                               (format "(%s \"%s\")" pkg version))
                             deps " ")))))))

(defun sisyphus--bump-copyright ()
  (dolist (file (nconc (sisyphus-list-libraries)
                       (sisyphus-list-tests)))
    (sisyphus--bump-copyright-file file))
  (when (sisyphus-list-manuals)
    (let ((file (expand-file-name "docs/.orgconfig")))
      (when (file-exists-p file)
        (sisyphus--bump-copyright-file file)))
    (magit-call-process "make" "texi")))

(defun sisyphus--bump-copyright-file (file)
  (sisyphus--with-file file
    (make-local-variable 'copyright-update)
    (make-local-variable 'copyright-query)
    (let ((copyright-update t)
          (copyright-query nil))
      (copyright-update))))

(defun sisyphus--commit (msg &optional date)
  "Create a commit with MSG on DATE or now."
  (setq magit--disable-save-buffers t)
  (let ((magit-inhibit-refresh t))
    (magit-stage-1 "--all"))
  (let ((git (magit-git-executable))
        (args (magit-process-git-arguments
               (list "commit" "--edit" "-m" msg (sisyphus--sign-argument))
               t))
        (date (or date (format-time-string "%F %T %z"))))
    (with-editor* "MAGIT_HOOK_EDITOR"
      (with-environment-variables
          ((magit-with-editor-envvar (getenv "MAGIT_HOOK_EDITOR")))
        (let ((magit-process-popup-time -1)
              (magit-inhibit-refresh t))
          (if (executable-find "datefudge")
              (apply #'magit-start-process "datefudge" nil
                     (nconc (list "--static" date git) args))
            (apply #'magit-start-process git nil args)))))))

(defun sisyphus--tag (tag msg date)
  "Create an annotated tag named TAG with MSG on DATE."
  (set-process-sentinel
   magit-this-process
   (lambda (process event)
     (when (memq (process-status process) '(exit signal))
       (magit-process-sentinel process event))
     (when (and (eq (process-status process) 'exit)
                (eq (process-exit-status process) 0))
       (let ((git (magit-git-executable))
             (args (magit-process-git-arguments
                    (list "tag" "-s" (sisyphus--sign-argument t) "-m" msg tag)
                    t)))
         (with-current-buffer (process-buffer process)
           (if (executable-find "datefudge")
               (apply #'magit-start-process "datefudge" nil
                      (nconc (list "--static" date git) args))
             (apply #'magit-start-process git nil args))))))))

(defun sisyphus--sign-argument (&optional tagging)
  "Return the argument necessary for signing, or nil.
IF TAGGING is non-nil, return the argument necessary when tagging,
else when committing.  Determine whether to return that argument
or nil, depending on whether it is enabled in the respective Magit
menu, `magit-tag' or `magit-commit'."
  (and-let* ((args (transient-args
                    (cond ((eq transient-current-command 'magit-commit)
                           '(magit-commit magit-tag))
                          ('(magit-tag magit-commit)))))
             (value (or (transient-arg-value "--gpg-sign=" args)
                        (transient-arg-value "--local-user=" args))))
    (concat (if tagging "--local-user=" "--gpg-sign=") value)))

(defun sisyphus-default-sort-dependencies (deps)
  "Sort DEPS alphabetically, except place \"emacs\" and \"compat\" first."
  (sort deps
        :lessp (lambda (a b)
                 (pcase (list a b)
                   (`(emacs  ,_) t)
                   (`(,_  emacs) nil)
                   (`(compat ,_) t)
                   (`(,_ compat) nil)
                   (_ (string< a b))))
        :key #'car))

(defun sisyphus-self-bump-dependencies (deps version siblings)
  "Return DEPS mostly unchanged, except use VERSION for SIBLINGS."
  (mapcar (pcase-lambda (`(,pkg ,ver ,align))
            (list pkg (if (memq pkg siblings) version ver) align))
          deps))

(defun sisyphus-elpa-bump-dependencies (deps version siblings)
  "Return DEPS using the latest versions according to `package-get-descriptor'.

You must make sure the ELPA database is up-to-date, and should avoid
channels that distribute snapshots.  If you update a dependency and then
immediately the dependent, a third-party ELPA won't immediately become
aware, so you might want to (maybe just) temporarily use a local ELPA,
which you can update yourself right after creating a new release.  Use
the `package-build' package to do so.  This is easy to do as described
at https://codeberg.org/tarsius/myELPA.  Note that you do not have to
publish your ELPA and that you can point recipes at local repositories.

For each dependency use the same number of version string components,
as were previously specified."
  (mapcar (pcase-lambda (`(,pkg ,ver ,align))
            (let* ((ver (version-to-list ver))
                   (parts (length ver)))
              (cond-let*
                ((eq pkg 'emacs))
                ((memq pkg siblings)
                 (setq ver (version-to-list version)))
                ([desc (package-get-descriptor pkg t)]
                 (setq ver (package-desc-version desc)))
                ([builtin (alist-get pkg package--builtins)]
                 (setq ver (aref builtin 0))))
              (list pkg (package-version-join (seq-take ver parts)) align)))
          deps))

(defun sisyphus-borg-bump-dependencies (deps version siblings)
  "Return DEPS using the latest versions installed using Borg.

Learn about Borg at https://github.com/emacscollective/borg.

For each dependency use the same number of version string components,
as were previously specified."
  (mapcar (pcase-lambda (`(,pkg ,ver ,align))
            (let* ((ver (version-to-list ver))
                   (parts (length ver)))
              (cond-let*
                ((eq pkg 'emacs))
                ((memq pkg siblings)
                 (setq ver (version-to-list version)))
                ([default-directory (borg-worktree (symbol-name pkg))]
                 [_(file-directory-p default-directory)]
                 (setq ver (version-to-list (sisyphus--previous-version))))
                ([builtin (alist-get pkg package--builtins)]
                 (setq ver (aref builtin 0))))
              (list pkg (package-version-join (seq-take ver parts)) align)))
          deps))

;;; _
(provide 'sisyphus)
;; Local Variables:
;; indent-tabs-mode: nil
;; lisp-indent-local-overrides: (
;;   (cond . 0)
;;   (interactive . 0))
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
;;; sisyphus.el ends here
