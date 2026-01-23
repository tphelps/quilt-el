;;; quilt.el v0.45.4 - a minor mode for working with files in quilt -*- lexical-binding: t -*-
;;; http://stakeuchi.sakura.ne.jp/dev/quilt-el
;;;
;;; Copyright 2005  Matt Mackall <mpm@selenic.com>
;;;
;;; Satoru Takeuchi<nqm08501@nifty.com> took over this package
;;; from Matt Mackall.
;;;
;;; This software may be used and distributed according to the terms
;;; of the GNU General Public License, incorporated herein by reference.
;;;
;;; Usage: add (load "~/quilt.el") to your .emacs file

(defvar quilt-patches-directory (or (getenv "QUILT_PATCHES") "patches")
  "The name of the directory in which quilt patches live.")

(defconst quilt-patch-control-dir-name ".pc"
  "The name of the patch control directory.")

(defconst quilt-applied-patches-file-name "applied-patches"
  "The name of the applied-patches file.")

(defvar quilt-patch-name nil
  "The name of the quilt patch relevant to the current buffer.")
(make-variable-buffer-local 'quilt-patch-name)

(defvar quilt-header-mode-map (make-keymap))
(define-key quilt-header-mode-map "\C-c\C-c" #'quilt-header-commit)

(defvar quilt-mode-map
  (let ((keymap (make-sparse-keymap)))
    (define-key keymap "\C-c.+" #'quilt-next)
    (define-key keymap "\C-c.-" #'quilt-previous)
    (define-key keymap "\C-c./" #'quilt-root)
    (define-key keymap "\C-c.?" #'quilt-help)
    (define-key keymap "\C-c.A" #'quilt-applied)
    (define-key keymap "\C-c.a" #'quilt-add)
    (define-key keymap "\C-c.D" #'quilt-delete)
    (define-key keymap "\C-c.d" #'quilt-diff)
    (define-key keymap "\C-c.E" #'quilt-edit-patch)
    (define-key keymap "\C-c.e" #'quilt-ediff)
    (define-key keymap "\C-c.F" #'quilt-files)
    (define-key keymap "\C-c.f" #'quilt-find-file)
    (define-key keymap "\C-c.g" #'quilt-goto)
    (define-key keymap "\C-c.H" #'quilt-edit-header)
    (define-key keymap "\C-c.h" #'quilt-header)
    (define-key keymap "\C-c.i" #'quilt-import)
    (define-key keymap "\C-c.m" #'quilt-patches)
    (define-key keymap "\C-c.n" #'quilt-new)
    (define-key keymap "\C-c.O" #'quilt-pop-all)
    (define-key keymap "\C-c.\M-o" #'quilt-force-pop)
    (define-key keymap "\C-c.o" #'quilt-pop)
    (define-key keymap "\C-c.\M-p" #'quilt-force-push)
    (define-key keymap "\C-c.P" #'quilt-push-all)
    (define-key keymap "\C-c.p" #'quilt-push)
    (define-key keymap "\C-c.R" #'quilt-remove)
    (define-key keymap "\C-c.r" #'quilt-refresh)
    (define-key keymap "\C-c.S" #'quilt-edit-series)
    (define-key keymap "\C-c.s" #'quilt-series)
    (define-key keymap "\C-c.t" #'quilt-top)
    (define-key keymap "\C-c.u" #'quilt-unapplied)
    keymap)
  "Keymap used in `quilt-mode' minor mode.")

(defvar quilt-edit-top-only t
  "Make only files in the current patch editable.
If non-nil then `quilt-mode' will mark any buffer visiting a file under
quilt control as read-only unless the file is writable and associated
with the current quilt patch.")

(defvar quilt-dir-cache (make-hash-table :test 'equal)
  "A mapping from directory names to the corresponding quilt root.")

(defvar quilt-mode-hook nil
  "Hook run at the end of function `quilt-mode'.")
(defvar quilt-mode-on-hook nil
  "Hook run after `quilt-mode' is enabled.")
(defvar quilt-mode-off-hook nil
  "Hook run after `quilt-mode' is disabled.")

(defvar global-quilt-mode-hook nil
  "Hook run at the end of `global-quilt-mode'.")
(defvar global-quilt-mode-on-hook nil
  "Hook run after `global-quilt-mode' is enabled.")
(defvar global-quilt-mode-off-hook nil
  "Hook run after `global-quilt-mode' is disabled.")

(defvar global-quilt-mode-buffers nil
  "Buffers to process to enable `quilt-mode' in.
The set of buffers for which `quilt-mode' may need to be enabled in
response to a major mode change.  The list is processed in the
`post-command-hook'.  See `global-quilt-mode-check-later'.")

(defconst quilt-help-buffer "*Quilt Help*")
(defconst quilt-help-text "All quilt commands prefaced by C-c .

n  new patch,         r  refresh patch,     D  delete patch,
a  add file,          R  remove file,
f  find patch file,   F  list patch files,  m  patches to file,
t  show top patch,    A  list applied,      u  list unapplied,
p  push,              P  push all,          +  show next,
o  pop,               O  pop all,           -  show previous,
g  go to patch,       d  diff patch,        e  ediff file,
h  show header,       H  edit header,       E  edit patch,
s  show series,       S  edit series,       i  import patch,
?  help")


;;; Note: Users of tramp may visit files on systems that don't have
;;; quilt installed.  This minor mode may, however, be automatically
;;; enabled for buffers visiting such files, causing emacs to invoke
;;; try to enable quilt-mode in the post-command-hook.  If that
;;; function were to try to invoke the quilt executable then errors
;;; would occur each time the user attempted to do anything, making it
;;; very hard to recover from the error.  To avoid this situation, we
;;; define a set of functions with a prefix of "quiltless" rather than
;;; "quilt" that are guaranteed not to invoke quilt.  To ensure that
;;; this remains true, "quiltless" functions should never invoke
;;; "quilt" functions or invoke quilt directly.

(defun quiltless-pc-dir (quilt-root)
  "Return the path to the .pc directory associated with QUILT-ROOT."
  (file-name-as-directory
   (concat (file-name-as-directory quilt-root) quilt-patch-control-dir-name)))

(defun quiltless-pc-path (quilt-root patch-name relative-path)
  "Return the path to a file under the .pc directory.
Constructs the path to RELATIVE-PATH from the .pc directory of
QUILT-ROOT for PATCH-NAME."
  (concat (file-name-as-directory
           (concat (quiltless-pc-dir quilt-root) patch-name))
          relative-path))

(defun quiltless-applied-patches-path (quilt-root)
  "Return the path to the file listing the patches applied to QUILT-ROOT."
  (concat (quiltless-pc-dir quilt-root) quilt-applied-patches-file-name))

(defun quiltless-any-applied-p (quilt-root)
  "Check if a patch is applied.
Return non-nil if at least one patch in the patch series
associated with QUILT-ROOT is applied."
  (file-exists-p (quiltless-applied-patches-path quilt-root)))

(defun quiltless-relative-path (quilt-root file-name)
  "Return FILE-NAME relative to QUILT-ROOT."
  (let* ((true-path (file-truename file-name))
         (rlen (length quilt-root))
         (flen (length true-path)))
    ;; Sanity check.  This function should only be called with a
    ;; FILE-NAME that begins with QUILT-ROOT, but it's a good idea to
    ;; verify that assumption.
    (when (or (> rlen flen)
              (not (string-equal (substring true-path 0 rlen) quilt-root)))
      (error "file-name %s is not in quilt-root %s"
             true-path quilt-root))
    (substring true-path rlen)))

(defun quiltless-find-root (file-name)
  "Return the quilt root for FILE-NAME."
  (when file-name
    (let* ((dir (file-truename (file-name-directory file-name)))
           (cached-dir (gethash dir quilt-dir-cache t)))
      (if (not (eq cached-dir t)) cached-dir
        (let ((quilt-dir
               (if (file-accessible-directory-p
                    (concat dir quilt-patch-control-dir-name))
                   (file-truename dir)
                 (let ((new-file-name (directory-file-name dir)))
                   (when (not (string-equal file-name new-file-name))
                     (quiltless-find-root new-file-name))))))
          (puthash dir quilt-dir quilt-dir-cache)
          quilt-dir)))))

(defun quiltless-top-patch (&optional quilt-root)
  "Return the topmost applied patch.
Locates the topmost patch applied in QUILT-ROOT.  If QUILT-ROOT is
not supplied then the current buffer's default directory is used to
determine the quilt root.  Does not invoke quilt."
  (if (not quilt-root)
      (setq quilt-root (quiltless-find-root default-directory)))
  (when quilt-root
    (with-current-buffer (get-buffer-create " *quilt-output*")
      ;; Change directory to the quilt root to be confident that we have one.
      (cd quilt-root)
      (erase-buffer)
      ;; Use tail here instead of quilt so that quilt-mode can execute
      ;; without error even if quilt isn't installed.
      (if (= (process-file
              "tail" nil t nil "-n" "1"
              (concat (file-name-as-directory quilt-patch-control-dir-name)
                      quilt-applied-patches-file-name)) 0)
          (buffer-substring (point-min) (- (point-max) 1))
        (error "Failed to read applied patches file: %s"
               (buffer-substring (point-min) (point-max)))))))

(defun quiltless-applied-patches (quilt-root)
  "Return the list of applied patches under QUILT-ROOT."
  (when quilt-root
    (with-current-buffer (get-buffer-create " *quilt-output*")
      ;; Change directory to the quilt root to be confident we have one.
      (cd quilt-root)
      (erase-buffer)
      ;; Use cat here instead of quilt so that quilt-mode can execute
      ;; without error even if quilt isn't installed.
      (if (= (process-file
              "cat" nil t nil
              (concat (file-name-as-directory quilt-patch-control-dir-name)
                      quilt-applied-patches-file-name)) 0)
          (split-string (buffer-substring (point-min) (- (point-max) 1)))
        (error "Failed to read applied patches file: %s"
               (buffer-substring (point-min) (point-max)))))))

(defun quiltless-editable-p ()
  "Determine if the current buffer should be editable.
Return t if the current buffer is visiting a file that is a member of
an applied patch or, if `quilt-edit-top-only` is non-nil, the file is a
member of the topmost applied patch."
  (let ((quilt-root (quiltless-find-root buffer-file-name)))
    (and quilt-root
         (or (not (file-exists-p buffer-file-name))
             (file-writable-p buffer-file-name))
         (quiltless-any-applied-p quilt-root)
         (let ((quilt-path
                (quiltless-relative-path quilt-root buffer-file-name)))
           (catch 'search
             (dolist (dir
                      (if quilt-edit-top-only
                          (list (quiltless-top-patch quilt-root))
                        (quiltless-applied-patches quilt-root)))
               (when (file-exists-p (quiltless-pc-path quilt-root dir
                                                       quilt-path))
                 (throw 'search t)))
             nil)))))

(defun quiltless-update-read-only (&optional buffer)
  "Set the read-only status of a BUFFER.
If BUFFER is not supplied then the current buffer is used."
  (save-excursion
    (when buffer (set-buffer buffer))
    (when (quiltless-find-root buffer-file-name)
      (setq buffer-read-only
            (or (and buffer-file-name (file-exists-p buffer-file-name)
                     (not (file-writable-p buffer-file-name)))
                (and (not (quiltless-editable-p))))))))



(defun quilt-canonicalize-linefeeds ()
  "Ensure the current buffer ends with a single linefeed."
  (save-excursion
    (goto-char (point-max))
    (while (eq (char-before) ?\n)
      (delete-char -1))
    (insert ?\n)))

(defun quilt-save ()
  "Save all quilt buffers to disk."
  ;; XEmacs treats the second argument as a boolean indicating whether
  ;; or not to ask about "certain non-file buffers".
  (save-some-buffers nil (lambda () (quiltless-find-root buffer-file-name))))

(defun quilt-buffer-root ()
  "Return the quilt root of the current buffer."
  (save-excursion
    (when (null default-directory)
      (error "Buffer has no default directory: %s" (current-buffer)))
    (let ((root (quiltless-find-root (expand-file-name default-directory))))
      (when (null root)
        (error "Buffer has no quilt root: %s" (current-buffer)))
      root)))

(defun quilt-buffer-p ()
  "Return non-nil if the current buffer is managed by quilt.
A buffer is considered to be managed by quilt if it is visiting a
file which lives in or under a quilt directory but isn't within
the .pc or patches subdirectories.  Temporary files and reject
files are also considered not to be under quilt management."
  (save-excursion
    (let ((quilt-root (quiltless-find-root buffer-file-name)))
      (and quilt-root
           (not (string-match "\\(~$\\|\\.rej$\\)" buffer-file-name))
           (not (string-match (concat "^" quilt-root quilt-patches-directory)
                              buffer-file-name))
           (not (string-match (concat "^" (quiltless-pc-dir quilt-root))
                              buffer-file-name))))))

(defun quilt-cmd-ext (buffer-or-name dir &rest args)
  "Execute a quilt command using DIR as the current directory.
ARGS is the list of command-line arguments to pass to quilt.  The output
of the command is written to BUFFER-OR-NAME.  Returns the exist code of
the subprocess.  If BUFFER-OR-NAME is NIL then the default name
`*quilt*' is ued.  If DIR is NIL then `default-directory' is used.

If the output is a single line, then it is displayed in the minibuffer.
Otherwise BUFFER-OR-NAME is in a window."
  (unless buffer-or-name
    (setq buffer-or-name "*quilt*"))
  (unless dir
    (setq dir default-directory))
  (let (res pos)
    (with-current-buffer (get-buffer-create buffer-or-name)
      (when dir (cd dir))
      (erase-buffer)
      (setq res (apply 'process-file "quilt" nil t nil args))
      (quilt-canonicalize-linefeeds)
      (goto-char (point-min))
      (setq pos (search-forward "\n"))
      (if (= pos (point-max))
          (let ((window (get-buffer-window (current-buffer))))
            (when window (delete-window window))
            (if (= (point-min) (1- pos))
                (message "quilt: no output")
              (message "quilt %s: %s" (car args)
                       (buffer-substring (point-min) (1- pos)))))
        (goto-char (point-min))
        (display-buffer (current-buffer))
        res))))

(defun quilt-cmd (&rest args)
  "Execute a quilt command.
Invokes `quilt-cmd-ext' with default buffer and directory.
ARGS is a list of command-line arguments to pass quilt."
  (apply #'quilt-cmd-ext nil nil args))

(defun quilt-cmd-to-string (&rest args)
  "Execute a quilt command and return the output as a string.
Invokes quilt, passing ARGS as parameters, in the current buffer's quilt
root."
  (let ((dir default-directory))
    (with-current-buffer (get-buffer-create " *quilt-output*")
      (and dir (cd dir))
      (erase-buffer)
      (if (= (apply 'process-file "quilt" nil t nil args) 0)
          (buffer-substring (point-min) (point-max))
        (error "quilt %s failed: %s" (car args)
               (buffer-substring (point-min) (point-max)))))))

(defun quilt-cmd-to-list (&rest args)
  "Execute a quilt command and return the output as a list of strings.
ARGS is the list of command-line arguments to pass to quilt."
  (split-string (apply #'quilt-cmd-to-string args) "\n" t))

(defun quilt-applied-list ()
  "Enumerate the currently-applied quilt patches."
  (let ((quilt-root (quiltless-find-root buffer-file-name)))
    (and quilt-root
         (quiltless-any-applied-p quilt-root)
         (quilt-cmd-to-list "applied"))))

(defun quilt-file-list (&rest arg)
  "Return the list of files affected by the current patch.
If ARG is non-nil then returns the list of files affected by any
applied patch."
  (if arg
      (quilt-cmd-to-list "files" "-a")
    (quilt-cmd-to-list "files")))

(defun quilt-patch-list ()
  "Return the patch series of the quilt environment for the current buffer."
  (quilt-cmd-to-list "series"))

(defun quilt-complete-list (prompt completion-list &optional initial-contents)
  "Prompt for an item from a set of choices.
Prints PROMPT in the minibuffer and offers COMPLETION-LIST as options.
If INITIAL-CONTENTS is non-nil then it is suggested as the default
completion."
  (completing-read prompt
                   (mapcar (lambda (option)
                             (cons option nil)) completion-list)
                   nil t initial-contents))

(defun quilt-update-unmodified-files (qdir file-list)
  "Update a list of quilt files.
Traverses each file in FILE-LIST, each of which is assumed to have a
path relative to QDIR, and determines what its writable status and
mode line annotation should be."
  (dolist (name file-list)
    (let ((buffer (get-file-buffer (concat qdir name))))
      (when (buffer-live-p buffer)
        (message "Updating read-only status of buffer %s" buffer)
        (quiltless-update-read-only buffer)))))

(defun quilt-revert-buffer (buffer &optional root)
  "Maybe revert a quilt buffer.
Reverts BUFFER if it is visiting a file managed by quilt, is not locally
modified and its quilt root is ROOT, or ROOT is nil."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (or (not root)
                     (string-equal root
                                   (quiltless-find-root buffer-file-name)))
                 (quilt-buffer-p)
                 (not (buffer-modified-p))
                 (file-exists-p buffer-file-name))
        ;;(message "Reverting buffer %s" buffer)
        (revert-buffer t t))
      (quiltless-update-read-only buffer))))

(defun quilt-revert-files (root file-list)
  "Revert any buffer visiting a file in FILE-LIST.
Each file in FILE-LIST is should be a path relative to ROOT."
  (dolist (name file-list)
    (let ((buffer (get-file-buffer (concat root name))))
      (if buffer (quilt-revert-buffer buffer)))))

(defun quilt-revert-buffers-for-root (root)
  "Revert all buffers under ROOT."
  (dolist (buffer (buffer-list))
    (quilt-revert-buffer buffer root)))

(defun quilt-revert-all-buffers ()
  "Revert all unmodified buffers under quilt control.
As a side-effect, this will update the read-only flag for each of those
buffers."
  (mapc #'quilt-revert-buffer (buffer-list)))

(defun quilt-remove-sorted-dups (sorted-list sorted-list-to-remove)
  "Remove a sorted list of items from a sorted list.
Return a copy of SORTED-LIST, a sorted list of strings, less any items
that appear in SORTED-LIST-TO-REMOVE, also a sorted list of strings.
Both lists should be sorted using STRING-LESSP."
  (let ((reversed-result nil))
    (dolist (item sorted-list)
      ;; Strip off any items in the remove list which precede this.
      (while (and sorted-list-to-remove
                  (string-lessp (car sorted-list-to-remove) item))
        (setq sorted-list-to-remove (cdr sorted-list-to-remove)))
      ;; If the item in our list now precedes the head of list to
      ;; remove, or if that list is etmpy, then include the item in
      ;; the results set.
      (when (or (null sorted-list-to-remove)
                (string-lessp item (car sorted-list-to-remove)))
        (setq reversed-result (cons item reversed-result))))
    (reverse reversed-result)))

(defun quilt-remove-dups (list-a list-b)
  "Return a copy of LIST-A excluding any items in LIST-B."
  (quilt-remove-sorted-dups (sort list-a #'string-lessp)
                            (sort list-b #'string-lessp)))

(defun quilt-do-push (args check-all)
  "Invoke quilt push.
ARGS is a list of additional command-line parameters to pass to quilt.
If CHECK-ALL is non-nil then all files in all patches at the end of the
push operation are reverted.  Otherwise only files in the new topmost
patch are reverted."
  (let* ((root (quilt-buffer-root))
        (old-files (and (quiltless-any-applied-p root) (quilt-file-list))))
    (quilt-save)
    (apply #'quilt-cmd "push" args)
    (let ((new-files (and (quiltless-any-applied-p root)
                          (quilt-file-list check-all))))
    (quilt-revert-files root new-files)
    (quilt-update-unmodified-files
     root (quilt-remove-dups old-files new-files)))))

(defun quilt-push (&optional arg)
  "Push the next quilt patch.
Push the next patch or patches.  If ARG is non-nil then push that many
patches; otherwise push just one."
  (interactive "p")
  (let ((args (when (not (or (null arg) (= arg 1)))
                (list (number-to-string arg)))))
    (quilt-do-push args args)))

(defun quilt-force-push (&optional arg)
  "Force-push the next quilt patch.
Push the next patch in the series even if there are conflicts.  If ARG
is non-nil then force-push that many patches."
  (interactive "p")
  (let ((args (cons "-f" (when (not (or (null arg) (= arg 1)))
                           (list (number-to-string arg))))))
    (quilt-do-push args args)))


(defun quilt-push-all ()
  "Push all remaining patches."
  (interactive)
  (quilt-do-push '("-a") t))


(defun quilt-do-pop (args check-all)
  "Pop the current patch.
Removes the topmost patch or patches and update any affected buffers.
ARGS is a list of additional parameters to pass to `quilt pop'.  If
CHECK-ALL is non-nil then all files in all applied patches are reverted;
otherwise only files in the popped patch are reverted."
  (let ((root (quilt-buffer-root))
        (old-files (quilt-file-list check-all)))
    (quilt-save)
    (apply #'quilt-cmd "pop" args)
    (let ((new-files (and (quiltless-any-applied-p root) (quilt-file-list))))
      ;; Revert the files affected by the patch(es) we just popped.
      (quilt-revert-files root old-files)
      ;; Update the read-only status of those in the new current patch
      ;; that weren't reverted.
      (quilt-update-unmodified-files
       root
       (quilt-remove-dups new-files old-files)))))

(defun quilt-pop (&optional arg)
  "Pop the current quilt patch or patches.
If ARG is non-nil then pop that many patches; otherwise pop just one."
  (interactive "p")
  (let ((args (when (not (or (null arg) (= arg 1)))
                (list (number-to-string arg)))))
    (quilt-do-pop args args)))

(defun quilt-force-pop (&optional arg)
  "Force-pop the current patch.
If ARG is non-nil then force-pop that many patches; otherwise force-pop
just one."
  (interactive "p")
  (let ((args (cons "-f" (when (not (or (null arg) (= arg 1)))
                           (list (number-to-string arg))))))
    (quilt-do-pop args args)))

(defun quilt-pop-all ()
  "Pop all applied patches."
  (interactive)
  (quilt-do-pop '("-a") t))


(defun quilt-goto (patch-name)
  "Push or pop until PATCH-NAME is the current quilt patch."
  (interactive
   (list (quilt-complete-list "Go to patch: " (quilt-patch-list) "")))
  (when (not (string-equal patch-name ""))
    (let ((root (quilt-buffer-root)))
      (quilt-save)
      (quilt-cmd
       (if (member patch-name (quilt-applied-list)) "pop" "push")
       patch-name)
      ;; FIX ME: we should be able to determine precisely which
      ;; buffers need to be reverted.
      (quilt-revert-buffers-for-root root))))

(defun quilt-previous ()
  "Display the name of the previous patch in the series."
  (interactive)
  (quilt-cmd "previous"))

(defun quilt-top ()
  "Display the name of the current quilt patch."
  (interactive)
  (quilt-cmd "top"))

(defun quilt-next ()
  "Display the name of the next patch in the series."
  (interactive)
  (quilt-cmd "next"))

(defun quilt-find-file (file-name)
  "Open a file in the current quilt patch.
Prompts for FILE-NAME, offering the list of files in the current patch
as completions."
  (interactive
   (let ((file-list (quilt-file-list)))
     (list (quilt-complete-list "Find file: " file-list))))
  (when (not (string-equal file-name ""))
    (let ((root (quilt-buffer-root)))
      (find-file (concat root file-name)))))

(defun quilt-files ()
  "Enumerate the files of the topmost patch."
  (interactive)
  (quilt-cmd "files"))

(defun quilt-import (file-name patch-name)
  "Import an external patch.
Prompts the user for FILE-NAME, the patch file to imort, and PATCH-NAME,
the name to give it within quilt."
  (interactive "fPatch file to import: \nsImported patch name: ")
  (if (not patch-name)
      (error "No patch name supplied"))
  (quilt-cmd "import" "-p" patch-name
             (if file-name file-name patch-name)))

(defun quilt-diff (arg)
  "Display the current quilt patch in diff format.
If ARG is non-nil then print changes relative to the topmost patch --
those that will be merged into the current patch with quilt refresh.
Otherwise prints the changes in the topmost patch."
  (interactive "P")
  (quilt-save)
  (if arg
      (quilt-cmd-ext "*quilt-diff*" nil "diff" "-z")
    (quilt-cmd-ext "*quilt-diff*" nil "diff")))

(defvar quilt-ediff-tmp-buffer nil)

(defun quilt-ediff (&optional _arg)
  "Compare the current buffer with and without the current patch.
Invokes ediff to compare the current buffer's file before and after the
current patch."
  (interactive "P")
  (let ((quilt-root (quiltless-find-root buffer-file-name)))
    (cond ((null buffer-file-name)
           (error "Buffer not visiting a file: %s" (current-buffer)))
          ((null quilt-root)
           (error "File not under quilt control: %s" buffer-file-name))
          ((not (quiltless-any-applied-p quilt-root))
           (error "No patches in series."))
          (t
           (let ((quilt-path (quiltless-relative-path quilt-root
                                                      buffer-file-name)))
             (when (quiltless-any-applied-p quilt-root)
               (quilt-save)
               (let* ((patch-name (quiltless-top-patch))
                      (file-name
                       (quiltless-pc-path quilt-root patch-name quilt-path))
                      (quilt-ediff-tmp-buffer
                       (get-buffer-create (format " *Original %s*"
                                                  quilt-path))))
                 (if arg
                     (error "Not yet implemented.")
                   (save-excursion
                     (set-buffer-major-mode quilt-ediff-tmp-buffer)
                     (set-buffer quilt-ediff-tmp-buffer)
                     (setq buffer-read-only nil)
                     (erase-buffer)
                     (insert-file-contents file-name)
                     (setq buffer-file-name file-name)
                     (set-buffer-modified-p nil)
                     (hack-local-variables t)
                     (set-auto-mode)
                     (setq buffer-read-only t)
                     (run-hooks 'find-file-hooks)
                     (setq buffer-file-name nil))
                   (ediff-buffers quilt-ediff-tmp-buffer (current-buffer)
                                  '(quilt-ediff-startup-hook)
                                  'quilt-revisions)))))))))

(defun quilt-ediff-startup-hook ()
  "Hook to invoke when running ediff on a quilt buffer.
This registers `ediff-after-hook-internal to delete the temporary buffer
used to hold the original file once the ediff session has completed."
  (add-hook 'ediff-after-quit-hook-internal
            `(lambda ()
               (quilt-ediff-exit-hook ',quilt-ediff-tmp-buffer))
            nil 'local))

;; Kill the temporary buffer and its associated window.  This
;; technique was taken from pcl-cvs, though it doesn't appear to have
;; ediff's blessing.
(defun quilt-ediff-exit-hook (tmp-buffer)
  "Hook to invoke when stopping ediff on a quilt buffer.
This function is used to discard the temporary buffer used to hold the
original file and its window once the ediff session has completed.
TMP-BUFFER is buffer to delete."
  (when (and tmp-buffer (buffer-live-p tmp-buffer)
             (not (buffer-modified-p tmp-buffer)))
    (let ((window (get-buffer-window tmp-buffer t)))
      (when window (delete-window window))
      (kill-buffer tmp-buffer))))

(defun quilt-root ()
  "Report the root of the quilt tree for the current buffer.
The quilt root is cached in a hash table indexed by directory.  If qulit
is misbehaving, this function can be used to check if `quilt-mode' has
cached a stale value.  See also `quilt-clear-cache'."
  (interactive)
  (let ((root (quiltless-find-root default-directory)))
    (if root
        (message "Quilt root: %s" root)
      (message "No quilt root found"))))

(defun quilt-new (patch-name)
  "Create a new patch.
Prompts for PATCH-NAME: the name of the patch to create."
  (interactive "sNew patch name: ")
  (if (not (string-equal patch-name ""))
      (let ((root (quiltless-find-root default-directory)))
        (quilt-save)
        ;; Get the list of files which are part of the current patch.
        (let ((old-files
               (and root (quiltless-any-applied-p root) (quilt-file-list))))
          ;; Get quilt to make a new patch for us.
          (quilt-cmd "new" patch-name)
          ;; Update the read-only status of the old files.
          (quilt-update-unmodified-files root old-files))
        ;; If there was no quilt root before then we've probably
        ;; created a patches directory.  Clear the cache since we've
        ;; probably just invalidated it.
        (if (null root)
            (quilt-clear-cache)))))

(defun quilt-applied ()
  "Display the list of patches currently applied in the current quilt area."
  (interactive)
  (quilt-cmd "applied"))

(defun quilt-add (buffer)
  "Add the file visited by BUFFER to the current patch."
  (interactive "bBuffer to add: ")
  (with-current-buffer buffer
    (let ((quilt-root (quiltless-find-root buffer-file-name)))
      (cond ((null buffer-file-name)
             (error "Buffer not visiting a file: %s" (current-buffer)))
            ((null quilt-root)
             (error "File not under quilt control: %s" buffer-file-name))
            ((not (quiltless-any-applied-p quilt-root))
             (error "No patches applied."))
            (t
             (quilt-cmd "add" (file-name-nondirectory buffer-file-name))
             (quilt-revert-buffer (current-buffer)))))))

(defun quilt-edit-patch ()
  "Edit the current quilt patch."
  (interactive)
  (let* ((root (quilt-buffer-root))
         (patch-file-name
          (format "%s%s/%s" root quilt-patches-directory
                  (quiltless-top-patch))))
    (quilt-save)
    (if (not (file-exists-p patch-file-name))
        (error "Patch does not yet exist: %s" patch-file-name)
      (find-file patch-file-name)
      (message "Current buffer: %S" (current-buffer))
      (setq buffer-read-only nil))))

(defun quilt-patches ()
  "Report the patches affecting the current buffer's file."
  (interactive)
  (save-excursion
    (let ((quilt-root (quiltless-find-root buffer-file-name)))
      (cond ((null buffer-file-name)
             (error "Buffer not visiting a file: %s" (current-buffer)))
            ((null quilt-root)
             (error "File not under quilt control: %s" buffer-file-name))
            (t (quilt-cmd "patches"
                          (file-name-nondirectory buffer-file-name)))))))

(defun quilt-unapplied ()
  "Display the list of unapplied patches."
  (interactive)
  (quilt-cmd "unapplied"))

(defun quilt-refresh ()
  "Refreshes the current quilt patch."
  (interactive)
  (quilt-save)
  (quilt-cmd "refresh"))

(defun quilt-remove (buffer)
  "Remove the file visited by BUFFER from the current patch."
  (interactive "bBuffer to remove: ")
  (with-current-buffer buffer
    (let ((quilt-root (quiltless-find-root buffer-file-name)))
      (cond ((null buffer-file-name)
             (error "Buffer not visiting a file: %s" (current-buffer)))
            ((null quilt-root)
             (error "File not under quilt control: %s" buffer-file-name))
            ((not (quiltless-any-applied-p quilt-root))
             (error "No patches in series."))
            (t
             (let ((file-name (file-name-nondirectory buffer-file-name)))
               (when (y-or-n-p (format "Really remove %s? "
                                       (current-buffer)))
                 (quilt-cmd "remove" file-name)
                 (quilt-revert-buffer (current-buffer)))))))))

(defun quilt-edit-series ()
  "Edit the patch series file."
  (interactive)
  (let ((root (quilt-buffer-root)))
    (let ((series-path (format "%s%s/series" root quilt-patches-directory)))
      (if (not (file-exists-p series-path))
          (error "Patch series file not found: %s" series-path)
        (find-file series-path)))))

(defun quilt-rename (new-patch-name)
  "Rename the topmost quilt patch to NEW-PATCH-NAME."
  (interactive "sNew name for patch: ")
  (when (not (string-equal new-patch-name ""))
    (let ((quilt-root (quiltless-find-root default-directory)))
      (cond ((null quilt-root)
             (error "File not under quilt control: %s" buffer-file-name))
            ((not (quiltless-any-applied-p quilt-root))
             (error "No current patch."))
            (t (quilt-cmd "rename" new-patch-name))))))

(defun quilt-header (patch-name)
  "Display the header of PATCH-NAME."
  (interactive
   (list (quilt-complete-list "Header of patch: " (quilt-patch-list)
                              (quiltless-top-patch))))
  (when (not (string-equal patch-name ""))
    (quilt-cmd-ext (format "*show-quilt-header: %s*" patch-name) nil
                   "header" patch-name)))

(defun quilt-delete (patch-name)
  "Delete PATCH-NAME from the series file."
  (interactive
   (list (quilt-complete-list "Delete patch: " (quilt-patch-list)
                              (quiltless-top-patch))))
  (when (and (not (string-equal patch-name ""))
             (y-or-n-p (format "Really delete %s?" patch-name)))
    (let ((root (quilt-buffer-root)))
      (quilt-save)
      ;; Get the list of files which are part of the current patch.
      (let ((old-files (quilt-file-list))
            (new-files nil))
        ;; Delete the patch.
        (quilt-cmd-ext nil root "delete" patch-name)
        (setq new-files (and (quiltless-any-applied-p root)
                             (quilt-file-list)))
        ;; Revert the affected buffers.
        (quilt-revert-files root old-files)
        (quilt-update-unmodified-files
         root (quilt-remove-dups new-files old-files))))))

(defun quilt-header-commit ()
  "Commit a change to the patch header."
  (interactive)
  (when (not quilt-patch-name)
    (error "Buffer is not editing a quilt patch header."))
  (quilt-canonicalize-linefeeds)
  (shell-command-on-region
   (point-min) (point-max)
   (format "env EDITOR=cat quilt header -r %s" quilt-patch-name))
  (bury-buffer))

;; FIXME: merge this with quilt-header?
(defun quilt-edit-header (patch-name)
  "Edit the header of PATCH-NAME."
  (interactive
   (list (quilt-complete-list "Edit header: " (quilt-patch-list)
                              (quiltless-top-patch))))
  (when (not (string-equal patch-name ""))
    (let ((buffer (get-buffer-create
                   (format "*edit-quilt-header: %s*" patch-name))))
      (switch-to-buffer-other-window buffer)
      (erase-buffer)
      (kill-all-local-variables)
      (use-local-map quilt-header-mode-map)
      (setq major-mode 'quilt-header-mode)
      (setq quilt-patch-name patch-name)
      (process-file "quilt" nil buffer nil "header" patch-name)
      (goto-char (point-min)))))

(defun quilt-series (arg)
  "Display the quilt patch series.
If prefix ARG is provided then increase verbosity."
  (interactive "P")
  (let ((args (when arg '("-v"))))
    (apply 'quilt-cmd "series" args)))

(define-minor-mode quilt-mode
  "Minor mode for work with quilt from Emacs.
The mode provides a handful of keybindings to simplify working with
quilt patches.  In addition to pushing and popping patches, the mode
will automatically mark files in a quilt-controlled directory as read-
only unless they're in the current patch (or any applied patch) and
reverting them if they're updated after a push or pop operation.  It
also provides several mechanisms for displaying the contents of a patch,
including ediff."
  nil " Quilt" quilt-mode-map
  (quiltless-update-read-only))

(defun turn-on-quilt-mode ()
  "Unconditionally turn on quilt mode."
  (interactive)
  (quilt-mode 1))

(defun turn-off-quilt-mode ()
  "Unconditionally turn off quilt mode."
  (interactive)
  (quilt-mode -1))

(defvar quilt-mode-major-mode nil
  "The cached major mode of the current buffer.
This is used to ensure that `quilt-mode' is re-enabled after the major
mode changes.")
(make-variable-buffer-local 'quilt-mode-major-mode)

(defun quilt-clear-cache ()
  "Discard cached quilt root directory information.
For performance, `quilt-mode' caches the root of the quilt tree, or
absence thereof, at the directory level.  This cache will become stale
when .pc directories are created or destroyed.  The user may invoke this
function after creating or deleting with such directories to clear the
cache and reset the editable state of all buffers."
  (interactive)
  (clrhash quilt-dir-cache)
  (setq global-quilt-mode-buffers (buffer-list)))

(define-minor-mode global-quilt-mode
  "Enable or disable quilt mode in every buffer.
With prefix ARG, turn global quilt mode on if ARG is positive.  See
`quilt-mode' for more information on the quilt minor mode."
  :global t
  (if global-quilt-mode
      (progn
        (add-hook 'after-change-major-mode-hook
                  #'global-quilt-mode-enable-in-buffers)
        (add-hook 'find-file-hook
                  #'global-quilt-mode-check-buffers)
        (add-hook 'after-revert-hook
                  #'global-quilt-mode-check-buffers)
        (add-hook 'change-major-mode-hook
                  #'global-quilt-mode-check-later))
    (remove-hook 'after-change-major-mode-hook
                 #'global-quilt-mode-enable-in-buffers)
    (remove-hook 'find-file-hook
                 #'global-quilt-mode-check-buffers)
    (remove-hook 'after-revert-hook
                 #'global-quilt-mode-check-later)
    (remove-hook 'change-major-mode-hook
                 #'global-quilt-mode-enable-in-buffers))

  ;; Enable/disable quilt-mode in each buffer.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (if global-quilt-mode
          (turn-on-quilt-mode)
        (when quilt-mode (quilt-mode -1)))))

  ;; Clear the directory cache if quilt mode is being disabled.
  (when (not global-quilt-mode) (quilt-clear-cache)))

;; The function that calls turn-on-quilt-mode in each buffer.
(defun global-quilt-mode-enable-in-buffers ()
  "Enable `quilt-mode' in `global-quilt-mode-buffers'.
Check each buffer listed in `global-quilt-mode-buffers' to see if quilt
mode should be enabled or disabled."
  (dolist (buffer global-quilt-mode-buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if quilt-mode
            (unless (eq quilt-mode-major-mode major-mode)
              (quilt-mode -1)))
        (turn-on-quilt-mode)
        (setq quilt-mode-major-mode major-mode)))))

(defun global-quilt-mode-check-buffers ()
  "Enable `quilt-mode' in each buffer in `global-quilt-mode-buffers'.
This function is invoked by `post-command-hook' and `find-file-hook';
See also `global-quilt-mode-check-later'."
  (global-quilt-mode-enable-in-buffers)
  (setq global-quilt-mode-buffers nil)
  (remove-hook 'post-command-hook 'global-quilt-mode-check-buffers))

(defun global-quilt-mode-check-later ()
  "Add the current buffer to the list to check later.
Buffers in this list are processed by `global-quilt-mode-check-buffers'
once the current command ends.  This function is usually invoked by
`change-major-mode-hook' and `after-change-major-mode-hook'."
  (add-to-list 'global-quilt-mode-buffers (current-buffer))
  (add-hook 'post-command-hook 'global-quilt-mode-check-buffers))

(defun quilt-help ()
  "Display a cheat sheet for quilt minor mode commands."
  (interactive)
  (with-electric-help
   (function (lambda () (insert quilt-help-text) nil))
   quilt-help-buffer))

(provide 'quilt)
