;;; unify-archive-modes.el --- Dired-like extraction for archive-mode and tar-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: files, archives, convenience

;;; Commentary:

;; `archive-mode' and `tar-mode' both provide Dired-like archive listings,
;; but their selection and extraction commands differ.  This package adds a
;; common selection layer and a common extraction interface to both modes.
;; It deliberately leaves the native archive parsers and member readers in
;; charge: `archive-copy-file' extracts non-TAR archive members, while
;; `tar-copy' extracts regular TAR members.  Selection marks are overlays in
;; both modes; native `*' and `D' flags are left untouched.
;;
;; Commands (available in both modes):
;;
;;   m       Toggle the current member's extraction mark.
;;   A       Mark every extractable member.
;;   U       Clear extraction marks.
;;   X x     Extract marked members into `default-directory'.
;;   X t     Extract marked members into a chosen directory.
;;   X a     Extract the entire archive into `default-directory'.
;;   X A     Extract the entire archive into a chosen directory.
;;
;; Directory entries are created, including empty directories.  TAR
;; symbolic and hard links are recreated when safe.  Other special TAR
;; entries (devices, FIFOs, sparse/multivolume metadata, and extension
;; headers) are not extracted.  For non-TAR archive formats, extraction
;; semantics are those of Emacs' `archive-copy-file'.
;;
;; Member paths are treated as untrusted: absolute names, drive-qualified
;; names, and parent-directory traversal are rejected.  Existing symlink
;; components in the destination are rejected to avoid writing through
;; them.  Symlink targets stored in TAR files must resolve within the
;; extraction root.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'arc-mode)
(require 'tar-mode)

(defgroup unify-archive-modes nil
  "Dired-like extraction commands for `archive-mode' and `tar-mode'."
  :group 'files)

(defcustom unify-archive-modes-overwrite-policy 'ask
  "What to do when extraction would overwrite an existing regular file.

The value `ask' prompts for each file; `overwrite' replaces existing files;
`skip' leaves existing files untouched.  Existing symbolic links are always
rejected, regardless of this setting."
  :type '(choice (const :tag "Ask for each file" ask)
                 (const :tag "Overwrite existing files" overwrite)
                 (const :tag "Skip existing files" skip))
  :group 'unify-archive-modes)

(defface unify-archive-modes-mark-face
  '((t :inherit success :weight bold))
  "Face used for archive extraction marks."
  :group 'unify-archive-modes)

(cl-defstruct (unify-archive-modes--entry
               (:constructor unify-archive-modes--make-entry))
  descriptor name source-name kind link-name mode target created)

(defvar-local unify-archive-modes--marked-descriptors nil
  "Descriptors selected for extraction in the current archive buffer.")

(defvar-local unify-archive-modes--mark-overlays nil
  "Overlays displaying extraction marks in the current archive buffer.")

(defun unify-archive-modes--archive-buffer-p ()
  "Return non-nil when the current buffer is an `archive-mode' buffer."
  (eq major-mode 'archive-mode))

(defun unify-archive-modes--tar-buffer-p ()
  "Return non-nil when the current buffer is a `tar-mode' buffer."
  (derived-mode-p 'tar-mode))

(defun unify-archive-modes--check-buffer ()
  "Signal an error unless the current buffer displays a supported archive."
  (unless (or (unify-archive-modes--archive-buffer-p)
              (unify-archive-modes--tar-buffer-p))
    (user-error "Not in an archive-mode or tar-mode buffer")))

(defun unify-archive-modes--archive-descriptors ()
  "Return the descriptors in the current `archive-mode' buffer."
  (let ((files archive-files))
    (cond ((vectorp files) (append files nil))
          ((listp files) files)
          (t nil))))

(defun unify-archive-modes--archive-directory-p (descriptor)
  "Return non-nil if archive DESCRIPTOR describes a directory."
  (let ((name (archive--file-desc-ext-file-name descriptor))
        (mode (archive--file-desc-mode descriptor)))
    (or (and (integerp mode) (/= 0 (logand mode #o040000)))
        (and (stringp name) (string-suffix-p "/" name)))))

(defun unify-archive-modes--archive-entries ()
  "Return normalized extraction entries for the current `archive-mode' buffer."
  (let (entries)
    (dolist (descriptor (unify-archive-modes--archive-descriptors))
      (when (and descriptor (archive--file-desc-p descriptor))
        (let ((name (archive--file-desc-ext-file-name descriptor)))
          (when (and (stringp name) (not (string-empty-p name)))
            (push (unify-archive-modes--make-entry
                   :descriptor descriptor
                   :name name
                   :source-name name
                   :kind (if (unify-archive-modes--archive-directory-p descriptor)
                             'directory 'file)
                   :mode (archive--file-desc-mode descriptor))
                  entries)))))
    (nreverse entries)))

(defun unify-archive-modes--tar-descriptors ()
  "Return the parsed TAR descriptors in the current `tar-mode' buffer."
  (and (boundp 'tar-parse-info) tar-parse-info))

(defun unify-archive-modes--tar-entries ()
  "Return normalized extraction entries for the current `tar-mode' buffer.
Only ordinary files, directories, symbolic links, and hard links are
extractable.  Other TAR metadata and special-file entries are ignored."
  (let (entries)
    (dolist (descriptor (unify-archive-modes--tar-descriptors))
      (let* ((name (tar-header-name descriptor))
             (type (tar-header-link-type descriptor))
             (kind (cond ((eq type 5) 'directory)
                         ((eq type 1) 'hardlink)
                         ((eq type 2) 'symlink)
                         ((and (memq type '(nil 0)) (stringp name)
                               (string-suffix-p "/" name))
                          'directory)
                         ((memq type '(nil 0)) 'file)
                         (t nil))))
        (when (and kind (stringp name) (not (string-empty-p name)))
          (push (unify-archive-modes--make-entry
                 :descriptor descriptor
                 :name name
                 :source-name name
                 :kind kind
                 :link-name (and (memq kind '(hardlink symlink))
                                 (tar-header-link-name descriptor))
                 :mode (tar-header-mode descriptor))
                entries))))
    (nreverse entries)))

(defun unify-archive-modes--entries ()
  "Return normalized extraction entries for the current archive buffer."
  (unify-archive-modes--check-buffer)
  (if (unify-archive-modes--archive-buffer-p)
      (unify-archive-modes--archive-entries)
    (unify-archive-modes--tar-entries)))

(defun unify-archive-modes--entry-for-descriptor (descriptor)
  "Return the current normalized entry for DESCRIPTOR, or nil."
  (cl-find descriptor (unify-archive-modes--entries)
           :key #'unify-archive-modes--entry-descriptor :test #'eq))

(defun unify-archive-modes--current-descriptor ()
  "Return the descriptor on the current listing line."
  (unify-archive-modes--check-buffer)
  (cond
   ((unify-archive-modes--archive-buffer-p)
    (unless (>= (point) archive-file-list-start)
      (user-error "Point is not on an archive member"))
    (let* ((index (archive-get-lineno))
           (files (unify-archive-modes--archive-descriptors)))
      (or (and (>= index 0) (< index (length files)) (nth index files))
          (user-error "No archive member on this line"))))
   ((unify-archive-modes--tar-buffer-p)
    (let ((index (if (fboundp 'tar-current-position)
                     (tar-current-position)
                   (count-lines (point-min) (line-beginning-position)))))
      (or (nth index (unify-archive-modes--tar-descriptors))
          (user-error "No TAR member on this line"))))))

(defun unify-archive-modes--delete-mark-overlays ()
  "Delete all extraction-mark overlays in the current buffer."
  (mapc #'delete-overlay unify-archive-modes--mark-overlays)
  (setq unify-archive-modes--mark-overlays nil))

(defun unify-archive-modes--put-mark-overlay ()
  "Put an extraction-mark overlay at the beginning of the current line."
  (let ((position (line-beginning-position)))
    (when (< position (point-max))
      (let ((overlay (make-overlay position position)))
        (overlay-put overlay 'before-string
                     (propertize "✓ " 'face 'unify-archive-modes-mark-face))
        (overlay-put overlay 'priority 20)
        (push overlay unify-archive-modes--mark-overlays)))))

(defun unify-archive-modes--listing-descriptors ()
  "Return the descriptors in listing order for the current archive buffer."
  (if (unify-archive-modes--archive-buffer-p)
      (unify-archive-modes--archive-descriptors)
    (unify-archive-modes--tar-descriptors)))

(defun unify-archive-modes--refresh-marks ()
  "Rebuild selection overlays and discard descriptors no longer in the list."
  (unify-archive-modes--delete-mark-overlays)
  (let* ((entries (unify-archive-modes--entries))
         (live (mapcar #'unify-archive-modes--entry-descriptor entries))
         (listing-start (if (unify-archive-modes--archive-buffer-p)
                            archive-file-list-start
                          (point-min))))
    (setq unify-archive-modes--marked-descriptors
          (cl-remove-if-not (lambda (descriptor) (memq descriptor live))
                            unify-archive-modes--marked-descriptors))
    (save-excursion
      (goto-char listing-start)
      (dolist (descriptor (unify-archive-modes--listing-descriptors))
        (when (memq descriptor unify-archive-modes--marked-descriptors)
          (unify-archive-modes--put-mark-overlay))
        (forward-line 1)))))

(defun unify-archive-modes-mark ()
  "Toggle the extraction mark on the archive member at point."
  (interactive)
  (let* ((descriptor (unify-archive-modes--current-descriptor))
         (entry (unify-archive-modes--entry-for-descriptor descriptor)))
    (unless entry
      (user-error "This archive entry is not extractable"))
    (if (memq descriptor unify-archive-modes--marked-descriptors)
        (setq unify-archive-modes--marked-descriptors
              (delq descriptor unify-archive-modes--marked-descriptors))
      (push descriptor unify-archive-modes--marked-descriptors))
    (unify-archive-modes--refresh-marks)
    (message "%s %s"
             (if (memq descriptor unify-archive-modes--marked-descriptors)
                 "Marked" "Unmarked")
             (unify-archive-modes--entry-name entry))))

(defun unify-archive-modes-unmark ()
  "Remove the extraction mark from the archive member at point."
  (interactive)
  (let ((descriptor (unify-archive-modes--current-descriptor)))
    (setq unify-archive-modes--marked-descriptors
          (delq descriptor unify-archive-modes--marked-descriptors))
    (unify-archive-modes--refresh-marks)
    (message "Unmarked current archive member")))

(defun unify-archive-modes-mark-all ()
  "Mark every extractable member in this archive."
  (interactive)
  (setq unify-archive-modes--marked-descriptors
        (mapcar #'unify-archive-modes--entry-descriptor
                (unify-archive-modes--entries)))
  (unify-archive-modes--refresh-marks)
  (message "Marked %d archive entries"
           (length unify-archive-modes--marked-descriptors)))

(defun unify-archive-modes-unmark-all ()
  "Remove all extraction marks without changing native archive flags."
  (interactive)
  (setq unify-archive-modes--marked-descriptors nil)
  (unify-archive-modes--refresh-marks)
  (message "Cleared archive extraction marks"))

(defun unify-archive-modes--safe-relative-name (name)
  "Validate NAME as a relative archive member path and normalize it."
  (unless (and (stringp name) (not (string-empty-p name)))
    (user-error "Archive contains an empty member name"))
  (let* ((portable (subst-char-in-string ?\\ ?/ name))
         (parts (split-string portable "/" nil)))
    (when (or (string-prefix-p "/" portable)
              (string-prefix-p "~" portable)
              (string-match-p "\\`[[:alpha:]]:" portable)
              (member ".." parts)
              (memq 0 (string-to-list portable)))
      (user-error "Refusing unsafe archive member path: %s" name))
    (setq parts (cl-remove-if (lambda (part)
                                (or (string-empty-p part) (equal part ".")))
                              parts))
    ;; Some TAR creators include a leading `./' directory member.  It
    ;; denotes the extraction root itself, so return nil and let preflight
    ;; ignore it when (and only when) it is a directory entry.
    (when parts (mapconcat #'identity parts "/"))))

(defun unify-archive-modes--inside-root-p (path root)
  "Return non-nil when PATH is lexically inside ROOT."
  (or (equal (directory-file-name path) (directory-file-name root))
      (file-in-directory-p path root)))

(defun unify-archive-modes--check-parent-chain (root relative target)
  "Reject symlink or non-directory parents for RELATIVE beneath ROOT."
  (let ((parent root)
        (parts (butlast (split-string relative "/" t))))
    (dolist (part parts)
      (setq parent (expand-file-name part parent))
      (when (file-symlink-p parent)
        (user-error "Refusing to extract through destination symlink: %s" parent))
      (when (and (file-exists-p parent) (not (file-directory-p parent)))
        (user-error "Destination path component is not a directory: %s" parent)))
    (when (file-symlink-p target)
      (user-error "Refusing to overwrite destination symlink: %s" target))))

(defun unify-archive-modes--prepare-root (directory)
  "Create DIRECTORY if needed and return its canonical directory name."
  (let ((expanded (expand-file-name directory)))
    (unless (file-directory-p expanded)
      (make-directory expanded t))
    (unless (file-directory-p expanded)
      (user-error "Not a directory: %s" expanded))
    (file-name-as-directory (file-truename expanded))))

(defun unify-archive-modes--preflight (entries directory)
  "Validate ENTRIES under DIRECTORY and return those approved for extraction.
The returned entries have normalized names and absolute target paths."
  (let* ((root (unify-archive-modes--prepare-root directory))
         (seen (make-hash-table :test #'equal))
         accepted)
    (dolist (entry entries)
      (let* ((relative (unify-archive-modes--safe-relative-name
                        (unify-archive-modes--entry-name entry)))
             (kind (unify-archive-modes--entry-kind entry)))
        (if (null relative)
            (unless (eq kind 'directory)
              (user-error "Archive member does not name a file or directory: %s"
                          (unify-archive-modes--entry-name entry)))
          (let ((target (expand-file-name relative root)))
            (unless (unify-archive-modes--inside-root-p target root)
              (user-error "Archive path escapes destination: %s" relative))
            (when (gethash target seen)
              (user-error "Archive contains duplicate output path: %s" relative))
            (puthash target t seen)
            (unify-archive-modes--check-parent-chain root relative target)
            (when (and (file-exists-p target)
                       (if (eq kind 'directory)
                           (not (file-directory-p target))
                         (file-directory-p target)))
              (user-error "Destination type conflict: %s" target))
            (when (and (file-exists-p target)
                       (not (eq kind 'directory))
                       (not (file-regular-p target)))
              (user-error "Refusing to replace a non-regular destination: %s"
                          target))
            (setf (unify-archive-modes--entry-name entry) relative
                  (unify-archive-modes--entry-target entry) target)
            (cond
             ((or (eq kind 'directory) (not (file-exists-p target)))
              (push entry accepted))
             ((eq unify-archive-modes-overwrite-policy 'overwrite)
              (push entry accepted))
             ((eq unify-archive-modes-overwrite-policy 'skip) nil)
             ((eq unify-archive-modes-overwrite-policy 'ask)
              (when (yes-or-no-p (format "Overwrite %s? " target))
                (push entry accepted)))
             (t (error "Invalid `unify-archive-modes-overwrite-policy': %S"
                       unify-archive-modes-overwrite-policy)))))))
    ;; A non-directory member must not be an ancestor of another member.
    ;; Otherwise extracting `a' and `a/b' would require treating one file as
    ;; a directory (or creating children through a symlink).
    (dolist (entry entries)
      (unless (eq (unify-archive-modes--entry-kind entry) 'directory)
        (let ((prefix (concat (unify-archive-modes--entry-name entry) "/")))
          (when (cl-some (lambda (other)
                           (and (not (eq entry other))
                                (string-prefix-p
                                 prefix (unify-archive-modes--entry-name other))))
                         entries)
            (user-error "Archive member is a parent of another member: %s"
                        (unify-archive-modes--entry-name entry))))))
    (cons (nreverse accepted) root)))

(defun unify-archive-modes--ensure-entry-parent (entry root)
  "Create ENTRY's parent directory beneath ROOT after rechecking safety."
  (let* ((relative (unify-archive-modes--entry-name entry))
         (target (unify-archive-modes--entry-target entry))
         (parent (file-name-directory target)))
    (unify-archive-modes--check-parent-chain root relative target)
    (when (and parent (not (file-directory-p parent)))
      (make-directory parent t))))

(defun unify-archive-modes--entry-depth (entry)
  "Return the path component depth of ENTRY."
  (length (split-string (unify-archive-modes--entry-name entry) "/" t)))

(defun unify-archive-modes--apply-mode (target mode)
  "Apply ordinary permission bits MODE to TARGET, if MODE is available."
  (when (and (integerp mode) (file-exists-p target)
             (not (file-symlink-p target)))
    ;; Do not propagate setuid, setgid, or sticky bits from an untrusted archive.
    (set-file-modes target (logand mode #o777))))

(defun unify-archive-modes--extract-archive-mode (entries root)
  "Extract archive-mode ENTRIES into ROOT using Emacs' native extractor."
  (let ((directories (cl-remove-if-not
                      (lambda (entry) (eq (unify-archive-modes--entry-kind entry)
                                          'directory))
                      entries))
        (files (cl-remove-if-not
                (lambda (entry) (eq (unify-archive-modes--entry-kind entry) 'file))
                entries)))
    ;; Create explicit directories first, including empty directories.
    (dolist (entry (sort (copy-sequence directories)
                         (lambda (left right)
                           (< (unify-archive-modes--entry-depth left)
                              (unify-archive-modes--entry-depth right)))))
      (unify-archive-modes--ensure-entry-parent entry root)
      (unless (file-directory-p (unify-archive-modes--entry-target entry))
        (make-directory (unify-archive-modes--entry-target entry) t)
        (setf (unify-archive-modes--entry-created entry) t)))
    ;; Extract one member at a time to the exact preflighted target.  Passing
    ;; a list to `archive-copy-file' makes it reconstruct output paths from
    ;; archive names; a single member plus explicit target lets us use the
    ;; normalized path and keep the output mapping identical to preflight.
    (dolist (entry files)
      (unify-archive-modes--ensure-entry-parent entry root)
      ;; Overwrite decisions were already made in `unify-archive-modes--preflight'.
      ;; `archive-copy-file' asks again for existing files, so accept only
      ;; this exact target after the user has approved it.
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _args) t)))
        (archive-copy-file (unify-archive-modes--entry-source-name entry)
                           (unify-archive-modes--entry-target entry)))
      (unify-archive-modes--apply-mode (unify-archive-modes--entry-target entry)
                                 (unify-archive-modes--entry-mode entry)))
    ;; Set directory permissions after children have been written.
    (dolist (entry (sort (copy-sequence directories)
                         (lambda (left right)
                           (> (unify-archive-modes--entry-depth left)
                              (unify-archive-modes--entry-depth right)))))
      (when (unify-archive-modes--entry-created entry)
        (unify-archive-modes--apply-mode (unify-archive-modes--entry-target entry)
                                   (unify-archive-modes--entry-mode entry))))))

(defun unify-archive-modes--tar-entry-index (descriptor)
  "Return DESCRIPTOR's line index in the current TAR listing."
  (or (cl-position descriptor (unify-archive-modes--tar-descriptors) :test #'eq)
      (user-error "TAR archive listing changed during extraction")))

(defun unify-archive-modes--tar-copy-file (entry root)
  "Copy regular TAR ENTRY to its target beneath ROOT."
  (unify-archive-modes--ensure-entry-parent entry root)
  ;; `tar-copy' passes MUSTBENEW to `write-region'; remove an existing target
  ;; only after `unify-archive-modes--preflight' has approved replacement.
  (when (file-exists-p (unify-archive-modes--entry-target entry))
    (delete-file (unify-archive-modes--entry-target entry)))
  (save-excursion
    (goto-char (point-min))
    (forward-line (unify-archive-modes--tar-entry-index
                   (unify-archive-modes--entry-descriptor entry)))
    (tar-copy (unify-archive-modes--entry-target entry)))
  (unify-archive-modes--apply-mode (unify-archive-modes--entry-target entry)
                             (unify-archive-modes--entry-mode entry)))

(defun unify-archive-modes--tar-safe-link-target (entry root)
  "Return the safe absolute link target for TAR symlink ENTRY beneath ROOT."
  (let* ((link-name (unify-archive-modes--entry-link-name entry))
         (portable (and (stringp link-name)
                        (subst-char-in-string ?\\ ?/ link-name)))
         (link-file (unify-archive-modes--entry-target entry))
         (target (and portable
                      (not (string-empty-p portable))
                      (not (file-name-absolute-p portable))
                      (not (string-match-p "\\`[[:alpha:]]:" portable))
                      (not (memq 0 (string-to-list portable)))
                      (expand-file-name portable
                                        (file-name-directory link-file)))))
    (unless (and target (unify-archive-modes--inside-root-p target root))
      (user-error "Refusing unsafe TAR symlink %s -> %s"
                  (unify-archive-modes--entry-name entry) link-name))
    (let ((relative (file-relative-name target root)))
      (unify-archive-modes--check-parent-chain root relative target))
    portable))

(defun unify-archive-modes--tar-create-symlink (entry root)
  "Create the symlink represented by TAR ENTRY beneath ROOT."
  (let* ((link-name (unify-archive-modes--tar-safe-link-target entry root))
         (target (unify-archive-modes--entry-target entry)))
    (unify-archive-modes--ensure-entry-parent entry root)
    (when (or (file-exists-p target) (file-symlink-p target))
      (delete-file target))
    (make-symbolic-link link-name target)))

(defun unify-archive-modes--tar-hardlink-source (entry root)
  "Return the validated source path for TAR hard-link ENTRY beneath ROOT."
  (let* ((link-name (unify-archive-modes--entry-link-name entry))
         (relative (unify-archive-modes--safe-relative-name link-name))
         (source (expand-file-name relative root)))
    (unless (unify-archive-modes--inside-root-p source root)
      (user-error "Refusing unsafe TAR hard link %s -> %s"
                  (unify-archive-modes--entry-name entry) link-name))
    (when (equal source (unify-archive-modes--entry-target entry))
      (user-error "TAR hard link refers to itself: %s"
                  (unify-archive-modes--entry-name entry)))
    (unify-archive-modes--check-parent-chain root relative source)
    source))

(defun unify-archive-modes--tar-create-hardlinks (entries root)
  "Create TAR hard links in ENTRIES, retrying links whose source is later."
  (let ((pending (copy-sequence entries))
        (progress t))
    (while (and pending progress)
      (setq progress nil)
      (let (remaining)
        (dolist (entry pending)
          (let ((source (unify-archive-modes--tar-hardlink-source entry root))
                (target (unify-archive-modes--entry-target entry)))
            (if (and (file-regular-p source) (not (file-symlink-p source)))
                (progn
                  (unify-archive-modes--ensure-entry-parent entry root)
                  (when (or (file-exists-p target) (file-symlink-p target))
                    (delete-file target))
                  (add-name-to-file source target)
                  (setq progress t))
              (push entry remaining))))
        (setq pending (nreverse remaining))))
    (when pending
      (user-error "Could not resolve TAR hard-link target(s): %s"
                  (mapconcat #'unify-archive-modes--entry-name pending ", ")))))

(defun unify-archive-modes--extract-tar-mode (entries root)
  "Extract normalized TAR ENTRIES into ROOT."
  (let ((directories (cl-remove-if-not
                      (lambda (entry) (eq (unify-archive-modes--entry-kind entry)
                                          'directory))
                      entries))
        (files (cl-remove-if-not
                (lambda (entry) (eq (unify-archive-modes--entry-kind entry) 'file))
                entries))
        (symlinks (cl-remove-if-not
                   (lambda (entry) (eq (unify-archive-modes--entry-kind entry)
                                       'symlink))
                   entries))
        (hardlinks (cl-remove-if-not
                    (lambda (entry) (eq (unify-archive-modes--entry-kind entry)
                                        'hardlink))
                    entries)))
    ;; Directories are created before files.  Their modes are applied last.
    (dolist (entry (sort (copy-sequence directories)
                         (lambda (left right)
                           (< (unify-archive-modes--entry-depth left)
                              (unify-archive-modes--entry-depth right)))))
      (unify-archive-modes--ensure-entry-parent entry root)
      (unless (file-directory-p (unify-archive-modes--entry-target entry))
        (make-directory (unify-archive-modes--entry-target entry) t)
        (setf (unify-archive-modes--entry-created entry) t)))
    (dolist (entry files)
      (unify-archive-modes--tar-copy-file entry root))
    ;; Link targets can refer to files later in the archive, so links are
    ;; created only after regular files have been copied.
    (dolist (entry symlinks)
      (unify-archive-modes--tar-create-symlink entry root))
    (unify-archive-modes--tar-create-hardlinks hardlinks root)
    (dolist (entry (sort (copy-sequence directories)
                         (lambda (left right)
                           (> (unify-archive-modes--entry-depth left)
                              (unify-archive-modes--entry-depth right)))))
      (when (unify-archive-modes--entry-created entry)
        (unify-archive-modes--apply-mode (unify-archive-modes--entry-target entry)
                                   (unify-archive-modes--entry-mode entry))))))

(defun unify-archive-modes--extract-entries (entries directory)
  "Extract ENTRIES into DIRECTORY and return the number extracted."
  (unless entries
    (user-error "There are no archive entries to extract"))
  (pcase-let* ((`(,approved . ,root)
                (unify-archive-modes--preflight entries directory)))
    (unless approved
      (message "Nothing extracted (all selected destinations were skipped)"))
    (when approved
      (if (unify-archive-modes--archive-buffer-p)
          (unify-archive-modes--extract-archive-mode approved root)
        (unify-archive-modes--extract-tar-mode approved root)))
    (when approved
      (message "Extracted %d archive entr%s to %s"
               (length approved) (if (= (length approved) 1) "y" "ies") root))
    (length approved)))

(defun unify-archive-modes--marked-entries ()
  "Return currently marked entries, preserving archive listing order."
  (let ((marked unify-archive-modes--marked-descriptors))
    (cl-remove-if-not
     (lambda (entry)
       (memq (unify-archive-modes--entry-descriptor entry) marked))
     (unify-archive-modes--entries))))

(defun unify-archive-modes-extract-marked ()
  "Extract marked archive entries into `default-directory'."
  (interactive)
  (unify-archive-modes--extract-entries (unify-archive-modes--marked-entries)
                                  default-directory))

(defun unify-archive-modes-extract-to (directory)
  "Extract marked archive entries into DIRECTORY."
  (interactive
   (list (read-directory-name "Extract marked entries to: "
                              default-directory nil nil)))
  (unify-archive-modes--extract-entries (unify-archive-modes--marked-entries) directory))

(defun unify-archive-modes-extract-all ()
  "Extract every supported entry in the current archive into `default-directory'."
  (interactive)
  (unify-archive-modes--extract-entries (unify-archive-modes--entries) default-directory))

(defun unify-archive-modes-extract-all-to (directory)
  "Extract every supported entry in the current archive into DIRECTORY."
  (interactive
   (list (read-directory-name "Extract entire archive to: "
                              default-directory nil nil)))
  (unify-archive-modes--extract-entries (unify-archive-modes--entries) directory))

(defvar unify-archive-modes-mode-map
  (let ((map (make-sparse-keymap))
        (extract-map (make-sparse-keymap)))
    (define-key map (kbd "m") #'unify-archive-modes-mark)
    (define-key map (kbd "A") #'unify-archive-modes-mark-all)
    (define-key map (kbd "U") #'unify-archive-modes-unmark-all)
    (define-key map (kbd "X") extract-map)
    (define-key extract-map (kbd "u") #'unify-archive-modes-unmark)
    (define-key extract-map (kbd "x") #'unify-archive-modes-extract-marked)
    (define-key extract-map (kbd "t") #'unify-archive-modes-extract-to)
    (define-key extract-map (kbd "a") #'unify-archive-modes-extract-all)
    (define-key extract-map (kbd "A") #'unify-archive-modes-extract-all-to)
    map)
  "Keymap for `unify-archive-modes-mode'.")

;;;###autoload
(define-minor-mode unify-archive-modes-mode
  "Unified marking and extraction commands for `archive-mode' and `tar-mode'.

\<unify-archive-modes-mode-map>
\[unify-archive-modes-mark] marks or unmarks the current member.
\[unify-archive-modes-mark-all] marks all extractable entries.
\[unify-archive-modes-unmark-all] clears extraction marks.
Use the \[unify-archive-modes-extract-marked] and related commands under the X prefix
for extraction."
  :lighter " ArcD"
  :keymap unify-archive-modes-mode-map
  (if unify-archive-modes-mode
      ;; `archive-mode-hook' runs before archive-mode has built its listing.
      ;; In that case the next interactive operation will see the final list;
      ;; when users re-enable the minor mode later, restore any saved marks.
      (when (or (unify-archive-modes--tar-buffer-p)
                (and (unify-archive-modes--archive-buffer-p)
                     (bound-and-true-p archive-file-list-start)))
        (unify-archive-modes--refresh-marks))
    (unify-archive-modes--delete-mark-overlays)))

(defun unify-archive-modes--enable-in-archive-buffer ()
  "Enable `unify-archive-modes-mode' in a native archive listing."
  (setq-local unify-archive-modes--marked-descriptors nil)
  (setq-local unify-archive-modes--mark-overlays nil)
  (add-hook 'change-major-mode-hook #'unify-archive-modes--cleanup nil t)
  (unify-archive-modes-mode 1))

(defun unify-archive-modes--cleanup ()
  "Clean up extraction marks when leaving an archive listing."
  (unify-archive-modes--delete-mark-overlays))

(add-hook 'archive-mode-hook #'unify-archive-modes--enable-in-archive-buffer)
(add-hook 'tar-mode-hook #'unify-archive-modes--enable-in-archive-buffer)

;;;###autoload
(defun unify-archive-modes-setup ()
  "Enable `unify-archive-modes-mode' in the current archive listing buffer."
  (interactive)
  (unify-archive-modes--check-buffer)
  (add-hook 'change-major-mode-hook #'unify-archive-modes--cleanup nil t)
  (unify-archive-modes-mode 1)
  (unify-archive-modes--refresh-marks))

(provide 'unify-archive-modes)

;;; unify-archive-modes.el ends here
