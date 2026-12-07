;;; chai-marks.el --- Where the highlights and comments of each book are -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Yibie

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A highlight or a comment is written in its book; the book stays the only
;; record of it.  This file keeps a hash table that says where each one is,
;; per Library book: kind, type, note, line and position, the outline it
;; sits under, and a short preview of its text.  The context panel draws from
;; it, and another package can list a book's marks without opening the book.
;;
;; The table follows the books as you work:
;;
;; - Opening a book, and every highlight command, records the marks Chai
;;   has just parsed for its faces, so nothing is parsed twice.
;; - Saving a book records it again, since typing moves what follows.
;; - Asking for a book whose file changed elsewhere (another machine, a
;;   re-import) reads that one book again; no command scans the Library.
;;
;; The table is written to `chai-marks-file' a few idle seconds after it
;; changes.  The file is derived data: deleting it costs only reading each
;; book again when it is next asked for.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'chai-library)

(declare-function chai--collect-entries "chai")

(defgroup chai-marks nil
  "Where the highlights and comments of each Library book are."
  :group 'chai)

(defcustom chai-marks-file
  (expand-file-name "marks.eld" (expand-file-name "chai/" user-emacs-directory))
  "File the table of marks is kept in between sessions.
It is derived data: deleting it costs only reading each book again."
  :type 'file
  :group 'chai-marks)

(defcustom chai-marks-preview-chars 120
  "Characters of a mark's text kept as its preview."
  :type 'integer
  :group 'chai-marks)

(defcustom chai-marks-save-delay 2
  "Idle seconds after a change before the table is written."
  :type 'number
  :group 'chai-marks)

(defconst chai-marks--format 1
  "Format of `chai-marks-file'; a file of another format is not read.")

(defvar chai-marks--table nil
  "Book ID to record, or nil before `chai-marks-file' is read.
A record is a plist: `:file', `:mtime' (of the file when recorded),
`:saved' (nil when the buffer held unsaved changes), `:title' and `:marks'.")

(defvar chai-marks--ticks (make-hash-table :test 'equal)
  "Book ID to the `buffer-chars-modified-tick' its record was taken at.
Kept for this session only: a tick means nothing to another one.")

(defvar chai-marks--save-timer nil
  "Pending write of the table, or nil.")

;;; The table and its file

(defun chai-marks--read ()
  "Return the table kept in `chai-marks-file', or an empty one."
  (let ((table (make-hash-table :test 'equal)))
    (when (file-readable-p chai-marks-file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents chai-marks-file)
            (let ((data (read (current-buffer))))
              (when (eql (plist-get data :format) chai-marks--format)
                (dolist (pair (plist-get data :books))
                  (when (stringp (car pair))
                    (puthash (car pair) (cdr pair) table))))))
        (error
         (message "Chai marks: %s cannot be read, starting empty (%s)"
                  chai-marks-file (error-message-string err)))))
    table))

(defun chai-marks--table ()
  "Return the table of marks, reading it on first use."
  (or chai-marks--table
      (setq chai-marks--table (chai-marks--read))))

(defun chai-marks-save ()
  "Write the table of marks to `chai-marks-file' now."
  (interactive)
  (when chai-marks--save-timer
    (cancel-timer chai-marks--save-timer)
    (setq chai-marks--save-timer nil))
  (when chai-marks--table
    (let (books)
      (maphash (lambda (id record) (push (cons id record) books))
               chai-marks--table)
      (setq books (sort books (lambda (a b) (string< (car a) (car b)))))
      (make-directory (file-name-directory chai-marks-file) t)
      (let ((print-length nil)
            (print-level nil)
            (coding-system-for-write 'utf-8))
        (with-temp-file chai-marks-file
          (insert ";;; Chai marks.  Derived data; deleting it costs a re-read."
                  "  -*- mode: lisp-data; coding: utf-8 -*-\n")
          (prin1 (list :format chai-marks--format :books books)
                 (current-buffer))
          (insert "\n"))))))

(defun chai-marks--schedule-save ()
  "Write the table a few idle seconds from now."
  (when chai-marks--save-timer
    (cancel-timer chai-marks--save-timer))
  (setq chai-marks--save-timer
        (run-with-idle-timer chai-marks-save-delay nil #'chai-marks-save)))

(defun chai-marks--flush ()
  "Write a pending change before Emacs exits."
  (when chai-marks--save-timer
    (chai-marks-save)))

(add-hook 'kill-emacs-hook #'chai-marks--flush)

;;; Recording a book

(defun chai-marks--book-id (file)
  "Return the Library ID of FILE when it is a book of the Library, or nil.
Only a file under `chai-library-directory' is a book: an archived copy
keeps the ID in its name and must not stand for it.
The name rule is `chai--export-source-id''s, kept here so this file does
not need `chai' loaded to tell a book."
  (when (and (stringp file)
             (file-in-directory-p file chai-library-directory)
             (string-match
              "\\`\\([0-9]\\{14\\}\\|[0-9]\\{8\\}T[0-9]\\{6\\}\\)__"
              (file-name-nondirectory file)))
    (match-string 1 (file-name-nondirectory file))))

(defun chai-marks--mtime (file)
  "Return the modification time of FILE as a float, or nil."
  (when-let* ((attributes (file-attributes file)))
    (float-time (file-attribute-modification-time attributes))))

(defun chai-marks--entries ()
  "Return the Chai entries of the whole current buffer, narrowed or not.
A narrowed parse would hold one part of the book, numbered from its start."
  (save-restriction
    (widen)
    (chai--collect-entries)))

(defun chai-marks--title (file)
  "Return the title of the book in the current buffer, kept in FILE."
  (or (save-restriction
        (widen)
        (cadr (assoc "TITLE" (org-collect-keywords '("TITLE")))))
      (nth 2 (chai-library--parse-managed-filename file))
      (file-name-base file)))

(defun chai-marks--preview (text)
  "Return TEXT on one line, cut to `chai-marks-preview-chars'."
  (truncate-string-to-width
   (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or text "")))
   chai-marks-preview-chars nil nil "…"))

(defun chai-marks--from-entries (entries)
  "Return the marks of ENTRIES, Chai entries parsed from the current buffer."
  (save-excursion
    (save-restriction
      (widen)
      (mapcar
       (lambda (entry)
         (let ((beg (plist-get entry :beg)))
           (list :kind (plist-get entry :kind)
                 :type (plist-get entry :type)
                 :note (plist-get entry :note)
                 :line (plist-get entry :line)
                 :beg beg
                 :end (plist-get entry :end)
                 :outline (progn
                            (goto-char beg)
                            (unless (org-before-first-heading-p)
                              (org-get-outline-path t t)))
                 :preview (chai-marks--preview (plist-get entry :text)))))
       entries))))

(defun chai-marks--record (id file entries saved)
  "Record ENTRIES as the marks of book ID kept in FILE, from the current buffer.
SAVED is nil when the buffer holds changes its file does not.  The table
is written only when what it says changed."
  (let* ((table (chai-marks--table))
         (old (gethash id table))
         (record (list :file (expand-file-name file)
                       :mtime (chai-marks--mtime file)
                       :saved (and saved t)
                       :title (chai-marks--title file)
                       :marks (chai-marks--from-entries entries))))
    (puthash id (buffer-chars-modified-tick) chai-marks--ticks)
    (unless (equal old record)
      (puthash id record table)
      (chai-marks--schedule-save))
    record))

(defun chai-marks-note-entries (entries)
  "Record ENTRIES, just parsed from the current buffer, if it is a book.
Chai calls this whenever it has parsed a book for its faces."
  (when-let* ((file buffer-file-name)
              (id (chai-marks--book-id file)))
    (chai-marks--record id file
                        (if (buffer-narrowed-p) (chai-marks--entries) entries)
                        (not (buffer-modified-p)))))

(defun chai-marks-note-buffer ()
  "Record the marks of the current buffer, if it is a book.
When the text has not changed since the marks were last recorded, as on
saving right after a highlight command, only the file's time is taken;
the book is parsed only when it changed."
  (when-let* ((file buffer-file-name)
              (id (chai-marks--book-id file)))
    (let ((record (gethash id (chai-marks--table))))
      (if (and record
               (equal (plist-get record :file) (expand-file-name file))
               (equal (gethash id chai-marks--ticks) (buffer-chars-modified-tick)))
          (let ((mtime (chai-marks--mtime file))
                (saved (not (buffer-modified-p))))
            (unless (and (equal mtime (plist-get record :mtime))
                         (eq saved (plist-get record :saved)))
              (puthash id (plist-put (plist-put (copy-sequence record) :mtime mtime)
                                     :saved saved)
                       chai-marks--table)
              (chai-marks--schedule-save)))
        (chai-marks--record id file (chai-marks--entries)
                            (not (buffer-modified-p)))))))

(defun chai-marks--scan-file (id file)
  "Read FILE, the book ID, without visiting it, and record its marks."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (org-mode))
    (chai-marks--record id file (chai--collect-entries) t)))

;;; Asking for a book

(defun chai-marks--current-p (record)
  "Return non-nil when RECORD still says what its file holds."
  (and (plist-get record :saved)
       (equal (plist-get record :mtime)
              (chai-marks--mtime (plist-get record :file)))))

(defun chai-marks--locate (id)
  "Return the file of the Library book ID, or nil."
  (when-let* ((book (chai-library-find-by-id id)))
    (chai-book-file-path book)))

(defun chai-marks-book (id &optional file)
  "Return what is known of the marks of the Library book ID, or nil.
FILE, when the caller knows it, is where the book is; the Library is then
not looked through.
The result is a plist: `:file', `:title' and `:marks', each mark a plist of
`:kind' (`highlight' or `comment'), `:type', `:note', `:line', `:beg',
`:end', `:outline' and `:preview'.  A book open in a buffer is taken from
the buffer as it is; a book whose file changed since it was recorded is
read again; a book never recorded is found in the Library and read."
  (let* ((record (gethash id (chai-marks--table)))
         (file (or (and file (file-exists-p file) (expand-file-name file))
                   (and record (plist-get record :file)
                        (file-exists-p (plist-get record :file))
                        (plist-get record :file))
                   (chai-marks--locate id)))
         (buffer (and file (find-buffer-visiting file))))
    (cond
     ((null file)
      (when record
        (remhash id chai-marks--table)
        (chai-marks--schedule-save))
      nil)
     (buffer
      (with-current-buffer buffer
        (if (and record
                 (equal (plist-get record :file) (expand-file-name file))
                 (equal (gethash id chai-marks--ticks)
                        (buffer-chars-modified-tick)))
            record
          (chai-marks--record id file (chai-marks--entries)
                              (not (buffer-modified-p))))))
     ((and record (equal (plist-get record :file) (expand-file-name file))
           (chai-marks--current-p record))
      record)
     (t (chai-marks--scan-file id file)))))

(defun chai-marks-ids ()
  "Return the IDs of the books the table holds, without checking them."
  (let (ids)
    (maphash (lambda (id _record) (push id ids)) (chai-marks--table))
    (sort ids #'string<)))

(provide 'chai-marks)

;;; chai-marks.el ends here
