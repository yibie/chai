;;; chai-library-table.el --- Table component for Chai Library -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Yibie
;; Author: Yibie <yibie@outlook.com>
;; Keywords: library, reading, chai
;; Package-Requires: ((emacs "29.1") (chai-library "0.1.0"))

;;; Commentary:
;; This module provides the table UI component for Chai Library using tabulated-list-mode.

(require 'chai-library)
(require 'tabulated-list)
(require 'cl-lib)
(require 'seq)
(require 'transient)

(defgroup chai-library-table nil
  "Table component for Chai Library."
  :group 'chai-library)

;;; Cell Formatting Functions

(defun chai-library--format-status-value (status)
  "Format STATUS value as a propertized string."
  (propertize (pcase status
                ('reading "📖")
                ('done "✅")
                ('archived "📦")
                (_ "⚪️"))
              'face (pcase status
                      ('reading 'chai-library-status-reading)
                      ('done 'chai-library-status-done)
                      ('archived 'chai-library-status-archived)
                      (_ 'chai-library-status-unread))))

(defun chai-library--format-rating-value (rating)
  "Format RATING value as a propertized string."
  (propertize (make-string (or rating 0) ?★)
              'face 'chai-library-rating))

;;; Faces

(defface chai-library-status-reading
  '((t :inherit success))
  "Face for books with `reading' status.")

(defface chai-library-status-done
  '((t :inherit info))
  "Face for books with `done' status.")

(defface chai-library-status-unread
  '((t :inherit shadow))
  "Face for books with `unread' status.")

(defface chai-library-status-archived
  '((t :inherit shadow))
  "Face for books with `archived' status.")

(defface chai-library-title
  '((t :inherit shadow))
  "Face for title column.")

(defface chai-library-author
  '((t :inherit shadow))
  "Face for author column.")

(defface chai-library-time
  '((t :inherit shadow))
  "Face for time column.")

(defface chai-library-rating
  '((t :inherit shadow :foreground "#cf9f30"))
  "Face for rating column.")

(defface chai-library-keywords
  '((t :inherit shadow))
  "Face for keywords column.")

;;; Table Format

(defvar chai-library-tabulated-format
  `[("Status" 4 t)
    ("Rating" 11 ,(lambda (a b)
                    (let ((ra (length (aref (cadr a) 1)))
                          (rb (length (aref (cadr b) 1))))
                      (< ra rb)))
               :right-align nil)
    ("Author" 20 t)
    ("Title" 45 t)
    ("Keywords" 25 nil)
    ("Time" 12 t)]
  "Format specification for `tabulated-list-mode`.")

(defvar-local chai-library--filter nil
  "Current filter pattern.")

;;; Major Mode

(defun chai-library--disable-evil ()
  "Disable Evil locally so Chai Library single-key commands work."
  (when (fboundp 'evil-local-mode)
    (evil-local-mode -1)))

(define-derived-mode chai-library-mode tabulated-list-mode "Chai Library"
  "Major mode for viewing Chai library."
  (setq tabulated-list-format chai-library-tabulated-format)
  (setq tabulated-list-padding 1)
  (setq tabulated-list-sort-key '("Time" . t))
  (add-hook 'tabulated-list-revert-hook #'chai-library-refresh nil t))

(add-hook 'chai-library-mode-hook #'chai-library--disable-evil)

(defvar chai-library--installed-keybindings nil
  "Key strings currently installed from `chai-library-keybindings'.")

(defcustom chai-library-keybindings
  '(("RET" . chai-library-open-book-at-point)
    ("/"   . chai-library-set-filter)
    ("?"   . chai-library-menu)
    ("c"   . chai-library-clear-filter)
    ("g"   . chai-library-refresh)
    ("a"   . chai-library-add)
    ("s"   . chai-library-set-status)
    ("r"   . chai-library-set-rating)
    ("S"   . chai-library-cycle-sort)
    ("k"   . chai-library-set-keywords)
    ("d"   . chai-library-delete)
    ("f"   . chai-library-search)
    ("F"   . chai-library-search-book)
    ("h"   . chai-show-book-marks)
    ("0"   . chai-library-set-rating-0)
    ("1"   . chai-library-set-rating-1)
    ("2"   . chai-library-set-rating-2)
    ("3"   . chai-library-set-rating-3)
    ("4"   . chai-library-set-rating-4)
    ("5"   . chai-library-set-rating-5))
  "Keybindings installed in `chai-library-mode-map'.
Set this before loading `chai-library-table', or call
`chai-library-apply-keybindings' after changing it."
  :type '(repeat (cons (string :tag "Key")
                       (function :tag "Command")))
  :group 'chai-library-table)

(defun chai-library-apply-keybindings ()
  "Apply `chai-library-keybindings' to `chai-library-mode-map'."
  (dolist (key chai-library--installed-keybindings)
    (define-key chai-library-mode-map (kbd key) nil))
  (setq chai-library--installed-keybindings nil)
  (dolist (binding chai-library-keybindings)
    (define-key chai-library-mode-map (kbd (car binding)) (cdr binding))
    (push (car binding) chai-library--installed-keybindings)))

(transient-define-prefix chai-library-menu ()
  "Chai Library command menu."
  [["Navigate"
    ("RET" "open" chai-library-open-book-at-point)
    ("g" "refresh" chai-library-refresh)
    ("S" "sort" chai-library-cycle-sort)]
   ["Filter"
    ("/" "set" chai-library-set-filter)
    ("c" "clear" chai-library-clear-filter)]
   ["Metadata"
    ("s" "status" chai-library-set-status)
    ("r" "rating" chai-library-set-rating)
    ("k" "keywords" chai-library-set-keywords)
    ("a" "rename" chai-library-add)]
   ["Rating"
    ("0" "clear" chai-library-set-rating-0)
    ("1" "1 star" chai-library-set-rating-1)
    ("2" "2 stars" chai-library-set-rating-2)
    ("3" "3 stars" chai-library-set-rating-3)
    ("4" "4 stars" chai-library-set-rating-4)
    ("5" "5 stars" chai-library-set-rating-5)]
   ["Search"
    ("f" "search library" chai-library-search)
    ("F" "search this book" chai-library-search-book)
    ("h" "highlights" chai-show-book-marks)]
   ["Files"
    ("R" "auto rename all" chai-library-auto-rename-all)
    ("d" "delete" chai-library-delete)]])

;;; Data Conversion

(defun chai-library--book-to-entry (book)
  "Convert a chai-book struct to a tabulated-list entry.
Returns (ID VECTOR).
Uses simple propertized strings for display."
  (let* ((status (chai-book-status book))
         (rating (chai-book-rating book))
         (status-cell (chai-library--format-status-value status))
         (rating-cell (chai-library--format-rating-value rating)))
    (list book  ; Use the book struct itself as the ID for easy retrieval
          (vector
           status-cell
           rating-cell
           ;; Author
           (propertize (or (chai-book-author book) "")
                       'face 'chai-library-author)
           ;; Title
           (propertize (or (chai-book-title book) "Untitled")
                       'face 'chai-library-title)
           ;; Keywords
           (propertize (string-join (or (chai-book-keywords book) nil) ",")
                       'face 'chai-library-keywords)
           ;; Time
           (propertize (format-time-string "%Y-%m-%d" (chai-book-modified book))
                       'face 'chai-library-time)))))


(defun chai-library--filter-books (books pattern)
  "Filter BOOKS by PATTERN."
  (if (or (not pattern) (string-empty-p pattern))
      books
    (seq-filter (lambda (book)
                  (let ((title (chai-book-title book))
                        (author (or (chai-book-author book) ""))
                        (keywords (string-join (or (chai-book-keywords book) nil) " ")))
                    (or (string-match-p pattern title)
                        (string-match-p pattern author)
                        (string-match-p pattern keywords))))
                books)))

;;; Commands

(defun chai-library--same-book-p (book id path)
  "Return non-nil when BOOK matches ID or PATH."
  (and book
       (or (and id (equal (chai-book-id book) id))
           (and path (equal (expand-file-name (chai-book-file-path book))
                            (expand-file-name path))))))

(defun chai-library--goto-book-or-line (id path line column)
  "Move point to book matching ID/PATH, falling back to LINE and COLUMN."
  (let (found)
    (goto-char (point-min))
    (while (and (not found) (not (eobp)))
      (let ((book (tabulated-list-get-id)))
        (if (chai-library--same-book-p book id path)
            (setq found t)
          (forward-line 1))))
    (unless found
      (goto-char (point-min))
      (forward-line (max 0 (1- line))))
    (move-to-column column)))

(defun chai-library-refresh ()
  "Refresh the library display.
Use `chai-library-auto-rename-all' to batch-rename unmanaged files."
  (interactive)
  (let* ((current-book (chai-library-get-book-at-point))
         (current-id (and current-book (chai-book-id current-book)))
         (current-path (and current-book (chai-book-file-path current-book)))
         (current-line (line-number-at-pos))
         (current-column (current-column))
         (all-books (chai-library-scan))
         (books (if chai-library--filter
                    (chai-library--filter-books all-books chai-library--filter)
                  all-books)))
    (setq tabulated-list-entries
          (mapcar #'chai-library--book-to-entry books))
    (tabulated-list-print t)
    (chai-library--goto-book-or-line current-id current-path current-line current-column)))


;;;###autoload
(defun chai-library-open ()
  "Display Chai library table in a full-frame window."
  (interactive)
  (let ((buf (get-buffer-create "*Chai Library*")))
    (with-current-buffer buf
      (chai-library-mode)
      (chai-library-refresh))
    (pop-to-buffer buf)
    (delete-other-windows)))


(defun chai-library-get-book-at-point ()
  "Get the book struct at point, supporting both backend modes."
  (or (tabulated-list-get-id)
      (get-text-property (point) 'chai-book)))

(defun chai-library-open-book-at-point ()
  "Open the book file at current point."
  (interactive)
  (let ((book (chai-library-get-book-at-point)))
    (if book
        (let ((path (chai-book-file-path book)))
          (unless (and (stringp path) (file-exists-p path))
            (user-error "File not found (stale entry?). Try `g` to refresh: %s" path))
          (find-file path))
      (user-error "No book at this line"))))

(defun chai-library--update-book-path-after-rename (book old-path new-path)
  "Update BOOK path in-place after renaming OLD-PATH -> NEW-PATH.

This keeps the tabulated-list entry stable (it stores BOOK as its ID), and
prevents opening a stale path (which would create an empty buffer).
Also updates any live buffer visiting OLD-PATH and the scan cache."
  (when (and (stringp old-path) (stringp new-path) (not (string= old-path new-path)))
    ;; If the old file is currently visited, update that buffer too.
    (when-let* ((buf (get-file-buffer old-path)))
      (with-current-buffer buf
        ;; File is already renamed on disk; just update buffer bookkeeping.
        (set-visited-file-name new-path t))))
  (when (and book (stringp new-path))
    (setf (chai-book-file-path book) new-path))
  ;; Keep scan cache consistent: filename -> chai-book
  (when (and (boundp 'chai-library--cache-hash)
             (hash-table-p chai-library--cache-hash)
             (stringp old-path)
             (stringp new-path))
    (let ((old-name (file-name-nondirectory old-path))
          (new-name (file-name-nondirectory new-path)))
      (unless (string= old-name new-name)
        (remhash old-name chai-library--cache-hash)
        (puthash new-name book chai-library--cache-hash)))))

(defun chai-library--ensure-managed-book (book)
  "Return BOOK after adopting its file into the managed naming format."
  (if (chai-book-id book)
      book
    (let* ((old-path (chai-book-file-path book))
           (result (chai-library--rename-to-managed old-path)))
      (pcase (car result)
        ('success
         (let* ((new-path (cdr result))
                (new-book (chai-library--parse-filename
                           (file-name-nondirectory new-path)
                           (file-name-directory new-path))))
           (setf (chai-book-id book) (chai-book-id new-book))
           (setf (chai-book-author book) (chai-book-author new-book))
           (setf (chai-book-title book) (chai-book-title new-book))
           (setf (chai-book-keywords book) (chai-book-keywords new-book))
           (setf (chai-book-status book) (chai-book-status new-book))
           (setf (chai-book-rating book) (chai-book-rating new-book))
           (setf (chai-book-file-path book) new-path)
           (chai-library--update-book-path-after-rename book old-path new-path)
           book))
        ('managed book)
        ('exists (user-error "Target file already exists: %s" (cdr result)))
        ('error (user-error "Cannot adopt file: %s" (cdr result)))
        (_ (user-error "Cannot adopt file: %S" result))))))

(defun chai-library-set-filter (pattern)
  "Set filter pattern."
  (interactive "sFilter pattern: ")
  (setq chai-library--filter (if (string-empty-p pattern) nil pattern))
  (chai-library-refresh))

(defun chai-library-clear-filter ()
  "Clear current filter."
  (interactive)
  (setq chai-library--filter nil)
  (chai-library-refresh))

;;; Commands

(defun chai-library-add ()
  "Import/Rename the current file to match Chai naming convention.
Prompts for a new filename starting with an ID.
If the current file already has an ID, it is preserved.
Format: ID__Author__Title.org"
  (interactive)
  (let* ((book (or (chai-library-get-book-at-point) (user-error "No book selected")))
         (current-path (chai-book-file-path book))
         (current-id (chai-book-id book))
         (current-base (file-name-base current-path))
         (id (or current-id (chai-library--generate-id)))
         ;; Initial input:
         ;; If file starts with ID, use base as is (user edits suffix).
         ;; If not, prepend generated ID.
         (initial-input (if current-id
                           (concat current-base)
                         (concat id "__" current-base)))
         (new-base (read-string "New Book (Format: ID__Author__Title): " initial-input))
         (safe-base (replace-regexp-in-string "[/\\:*?\"<>|[:space:]]+" "-" new-base))
         (new-filename (concat safe-base ".org"))
         (new-path (expand-file-name new-filename (file-name-directory current-path))))
    
    (when (equal current-path new-path)
      (user-error "Filename unchanged"))
    
    (when (file-exists-p new-path)
      (user-error "Target file already exists: %s" new-path))
    
    (rename-file current-path new-path)
    (chai-library--ensure-file-id new-path)
    (chai-library--update-book-path-after-rename book current-path new-path)
    (message "Renamed to: %s" new-filename)
    (chai-library-refresh)))

(defun chai-library-set-status ()
  "Set status for the book at point."
  (interactive)
  (let* ((book (or (chai-library-get-book-at-point) (user-error "No book selected")))
         (current-path (chai-book-file-path book))
         (current-rating (chai-book-rating book))
         (book-id (chai-book-id book))
         (status-str (completing-read "Status: "
                                      (mapcar #'symbol-name chai-library-status-choices)
                                      nil t))
         (status (intern status-str)))
    (unless book-id
      (setq book (chai-library--ensure-managed-book book)
            current-path (chai-book-file-path book)
            book-id (chai-book-id book)))
    (let ((new-path (chai-library--rename-managed-file-state current-path status current-rating)))
      (chai-library--update-book-path-after-rename book current-path new-path)
      (setf (chai-book-status book) status)
      (setf (chai-book-rating book) current-rating)
      (chai-library-refresh))))

(defun chai-library--set-rating-internal (rating)
  "Internal helper to set RATING for book at point."
  (let* ((book (or (chai-library-get-book-at-point) (user-error "No book selected")))
         (current-path (chai-book-file-path book))
         (current-status (chai-book-status book))
         (book-id (chai-book-id book)))
    (unless book-id
      (setq book (chai-library--ensure-managed-book book)
            current-path (chai-book-file-path book)
            book-id (chai-book-id book)))
    (let ((new-path (chai-library--rename-managed-file-state current-path current-status rating)))
      (chai-library--update-book-path-after-rename book current-path new-path)
      (setf (chai-book-status book) current-status)
      (setf (chai-book-rating book) rating)
      (chai-library-refresh))))

(defun chai-library-set-rating (rating)
  "Set RATING for the book at point."
  (interactive "nRating (0-5): ")
  (unless (and (>= rating 0) (<= rating 5))
    (user-error "Rating must be between 0 and 5"))
  (chai-library--set-rating-internal (if (= rating 0) nil rating)))

(defun chai-library-set-rating-0 () (interactive) (chai-library--set-rating-internal nil))
(defun chai-library-set-rating-1 () (interactive) (chai-library--set-rating-internal 1))
(defun chai-library-set-rating-2 () (interactive) (chai-library--set-rating-internal 2))
(defun chai-library-set-rating-3 () (interactive) (chai-library--set-rating-internal 3))
(defun chai-library-set-rating-4 () (interactive) (chai-library--set-rating-internal 4))
(defun chai-library-set-rating-5 () (interactive) (chai-library--set-rating-internal 5))

(defun chai-library-cycle-sort ()
  "Cycle sorting through Author, Title, Time, Rating, Status."
  (interactive)
  (let* ((sort-cols '("Author" "Title" "Time" "Rating" "Status"))
         (current-col (car tabulated-list-sort-key))
         (next-col (or (cadr (member current-col sort-cols)) (car sort-cols))))
    (setq tabulated-list-sort-key (cons next-col (not (cdr tabulated-list-sort-key))))
    (message "Sorting by %s" next-col)
    (tabulated-list-revert)))

(defun chai-library-set-keywords ()
  "Set keywords for the book at point.
Keywords are stored in the filename as ==keyword1_keyword2.
Input is a comma-separated list; spaces within each keyword become hyphens."
  (interactive)
  (let* ((book (or (chai-library-get-book-at-point) (user-error "No book selected")))
         (current-path (chai-book-file-path book))
         (book-id (chai-book-id book))
         (current-keywords (chai-book-keywords book))
         (current-kw-str (string-join (or current-keywords nil) ", "))
         (new-kw-str (read-string "Keywords (comma-separated): " current-kw-str))
         (new-keywords (when (not (string-empty-p (string-trim new-kw-str)))
                         (seq-remove #'string-empty-p
                                     (mapcar (lambda (s)
                                               (replace-regexp-in-string "[[:space:]]+" "-" (string-trim s)))
                                             (split-string new-kw-str "[,，]" t))))))
    (unless book-id
      (setq book (chai-library--ensure-managed-book book)
            current-path (chai-book-file-path book)
            book-id (chai-book-id book)))
    (setf (chai-book-keywords book) new-keywords)
    (let* ((new-filename (chai-library--generate-filename book))
           (dir (file-name-directory current-path))
           (new-path (expand-file-name new-filename dir)))
      (unless (string= (file-truename current-path) (file-truename new-path))
        (when (file-exists-p new-path)
          (user-error "Target file already exists: %s" new-path))
        (rename-file current-path new-path)
        (chai-library--update-book-path-after-rename book current-path new-path))
      (message "Keywords: %s" (if new-keywords (string-join new-keywords ", ") "(none)"))
      (chai-library-refresh))))

(defun chai-library-delete ()
  "Delete the book file at point.
Prompts for confirmation before deleting."
  (interactive)
  (let* ((book (or (chai-library-get-book-at-point) (user-error "No book selected")))
         (file-path (chai-book-file-path book))
         (title (or (chai-book-title book) (file-name-base file-path))))
    (when (yes-or-no-p (format "Delete \"%s\"? " title))
      (delete-file file-path)
      (message "Deleted: %s" file-path)
      (chai-library-refresh))))

(chai-library-apply-keybindings)

(provide 'chai-library-table)
;;; chai-library-table.el ends here
