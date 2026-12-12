;;; chai.el --- Semantic highlights and export for Chai -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Yibie

;; Author: Yibie <yibie@outlook.com>
;; Keywords: outlines, hypermedia, knowledge-management, reading
;; URL: https://github.com/yibie/chai

;;; Commentary:

;; This package provides a lightweight highlighting and export layer for
;; reading and digesting knowledge in Org mode.
;;
;; While reading a source document, mark important fragments with semantic
;; chai links such as [[chai:key][text]] or [[chai:idea:note][text]].  The
;; package can then export the collected highlights as plain text or clean
;; Org markup to the kill ring, ready to be pasted into your own notes
;; (Org-roam, Denote, etc.).
;;
;; Highlights are ordinary Org links, so they survive in any Org buffer
;; without requiring a dedicated minor mode.

;;; Code:

(require 'org)
(require 'org-element)
(require 'ob-core)
(require 'cl-lib)
(require 'subr-x)
(require 'chai-marks)

(declare-function chirp-entry-at-point "chirp-core")
(declare-function chai-library--parse-managed-filename "chai-library")
(declare-function chai-library-get-book-at-point "chai-library-table")
(defvar eww-current-title)
(defvar eww-current-url)

;;; Customization

(defgroup chai nil
  "Customization group for Chai (拆) package."
  :group 'org)

(defcustom chai-context-panel-entry-gap 0.4
  "Height of the blank line between two entries of the context panel.
A share of a line's height; nil puts no gap.  The gap goes between
entries, not inside one: `line-spacing' would also split a long
highlight wrapped over several lines, and its background with it."
  :type '(choice (const :tag "No gap" nil) number)
  :group 'chai)

(defcustom chai-context-books-height 0.3
  "Height of the list of marked books below the panel.
A number below 1 is a share of the frame; an integer is a count of lines."
  :type 'number
  :group 'chai)

(defcustom chai-context-panel-width 0.4
  "Width of the context panel.
A number below 1 is a fraction of the frame's width; an integer is columns."
  :type '(choice (float :tag "Fraction of the frame")
                 (integer :tag "Columns"))
  :group 'chai)

(defcustom chai-stored-notes-keep-after-insertion nil
  "Non-nil means `chai-insert-stored-notes' keeps the inserted notes.
When nil, stored notes are removed once inserted, like
`org-link-keep-stored-after-insertion' does for stored links."
  :type 'boolean
  :group 'chai)

(defvar chai-stored-notes nil
  "Notes stored by `chai-store-notes', most recent first.
Each entry is a plist with :title, :source, :file, :scope, :count, :time and
:text, where :text is the Org subtree inserted by
`chai-insert-stored-notes'.")

;;; Faces

(defgroup chai-faces nil
  "Faces for Chai highlighting."
  :group 'chai)

(defface chai-highlight-important
  '((((background dark))  :background "#5a2d2d" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#FFE0B2" :foreground "#000000" :extend nil))
  "Face for \\='important\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-idea
  '((((background dark))  :background "#1e4040" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#B2DFDB" :foreground "#000000" :extend nil))
  "Face for \\='idea\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-question
  '((((background dark))  :background "#1e3050" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#BBDEFB" :foreground "#000000" :extend nil))
  "Face for \\='question\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-critical
  '((((background dark))  :background "#4a3010" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#FFB74D" :foreground "#000000" :extend nil))
  "Face for \\='critical\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-key
  '((((background dark))  :background "#4a4010" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#FFE082" :foreground "#000000" :extend nil))
  "Face for \\='key\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-core
  '((((background dark))  :background "#5a2020" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#FFCCBC" :foreground "#000000" :extend nil))
  "Face for \\='core\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-detail
  '((((background dark))  :background "#1a3a28" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#DCEDC8" :foreground "#000000" :extend nil))
  "Face for \\='detail\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-example
  '((((background dark))  :background "#1a2e3a" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#E3F2FD" :foreground "#000000" :extend nil))
  "Face for \\='example\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-hard
  '((((background dark))  :background "#2e1e3a" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#EDE7F6" :foreground "#000000" :extend nil))
  "Face for \\='hard\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-block
  '((((background dark))  :background "#1e1e2a" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#ECEFF1" :foreground "#000000" :extend nil))
  "Face for \\='block\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-view
  '((((background dark))  :background "#2a1e3a" :foreground "#F8F8F2" :extend nil)
    (((background light)) :background "#F3E5F5" :foreground "#000000" :extend nil))
  "Face for \\='view\\=' highlights."
  :group 'chai-faces)

(defface chai-highlight-outdated
  '((((background dark))  :foreground "#B0B0B0" :strike-through t :extend nil)
    (((background light)) :foreground "#9E9E9E" :strike-through t :extend nil))
  "Face for \\='outdated\\=' highlights."
  :group 'chai-faces)

(defcustom chai-highlight-types
  '(;; Original types
    ("important" . chai-highlight-important)
    ("idea"      . chai-highlight-idea)
    ("question"  . chai-highlight-question)
    ("critical"  . chai-highlight-critical)
    ;; Extended types
    ("key"       . chai-highlight-key)
    ("core"      . chai-highlight-core)
    ("detail"    . chai-highlight-detail)
    ("example"   . chai-highlight-example)
    ("hard"      . chai-highlight-hard)
    ("block"     . chai-highlight-block)
    ("view"      . chai-highlight-view)
    ("outdated"  . chai-highlight-outdated))
  "Alist mapping highlight types to faces.
Each element is a cons cell (TYPE . FACE), where TYPE is a string
identifier for the highlight (used in the link) and FACE is the
face symbol to use for display."
  :type '(alist :key-type (string :tag "Type Name")
                :value-type (face :tag "Face"))
  :group 'chai)

;;; Link Protocol

(defun chai-link-face (path)
  "Return the face for the given chai link PATH."
  (let ((type (car (split-string path ":"))))
    (or (cdr (assoc type chai-highlight-types))
        'org-link)))

(defun chai-link-follow (path)
  "Follow a chai link.
If PATH is an ID (optionally followed by ::LINE), open the corresponding book.
Otherwise, treated as a highlight tag (no action)."
  (if (string-match
       "\\`\\([0-9]\\{14\\}\\|[0-9]\\{8\\}T[0-9]\\{6\\}\\)\\(?:::\\([1-9][0-9]*\\)\\)?\\'"
       path)
      (let ((id (match-string 1 path))
            (line (match-string 2 path)))
        (if (fboundp 'chai-library-open-book-by-id)
            (let ((buffer (chai-library-open-book-by-id id)))
              (when (and line (bufferp buffer))
                (with-current-buffer buffer
                  (goto-char (point-min))
                  (forward-line (1- (string-to-number line)))))
              buffer)
          (user-error "Chai Library not loaded. Cannot open book with ID: %s" id)))
    (message "Chai highlight: %s" path)))

(defun chai-link-export (path description backend)
  "Export a chai link.
PATH is the link path, DESCRIPTION is the link text,
BACKEND is the export backend."
  (cond
   ((eq backend 'html)
    (format "<span class=\"chai-highlight chai-%s\">%s</span>"
            (car (split-string path ":")) description))
   ((eq backend 'latex)
    (format "\\textbf{%s}" description))
   (t description)))

(defun chai-link-help-echo-at-point ()
  "Return help echo text for the chai link at point, or nil."
  (let ((elem (ignore-errors (org-element-context))))
    (when (and elem
               (eq (org-element-type elem) 'link)
               (string= (org-element-property :type elem) "chai"))
      (let* ((path (org-element-property :path elem))
             (parsed (chai-parse-link-path path))
             (type (car parsed))
             (note (cdr parsed)))
        (if note
            (format "Chai note (%s): %s" type note)
          (format "Chai: %s" type))))))

(defun chai-link-help-echo (window _object pos)
  "Return help echo text for the chai link at POS in WINDOW."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char pos)
      (chai-link-help-echo-at-point))))

(org-link-set-parameters "chai"
                         :face 'chai-link-face
                         :mouse-face 'highlight
                         :help-echo #'chai-link-help-echo
                         :follow #'chai-link-follow
                         :export #'chai-link-export)

;;; Mouse / Context Menu Actions

(defun chai--link-at-point-p (&optional pos)
  "Return non-nil if point (or POS) is on a chai link."
  (save-excursion
    (when pos (goto-char pos))
    (let ((elem (ignore-errors (org-element-context))))
      (and elem
           (eq (org-element-type elem) 'link)
           (string= (org-element-property :type elem) "chai")))))

(defun chai--link-text-at-point (&optional pos)
  "Return the description text of the chai link at point (or POS), or nil."
  (when (chai--link-at-point-p pos)
    (save-excursion
      (when pos (goto-char pos))
      (let* ((elem (org-element-context))
             (cbeg (org-element-property :contents-begin elem))
             (cend (org-element-property :contents-end elem)))
        (when (and cbeg cend)
          (buffer-substring-no-properties cbeg cend))))))

(defun chai--link-end (elem)
  "Return the end position of link ELEM, excluding trailing whitespace."
  (- (org-element-property :end elem)
     (or (org-element-property :post-blank elem) 0)))

(defun chai-mouse-change-type (&optional pos)
  "Change the type of the chai highlight at point (or POS)."
  (interactive)
  (unless (chai--highlight-at-point-p pos)
    (user-error "No chai highlight at point"))
  (save-excursion
    (when pos (goto-char pos))
    (if-let* ((block (chai--block-at-point)))
        (let* ((type (chai--block-type block))
               (note (chai--block-note block))
               (new-type (completing-read "New type: "
                                          (mapcar #'car chai-highlight-types)
                                          nil t type)))
          (chai--replace-block-header block new-type note)
          (chai--after-org-structure-change)
          (chai-refresh-annotations))
      (let* ((elem (org-element-context))
             (path (org-element-property :path elem))
             (parsed (chai-parse-link-path path))
             (type (car parsed))
             (note (cdr parsed))
             (text (or (chai--link-text-at-point) ""))
             (begin (org-element-property :begin elem))
             (end (chai--link-end elem))
             (new-type (completing-read "New type: "
                                        (mapcar #'car chai-highlight-types)
                                        nil t type)))
        (chai-clear-annotations begin end)
        (delete-region begin end)
        (goto-char begin)
        (insert (format "[[chai:%s%s][%s]]"
                        new-type
                        (if note (concat ":" note) "")
                        text))
        (chai--after-org-structure-change)
        (chai-refresh-annotations)))))

(defun chai-mouse-edit-annotation (&optional pos)
  "Edit the annotation of the chai highlight at point (or POS)."
  (interactive)
  (unless (chai--highlight-at-point-p pos)
    (user-error "No chai highlight at point"))
  (save-excursion
    (when pos (goto-char pos))
    (if-let* ((block (chai--block-at-point)))
        (let* ((type (chai--block-type block))
               (note (chai--block-note block))
               (new-note (read-string "Note: " (or note ""))))
          (chai--replace-block-header block type new-note)
          (chai--after-org-structure-change)
          (chai-refresh-annotations))
      (let* ((elem (org-element-context))
             (path (org-element-property :path elem))
             (parsed (chai-parse-link-path path))
             (type (car parsed))
             (note (cdr parsed))
             (text (or (chai--link-text-at-point) ""))
             (begin (org-element-property :begin elem))
             (end (chai--link-end elem))
             (new-note (read-string "Note: " (or note ""))))
        (chai-clear-annotations begin end)
        (delete-region begin end)
        (goto-char begin)
        (if (string-empty-p new-note)
            (insert (format "[[chai:%s][%s]]" type text))
          (insert (format "[[chai:%s:%s][%s]]" type new-note text)))
        (chai--after-org-structure-change)
        (chai-refresh-annotations)))))

(defun chai-mouse-remove-highlight (&optional pos)
  "Remove the chai highlight at point (or POS)."
  (interactive)
  (chai-remove-highlight pos))

(defun chai-mouse-copy-text (&optional pos)
  "Copy the highlighted text at point (or POS)."
  (interactive)
  (let ((text (or (chai--highlight-text-at-point pos)
                  (user-error "No chai highlight at point"))))
    (kill-new text)
    (message "Copied: %s" text)))

(defun chai--context-menu-highlight-key (type)
  "Return the context menu key for highlight TYPE."
  (intern (format "chai-highlight-type-%s" type)))

(defun chai-context-menu (menu click)
  "Add a single Chai submenu to MENU for CLICK event.
The submenu holds actions for the highlight under the click, highlight
actions for the region, comments, and storing or inserting notes.

Menu commands capture the clicked position so they work even if point has moved
after the menu was opened."
  (save-excursion
    (let* ((pos (posn-point (event-start click)))
           (region-p (use-region-p))
           (region-start (and region-p (region-beginning)))
           (region-end (and region-p (region-end)))
           (on-highlight (progn (goto-char pos) (chai--highlight-at-point-p)))
           (sub (make-sparse-keymap "Chai")))
      (when on-highlight
        (define-key-after sub [chai-change-type]
          (list 'menu-item "Change type"
                (lambda () (interactive) (chai-mouse-change-type pos))
                :help "Change the highlight type"))
        (define-key-after sub [chai-edit-annotation]
          (list 'menu-item "Edit annotation"
                (lambda () (interactive) (chai-mouse-edit-annotation pos))
                :help "Edit the highlight annotation"))
        (define-key-after sub [chai-remove]
          (list 'menu-item "Remove highlight"
                (lambda () (interactive) (chai-mouse-remove-highlight pos))
                :help "Remove this highlight"))
        (define-key-after sub [chai-copy-text]
          (list 'menu-item "Copy text"
                (lambda () (interactive) (chai-mouse-copy-text pos))
                :help "Copy the highlighted text"))
        (define-key-after sub [chai-region-separator]
          '(menu-item "--")))
      (define-key-after sub [chai-highlight-region]
        (list 'menu-item "Highlight region..."
              (lambda () (interactive)
                (if region-p
                    (chai-highlight-region
                     region-start region-end
                     (completing-read "Highlight type: " (mapcar #'car chai-highlight-types)))
                  (call-interactively #'chai-highlight-region)))
              :help "Highlight region with any type"))
      (dolist (type-def chai-highlight-types)
        (let* ((type (car type-def))
               (menu-key (vector (chai--context-menu-highlight-key type))))
          (define-key-after sub menu-key
            (list 'menu-item (format "Highlight %s" type)
                  (lambda () (interactive)
                    (if region-p
                        (chai-highlight-region region-start region-end type)
                      (if (use-region-p)
                          (chai-highlight-region (region-beginning) (region-end) type)
                        (user-error "No region selected"))))
                  :help (format "Highlight region as %s" type)))))
      (define-key-after sub [chai-highlight-separator2]
        '(menu-item "--"))
      (define-key-after sub [chai-highlight-annotate]
        (list 'menu-item "Highlight with note..."
              (lambda () (interactive)
                (if region-p
                    (let* ((type (completing-read "Highlight type: " (mapcar #'car chai-highlight-types)))
                           (note (read-string "Note: ")))
                      (if (string-empty-p note)
                          (user-error
                           "Note cannot be empty; use chai-highlight-region for plain highlights")
                        (chai-highlight-annotate region-start region-end type note)))
                  (call-interactively #'chai-highlight-annotate)))
              :help "Highlight region with a note"))
      (define-key-after sub [chai-notes-separator]
        '(menu-item "--"))
      (define-key-after sub [chai-add-comment]
        (list 'menu-item "Add comment"
              (lambda () (interactive)
                (if region-p
                    (chai-insert-comment region-start region-end)
                  (chai-insert-comment)))
              :help "Add a comment block, wrapping region if active"))
      (define-key-after sub [chai-store-notes]
        (list 'menu-item "Store notes"
              (lambda () (interactive)
                (if region-p
                    (chai-store-notes 'region region-start region-end)
                  (chai-store-notes 'buffer)))
              :help "Store highlights and comments for insertion elsewhere"))
      (when chai-stored-notes
        (define-key-after sub [chai-insert-stored-notes]
          (list 'menu-item "Insert stored notes"
                (lambda () (interactive)
                  (goto-char pos)
                  (chai-insert-stored-notes (chai--read-stored-notes)))
                :help "Insert stored notes at the clicked position")))
      (define-key-after menu [chai-separator]
        '(menu-item "--"))
      (define-key-after menu [chai]
        (list 'menu-item "Chai" sub))))
  menu)

;;; Highlight Commands

(defun chai--after-org-structure-change ()
  "Reset Org element cache after Chai changes Org syntax."
  (when (and (derived-mode-p 'org-mode)
             (fboundp 'org-element-cache-reset))
    (org-element-cache-reset)))

(defun chai--insert-highlight-block (start end type &optional note)
  "Replace START..END with a Chai source block of TYPE and optional NOTE."
  (let ((text (buffer-substring-no-properties start end)))
    (delete-region start end)
    (goto-char start)
    (unless (bolp)
      (insert "\n"))
    (insert (chai--block-header-line type note) "\n" text)
    (unless (bolp)
      (insert "\n"))
    (insert "#+END_CHAI")
    (unless (eolp)
      (insert "\n"))
    (chai--after-org-structure-change)
    (chai-refresh-annotations)))

(defun chai--insert-highlight-link (start end type &optional note)
  "Replace START..END with a Chai link of TYPE and optional NOTE."
  (let ((text (buffer-substring-no-properties start end)))
    (delete-region start end)
    (goto-char start)
    (insert (format "[[chai:%s%s][%s]]"
                    type
                    (if (and note (not (string-empty-p note)))
                        (concat ":" note)
                      "")
                    text))
    (chai--after-org-structure-change)
    (chai-refresh-annotations)))

(defun chai--insert-highlight (start end type &optional note)
  "Replace START..END with a Chai link or source block.
Selections without a literal newline use a Chai link; selections containing a
newline use a source block so their original line structure remains intact."
  (if (string-match-p "\n" (buffer-substring-no-properties start end))
      (chai--insert-highlight-block start end type note)
    (chai--insert-highlight-link start end type note)))

;;;###autoload
(defun chai-highlight-region (start end type)
  "Highlight the region from START to END with TYPE."
  (interactive
   (if (use-region-p)
       (list (region-beginning)
             (region-end)
             (completing-read "Highlight type: " (mapcar #'car chai-highlight-types)))
     (user-error "No region selected")))
  (chai--insert-highlight start end type))

;;;###autoload
(defun chai-highlight-annotate (start end type note)
  "Highlight the region from START to END with TYPE and NOTE."
  (interactive
   (if (use-region-p)
       (let* ((type (completing-read "Highlight type: " (mapcar #'car chai-highlight-types)))
              (note (read-string "Note: ")))
         (if (string-empty-p note)
             (user-error "Note cannot be empty; use chai-highlight-region for plain highlights")
           (list (region-beginning) (region-end) type note)))
     (user-error "No region selected")))
  (chai--insert-highlight start end type note))

;;;###autoload
(defun chai-remove-highlight (&optional pos)
  "Remove the chai highlight at point, restoring the plain text.
If POS is non-nil, remove the highlight at that position instead.
Works for Chai links and source blocks."
  (interactive)
  (save-excursion
    (when pos (goto-char pos))
    (if-let* ((block (chai--block-at-point)))
        (let ((begin (org-element-property :begin block))
              (end (chai--element-end block))
              (text (chai--block-text block)))
          (delete-region begin end)
          (goto-char begin)
          (insert text)
          (chai--after-org-structure-change)
          (chai-refresh-annotations)
          (goto-char begin))
      (let ((elem (org-element-context)))
        (unless (and elem
                     (eq (org-element-type elem) 'link)
                     (string= (org-element-property :type elem) "chai"))
          (user-error "No chai highlight at point"))
        (let* ((begin (org-element-property :begin elem))
               (end   (chai--link-end elem))
               (text  (buffer-substring-no-properties
                       (org-element-property :contents-begin elem)
                       (org-element-property :contents-end elem))))
          (chai-clear-annotations begin end)
          (delete-region begin end)
          (insert text)
          (chai--after-org-structure-change)
          (chai-refresh-annotations)
          (goto-char begin))))))

;;; Annotation Rendering

(defun chai-parse-link-path (path)
  "Parse a chai link PATH and return (TYPE . NOTE).
PATH format is either \\='TYPE\\=' or \\='TYPE:NOTE\\='."
  (let ((parts (split-string path ":" nil)))
    (cons (car parts)
          (when (cdr parts)
            (mapconcat #'identity (cdr parts) ":")))))

(defun chai--chai-block-p (element)
  "Return non-nil when ELEMENT is a Chai source special block."
  (and element
       (eq (org-element-type element) 'special-block)
       (string= (upcase (org-element-property :type element)) "CHAI")))

(defun chai--block-at-point (&optional pos)
  "Return the Chai source block at point or POS, or nil."
  (save-excursion
    (when pos (goto-char pos))
    (let* ((element (ignore-errors (org-element-context)))
           (block (or (and (chai--chai-block-p element) element)
                      (and element
                           (org-element-lineage element '(special-block) t)))))
      (and (chai--chai-block-p block) block))))

(defun chai--block-params (block)
  "Return BLOCK's parsed Chai header parameters."
  (org-babel-parse-header-arguments
   (or (org-element-property :parameters block) "")))

(defun chai--block-type (block)
  "Return BLOCK's Chai highlight type, or nil."
  (cdr (assq :type (chai--block-params block))))

(defun chai--block-note (block)
  "Return BLOCK's Chai note, or nil."
  (cdr (assq :note (chai--block-params block))))

(defun chai--block-text (block)
  "Return BLOCK's text without the structural newline before its end marker."
  (let ((begin (org-element-property :contents-begin block))
        (end (org-element-property :contents-end block)))
    (when (and begin end)
      (string-remove-suffix
       "\n" (buffer-substring-no-properties begin end)))))

(defun chai--element-end (element)
  "Return ELEMENT's end position without trailing blank lines."
  (- (org-element-property :end element)
     (or (org-element-property :post-blank element) 0)))

(defun chai--block-header-line (type &optional note)
  "Return a Chai source block header for TYPE and optional NOTE."
  (concat "#+BEGIN_CHAI :type " type
          (if (and note (not (string-empty-p note)))
              (format " :note %S" note)
            "")))

(defun chai--replace-block-header (block type &optional note)
  "Update BLOCK's Chai TYPE and optional NOTE."
  (save-excursion
    (goto-char (org-element-property :begin block))
    (delete-region (line-beginning-position) (line-end-position))
    (insert (chai--block-header-line type note))))

(defun chai--highlight-at-point-p (&optional pos)
  "Return non-nil when point or POS is on a Chai link or source block."
  (and (chai--highlight-entry-at-point pos) t))

(defun chai--highlight-text-at-point (&optional pos)
  "Return Chai highlight text at point or POS, or nil."
  (plist-get (chai--highlight-entry-at-point pos) :text))

(defun chai--highlight-entry-at-point (&optional pos)
  "Return the normalized Chai highlight entry at point or POS, or nil."
  (save-excursion
    (when pos (goto-char pos))
    (let ((element (ignore-errors (org-element-context))))
      (or (chai--highlight-entry-from-element element)
          (when-let* ((block (chai--block-at-point pos)))
            (chai--highlight-entry-from-element block))))))

(defun chai-clear-annotations (&optional start end)
  "Remove all chai annotation overlays in region START to END."
  (remove-overlays (or start (point-min))
                   (or end (point-max))
                   'chai-note-ov t))

(defvar-local chai--block-highlight-overlays nil
  "Face overlays currently applied to Chai source blocks.")

(defun chai--refresh-face-specs ()
  "Recalculate configured highlight faces for the current frame."
  (dolist (face (delete-dups (mapcar #'cdr chai-highlight-types)))
    (when (and (facep face)
               (not (get face 'face-modified)))
      (face-spec-recalc face nil))))

(defun chai--clear-block-highlights ()
  "Remove face overlays from Chai source blocks in the current buffer."
  (mapc #'delete-overlay chai--block-highlight-overlays)
  (setq chai--block-highlight-overlays nil))

(defun chai--render-block-highlights (entries)
  "Apply Org's quote face to Chai block contents in normalized ENTRIES."
  (chai--clear-block-highlights)
  (dolist (entry entries)
    (when (and (eq (plist-get entry :storage) 'block)
               (plist-get entry :contents-beg)
               (plist-get entry :contents-end))
      (let ((overlay (make-overlay (plist-get entry :contents-beg)
                                   (plist-get entry :contents-end))))
        (overlay-put overlay 'face 'org-quote)
        (overlay-put overlay 'chai-block-ov t)
        (overlay-put overlay 'evaporate t)
        (push overlay chai--block-highlight-overlays)))))

(defun chai--render-note-overlays (entries start end)
  "Create after-string overlays for normalized ENTRIES with notes in START..END."
  (dolist (entry entries)
    (let ((lbegin (plist-get entry :beg))
          (lend (plist-get entry :end))
          (type (plist-get entry :type))
          (note (plist-get entry :note)))
      (when (and note
                 lbegin
                 lend
                 (>= lbegin start)
                 (<= lend end))
        (let* ((face (or (cdr (assoc type chai-highlight-types)) 'default))
               (clean-note (substring-no-properties note))
               (body (propertize (concat " " clean-note)
                                 'face `(:inherit ,face
                                         :foreground "#888888"
                                         :slant italic
                                         :height 0.85)))
               (ov (make-overlay lend lend)))
          (overlay-put ov 'after-string body)
          (overlay-put ov 'chai-note-ov t)
          (overlay-put ov 'priority 90))))))

(defun chai--render-annotations ()
  "Render Chai annotations and source block faces from one parsed entry list."
  (chai--refresh-face-specs)
  (let ((entries (chai--collect-entries)))
    (chai-clear-annotations)
    (chai--render-note-overlays entries (point-min) (point-max))
    (chai--render-block-highlights entries)
    ;; The same parse tells the table of marks where they are now.
    (chai-marks-note-entries entries)))

;;;###autoload
(defun chai-refresh-annotations ()
  "Refresh Chai annotations and source block faces in the current buffer."
  (interactive)
  (chai--render-annotations)
  (message "Chai highlights refreshed."))

;;; Context Panel

(defvar chai--context-panel-buf-name "*chai-context*"
  "Buffer name for the chai context panel.")

(defvar-local chai--context-panel-source-buf nil
  "In a book, the book itself; in the panel, the book it shows.
In the panel it is the book's file name instead when the book is not open.")

(defvar-local chai--context-panel-drawn nil
  "In the panel, the book, marks and current type it was last drawn from.")

(defvar-local chai--context-panel-timer nil
  "Idle timer for debounced context panel updates.")

(defun chai--install-context-menu-keys ()
  "Install Chai's context menu keys in the current buffer."
  (when (boundp 'context-menu-entry)
    (let ((map (copy-keymap (current-local-map))))
      ;; The entry itself: `lookup-key' would run its :filter, which needs a
      ;; live window, and a buffer made by a timer or process has none.
      (define-key map [down-mouse-3] context-menu-entry)
      (define-key map [mouse-3] #'ignore)
      (use-local-map map))))

(defun chai--highlight-entry-from-element (element)
  "Return a normalized highlight plist for Chai ELEMENT, or nil."
  (cond
   ((and (eq (org-element-type element) 'link)
         (string= (org-element-property :type element) "chai"))
    (let* ((path (org-element-property :path element))
           (parsed (chai-parse-link-path path))
           (cbeg (org-element-property :contents-begin element))
           (cend (org-element-property :contents-end element))
           (begin (org-element-property :begin element)))
      (list :kind 'highlight
            :storage 'link
            :type (car parsed)
            :note (cdr parsed)
            :text (if (and cbeg cend)
                      (buffer-substring-no-properties cbeg cend)
                    "")
            :line (line-number-at-pos begin)
            :beg begin
            :end (chai--link-end element))))
   ((chai--chai-block-p element)
    (when-let* ((type (chai--block-type element))
                (text (chai--block-text element))
                (begin (org-element-property :begin element)))
      (let ((content-begin (org-element-property :contents-begin element)))
        (list :kind 'highlight
              :storage 'block
              :type type
              :note (chai--block-note element)
              :text text
              :line (line-number-at-pos (or content-begin begin))
              :beg begin
              :end (chai--element-end element)
              :contents-beg content-begin
              :contents-end (org-element-property :contents-end element)))))))

(defun chai--comment-entry-from-element (element)
  "Return a normalized comment plist for a CHAI_COMMENT ELEMENT, or nil."
  (when (and (eq (org-element-type element) 'special-block)
             (string= (upcase (org-element-property :type element))
                      "CHAI_COMMENT"))
    (let* ((cbeg (org-element-property :contents-begin element))
           (cend (org-element-property :contents-end element))
           (begin (org-element-property :begin element)))
      (list :kind 'comment
            :storage 'block
            :text (if (and cbeg cend)
                      (string-trim (buffer-substring-no-properties cbeg cend))
                    "")
            :line (line-number-at-pos begin)
            :beg begin))))

(defun chai--entry-before-p (left right)
  "Return non-nil when normalized entry LEFT precedes RIGHT in the source."
  (let ((left-line (or (plist-get left :line) 0))
        (right-line (or (plist-get right :line) 0)))
    (if (/= left-line right-line)
        (< left-line right-line)
      (< (or (plist-get left :beg) 0)
         (or (plist-get right :beg) 0)))))

(defun chai--collect-entries ()
  "Parse the current buffer into normalized Chai highlight/comment entries."
  (let ((tree (org-element-parse-buffer))
        entries)
    (org-element-map tree 'link
      (lambda (element)
        (when-let* ((entry (chai--highlight-entry-from-element element)))
          (push entry entries))))
    (org-element-map tree 'special-block
      (lambda (element)
        (when-let* ((entry (or (chai--highlight-entry-from-element element)
                               (chai--comment-entry-from-element element))))
          (push entry entries))))
    (sort entries #'chai--entry-before-p)))

(defun chai--collect-highlights ()
  "Return normalized Chai highlight entries in source order."
  (cl-remove-if-not
   (lambda (entry) (eq (plist-get entry :kind) 'highlight))
   (chai--collect-entries)))

(defun chai--collect-comments ()
  "Return normalized free-standing comment entries in source order."
  (cl-remove-if-not
   (lambda (entry) (eq (plist-get entry :kind) 'comment))
   (chai--collect-entries)))

;;;###autoload
(defun chai-insert-comment (&optional start end)
  "Insert a CHAI_COMMENT block.
If START and END are provided, wrap that range in the block.
Otherwise, wrap the active region or insert an empty block at point."
  (interactive)
  (let* ((range-p (or (and start end) (use-region-p)))
         (start (or start (if range-p (region-beginning) (point))))
         (end (or end (if range-p (region-end) (point))))
         (body (if range-p
                   (buffer-substring-no-properties start end)
                 ""))
         (empty-p (string-empty-p body)))
    (when range-p
      (delete-region start end))
    (goto-char start)
    (insert (if empty-p
                "#+BEGIN_CHAI_COMMENT\n#+END_CHAI_COMMENT\n"
              (format "#+BEGIN_CHAI_COMMENT\n%s\n#+END_CHAI_COMMENT\n" body)))
    (chai--after-org-structure-change)
    (chai-marks-note-buffer)
    (forward-line -1)
    (when empty-p
      (end-of-line))))

;;;###autoload
(defun chai-add-comment (text)
  "Prompt for TEXT and insert it as a CHAI_COMMENT block at point."
  (interactive "sComment: ")
  (when (string-empty-p (string-trim text))
    (user-error "Comment cannot be empty"))
  (insert (format "#+BEGIN_CHAI_COMMENT\n%s\n#+END_CHAI_COMMENT\n" text))
  (chai--after-org-structure-change)
  (chai-marks-note-buffer))

(defun chai--current-highlight-type ()
  "Return the Chai highlight type at point, or nil."
  (plist-get (chai--highlight-entry-at-point) :type))

(defvar chai-context-panel-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'chai-context-panel-visit)
    (define-key map [mouse-1] #'chai-context-panel-visit)
    (define-key map (kbd "n") #'chai-context-panel-next)
    (define-key map (kbd "p") #'chai-context-panel-previous)
    (define-key map (kbd "q") #'chai-context-panel-toggle)
    map)
  "Keymap of the Chai context panel.")

(define-derived-mode chai-context-panel-mode special-mode "Chai Context"
  "The highlights and comments of one book, each a way back to its place.
\\{chai-context-panel-mode-map}"
  (setq-local truncate-lines nil)
  ;; Wrap at words, Chinese included, and without arrows in the fringe: a
  ;; wrapped entry continues under its own text, see `wrap-prefix' below.
  (setq-local word-wrap t)
  (setq-local word-wrap-by-category t)
  (setq-local fringe-indicator-alist
              (cons '(continuation nil nil) fringe-indicator-alist))
  (setq-local cursor-type nil))

(defun chai--context-panel-marks (buffer)
  "Return the marks the panel shows for BUFFER.
A Library book's come from the table of marks; any other Org buffer is
parsed as it is."
  (with-current-buffer buffer
    (if-let* ((id (chai-marks--book-id buffer-file-name)))
        (plist-get (chai-marks-book id) :marks)
      (chai-marks--from-entries (chai--collect-entries)))))

(defun chai--context-panel-groups (marks)
  "Return MARKS as ((TYPE . MARKS) ...): highlight types first, comments last.
Types follow `chai-highlight-types'; a type it lacks comes after them."
  (let* ((highlights (cl-remove-if-not
                      (lambda (mark) (eq (plist-get mark :kind) 'highlight))
                      marks))
         (comments (cl-remove-if-not
                    (lambda (mark) (eq (plist-get mark :kind) 'comment))
                    marks))
         (types (append (mapcar #'car chai-highlight-types)
                        (cl-remove-if
                         (lambda (type) (assoc type chai-highlight-types))
                         (delete-dups
                          (mapcar (lambda (mark) (plist-get mark :type))
                                  highlights)))))
         groups)
    (dolist (type types)
      (when-let* ((members (cl-remove-if-not
                            (lambda (mark) (equal (plist-get mark :type) type))
                            highlights)))
        (push (cons type members) groups)))
    (when comments
      (push (cons 'comment comments) groups))
    (nreverse groups)))

(defun chai--render-context-panel (marks current-type source &optional title)
  "Draw MARKS of the book SOURCE in the context panel and return the panel.
SOURCE is the book's buffer, or its file name when it is not open.
CURRENT-TYPE, the type at point in SOURCE, has its group header stand out.
TITLE, when given, heads the panel: the book is not beside it to say
which one this is.  It is drawn in the text, since a side window's mode
line is often hidden.  The book not being beside it either to show where
a mark sits, the marks are then laid out under the book's headings, in
the book's order, instead of by type.
Each entry carries its position in SOURCE, so it leads back there."
  (let ((buf (get-buffer-create chai--context-panel-buf-name))
        (drawn (list source marks current-type title)))
    (with-current-buffer buf
      (unless (derived-mode-p 'chai-context-panel-mode)
        (chai-context-panel-mode))
      (let ((same-book (equal source chai--context-panel-source-buf)))
        (setq chai--context-panel-source-buf source)
        ;; Redrawing what is already there would only reset the panel's scroll.
        (unless (equal drawn chai--context-panel-drawn)
          (setq chai--context-panel-drawn drawn)
          (let ((inhibit-read-only t)
                (line (if same-book (line-number-at-pos) 1)))
            (erase-buffer)
            (when (and title (not (string-empty-p title)))
              (insert (propertize (concat " " title) 'face '(:weight bold :height 1.1))
                      "\n\n"))
            (if title
                (chai--context-panel-insert-by-heading marks)
              (dolist (group (chai--context-panel-groups marks))
                (let* ((type (car group))
                       (comment-p (eq type 'comment))
                       (face (if comment-p
                                 'font-lock-comment-face
                               (or (cdr (assoc type chai-highlight-types)) 'default))))
                  (insert (propertize (format " %s (%d)\n"
                                              (if comment-p "COMMENT" (upcase type))
                                              (length (cdr group)))
                                      'face (if (equal type current-type)
                                                `(:inherit ,face :inverse-video t :weight bold)
                                              `(:inherit ,face :weight bold))))
                  (dolist (mark (cdr group))
                    (chai--context-panel-insert-mark mark face))
                  (insert "\n"))))
            (goto-char (point-min))
            (forward-line (1- line))))))
    buf))

(defun chai--context-panel-mark-face (mark)
  "Return the face MARK is drawn with: its highlight type's, or a comment's."
  (if (eq (plist-get mark :kind) 'comment)
      'font-lock-comment-face
    (or (cdr (assoc (plist-get mark :type) chai-highlight-types)) 'default)))

(defun chai--context-panel-insert-mark (mark face)
  "Insert MARK in FACE, with its line, its note, and the way back to it."
  (let ((start (point))
        (note (plist-get mark :note)))
    (insert (propertize (format "  L%-4d " (or (plist-get mark :line) 0))
                        'face 'shadow))
    (insert (propertize (or (plist-get mark :preview) "")
                        'face `(:inherit ,face))
            "\n")
    (when (and note (not (string-empty-p note)))
      (insert (propertize (format "        %s\n" note)
                          'face '(:inherit shadow :slant italic))))
    (add-text-properties
     start (point)
     ;; A value of its own: neighbours sharing one `eq' value light up
     ;; together under the mouse, as one region.
     (list 'wrap-prefix "        "
           'chai-mark-pos (plist-get mark :beg)
           'mouse-face (list 'highlight)
           'help-echo "RET or click: go to it in the book"))
    (when chai-context-panel-entry-gap
      (insert (propertize "\n" 'face `(:height ,chai-context-panel-entry-gap))))))

(defun chai--context-panel-insert-by-heading (marks)
  "Insert MARKS in the book's order under the headings that hold them.
Only the part of a heading path that changed from the mark before is
written, indented by its level, so the panel reads like the book's
contents with the marks filled in."
  (let (previous started)
    (dolist (mark (sort (copy-sequence marks)
                        (lambda (a b) (< (or (plist-get a :beg) 0)
                                         (or (plist-get b :beg) 0)))))
      (let* ((path (plist-get mark :outline))
             (differ (cl-mismatch previous path :test #'equal)))
        (when differ
          ;; Back under a heading after its subheadings: name it again, or
          ;; the mark would read as the last subheading's.
          (let ((from (if (and path (>= differ (length path)))
                          (1- (length path))
                        differ)))
            (when (and (= from 0) path started)
              (insert "\n"))
            (cl-loop for depth from from below (length path)
                     do (insert (propertize
                                 (format " %s%s\n"
                                         (make-string (* 2 depth) ?\s)
                                         (nth depth path))
                                 'face (if (= depth 0)
                                           '(:weight bold :height 1.05)
                                         'bold))))))
        (setq previous path
              started t)
        (chai--context-panel-insert-mark mark (chai--context-panel-mark-face mark))))))

(defun chai-context-panel-visit (&optional event)
  "Go to the highlight or comment on this line of the panel, in its book.
EVENT is the click, when there was one."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (let ((pos (get-text-property (point) 'chai-mark-pos))
        (source chai--context-panel-source-buf))
    (unless pos
      (user-error "No highlight or comment on this line"))
    (when (stringp source)
      (unless (file-exists-p source)
        (user-error "The book this panel showed is gone: %s" source))
      (setq source (find-file-noselect source))
      (setq chai--context-panel-source-buf source))
    (unless (buffer-live-p source)
      (user-error "The book this panel showed is no longer open"))
    (select-window (or (get-buffer-window source) (display-buffer source)))
    (goto-char (min pos (point-max)))
    (when (derived-mode-p 'org-mode)
      (org-reveal))
    (recenter)))

(defun chai-context-panel-next ()
  "Move to the next highlight or comment in the panel."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'chai-mark-pos)
      (setq pos (next-single-property-change pos 'chai-mark-pos)))
    (when (and pos (not (get-text-property pos 'chai-mark-pos)))
      (setq pos (next-single-property-change pos 'chai-mark-pos)))
    (if pos (goto-char pos) (message "No more entries"))))

(defun chai-context-panel-previous ()
  "Move to the previous highlight or comment in the panel."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'chai-mark-pos)
      (setq pos (previous-single-property-change (1+ pos) 'chai-mark-pos)))
    (setq pos (and pos (> pos (point-min))
                   (previous-single-property-change pos 'chai-mark-pos)))
    (when (and pos (not (get-text-property pos 'chai-mark-pos)))
      (setq pos (previous-single-property-change pos 'chai-mark-pos)))
    (if pos (goto-char pos) (message "No earlier entries"))))

(defun chai--update-context-panel ()
  "Redraw the context panel from the book it reflects, when it is shown."
  (when (and chai--context-panel-source-buf
             (buffer-live-p chai--context-panel-source-buf)
             (get-buffer-window chai--context-panel-buf-name t))
    (let ((source chai--context-panel-source-buf))
      (chai--render-context-panel
       (chai--context-panel-marks source)
       (with-current-buffer source (chai--current-highlight-type))
       source))))

(defun chai--schedule-context-update ()
  "Debounced trigger for context panel update."
  (when chai--context-panel-timer
    (cancel-timer chai--context-panel-timer))
  (setq chai--context-panel-timer
        (run-with-idle-timer 0.3 nil #'chai--update-context-panel)))

;;;###autoload
(defun chai-context-panel-toggle ()
  "Show or hide the highlights and comments of this book beside it.
In the panel, RET or a click goes to an entry in the book, and \\`n' and
\\`p' move between entries."
  (interactive)
  (let ((panel-win (get-buffer-window chai--context-panel-buf-name)))
    (cond
     (panel-win
      (let ((source (buffer-local-value 'chai--context-panel-source-buf
                                        (window-buffer panel-win))))
        (chai--book-list-close)
        (delete-window panel-win)
        (when (buffer-live-p source)
          (with-current-buffer source
            (remove-hook 'post-command-hook #'chai--schedule-context-update t)))))
     (t
      (setq chai--context-panel-source-buf (current-buffer))
      ;; Following an open book, the panel is about that book alone.
      (chai--book-list-close)
      (let* ((source (current-buffer))
             (buf (chai--render-context-panel
                   (chai--context-panel-marks source)
                   (chai--current-highlight-type)
                   source))
             (win (display-buffer-in-side-window
                   buf `((side . right) (window-width . ,chai-context-panel-width)
                         (slot . 0)))))
        (with-selected-window win
          (setq-local mode-line-format
                      (list (propertize " Chai Context" 'face '(:weight bold))))
          (setq-local header-line-format nil)))
      (add-hook 'post-command-hook #'chai--schedule-context-update nil t)))))

;;;###autoload
(defun chai-show-book-marks (file)
  "Show the highlights and comments of the book in FILE without opening it.
In the Library table the book is the one at point; elsewhere it is asked
for.  The marks come from the table of marks; a click on one opens the
book there.  Below the panel the books that hold marks are listed; one
of them shows its marks in the panel instead."
  (interactive
   (list (if-let* (((derived-mode-p 'chai-library-mode))
                   (book (chai-library-get-book-at-point)))
             (chai-book-file-path book)
           (chai--read-book-file))))
  (chai--show-book-marks file (chai--marked-book-files)))

(defun chai--show-book-marks (file books)
  "Show the marks of the book in FILE, and BOOKS, file names, listed below.
Return the panel's window."
  (let* ((id (or (chai-marks--book-id file)
                 (user-error "Not a book of the Chai Library: %s" file)))
         (record (chai-marks-book id file))
         (marks (plist-get record :marks))
         (open (find-buffer-visiting file))
         (old (when-let* ((panel (get-buffer chai--context-panel-buf-name)))
                (buffer-local-value 'chai--context-panel-source-buf panel))))
    (unless marks
      (user-error "%s has no highlights or comments" (plist-get record :title)))
    ;; A book whose panel followed it would draw itself over this one.
    (when (buffer-live-p old)
      (with-current-buffer old
        (remove-hook 'post-command-hook #'chai--schedule-context-update t)))
    (let* ((buf (chai--render-context-panel marks nil (or open (expand-file-name file))
                                            (plist-get record :title)))
           (win (display-buffer-in-side-window
                 buf `((side . right) (window-width . ,chai-context-panel-width)
                       (slot . 0))))
           (name (file-name-nondirectory file))
           (list-win (display-buffer-in-side-window
                      (chai--render-book-list
                       (if (member name books) books (cons name books))
                       name)
                      `((side . right) (slot . 1)
                        (window-height . ,chai-context-books-height)))))
      (with-selected-window win
        (setq-local mode-line-format
                    (list (propertize " Chai Context" 'face '(:weight bold))))
        (setq-local header-line-format nil))
      (with-selected-window list-win
        (setq-local mode-line-format
                    (list (propertize " Marked books" 'face '(:weight bold))))
        (setq-local header-line-format nil))
      win)))

;;; Context Panel - the books that hold marks

(defvar chai--book-list-buf-name "*chai-books*"
  "Buffer name for the list of the books that hold marks.")

(defvar-local chai--book-list-files nil
  "In the list, the file names it shows, kept to switch without asking again.")

(defvar chai-book-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'chai-book-list-show)
    (define-key map [mouse-1] #'chai-book-list-show)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "q") #'chai-context-panel-toggle)
    map)
  "Keymap of the list of marked books.")

(define-derived-mode chai-book-list-mode special-mode "Chai Books"
  "The books that hold marks; one of them shows its marks in the panel above.
\\{chai-book-list-mode-map}"
  (setq-local truncate-lines t))

(defun chai--render-book-list (files current)
  "List FILES, Library file names, with CURRENT marked; return the buffer."
  (require 'chai-library)
  (let ((buf (get-buffer-create chai--book-list-buf-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'chai-book-list-mode)
        (chai-book-list-mode))
      ;; One book a line: `global-visual-line-mode', turned on after the
      ;; mode's body ran, would wrap a long title over many.
      (when (bound-and-true-p visual-line-mode)
        (visual-line-mode -1))
      (setq truncate-lines t)
      (setq chai--book-list-files files)
      (let ((inhibit-read-only t)
            here)
        (erase-buffer)
        (dolist (name files)
          ;; The title the book gives itself, when its marks were read;
          ;; else the file name's, whose spaces became hyphens.
          (let* ((parsed (chai-library--parse-managed-filename name))
                 (record (gethash (car parsed) (chai-marks--table)))
                 (unhyphen (lambda (text)
                             (and text (replace-regexp-in-string "-" " " text))))
                 (author (funcall unhyphen (nth 1 parsed)))
                 (title (let ((recorded (plist-get record :title)))
                          ;; A recorded title taken from the file name
                          ;; still has its hyphens.
                          (if (and recorded (not (equal recorded (nth 2 parsed))))
                              recorded
                            (or (funcall unhyphen (nth 2 parsed))
                                (file-name-base name)))))
                 (current-p (equal name current)))
            (when current-p (setq here (point)))
            (insert (propertize
                     (concat (if current-p " ▶ " "   ")
                             title
                             (if (and author (not (string-empty-p author)))
                                 (propertize (concat "  " author) 'face 'shadow)
                               "")
                             "\n")
                     'chai-book-file (expand-file-name name chai-library-directory)
                     'face (and current-p 'bold)
                     ;; See `chai--context-panel-insert-mark'.
                     'mouse-face (list 'highlight)
                     'help-echo "RET or click: show this book's marks"))))
        (goto-char (or here (point-min)))
        (when-let* ((win (get-buffer-window buf t)))
          (set-window-point win (point)))))
    buf))

(defun chai-book-list-show (&optional event)
  "Show in the panel the marks of the book on this line.
EVENT is the click, when there was one."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-end event)))
  (let ((file (or (get-text-property (line-beginning-position) 'chai-book-file)
                  (user-error "No book on this line"))))
    (chai--show-book-marks file chai--book-list-files)))

(defun chai--book-list-close ()
  "Close the list of marked books, when it is shown."
  (when-let* ((win (get-buffer-window chai--book-list-buf-name t)))
    (delete-window win)))

(declare-function chai-index-marked-files "chai-index")

(defun chai--marked-book-files ()
  "Return the file names of the Library books holding a highlight or comment.
Two sources answer: the search index knows the books marked before the
table of marks existed, the table knows what changed since the index was
built.  A book the table has read as its file stands overrides the index.
Books are matched by file.  A file the index knows under a name it no
longer has (a status change renames it) is found by its ID, but only when
no other book shares that ID: books imported in one batch can."
  (let ((by-id (make-hash-table :test 'equal))
        (marked (make-hash-table :test 'equal))
        files)
    (dolist (name (directory-files chai-library-directory nil "\\.org\\'"))
      (when-let* ((id (chai-marks--book-id
                       (expand-file-name name chai-library-directory))))
        (push name (gethash id by-id))))
    (cl-flet ((name-of (path)
                (let ((path (expand-file-name path)))
                  (when (chai-marks--book-id path)
                    (if (file-exists-p path)
                        (file-name-nondirectory path)
                      (let ((same (gethash (chai--export-source-id path) by-id)))
                        (and same (null (cdr same)) (car same))))))))
      (when (require 'chai-index nil t)
        (dolist (path (chai-index-marked-files))
          (when-let* ((name (name-of path)))
            (puthash name t marked))))
      (maphash (lambda (_id record)
                 (when-let* ((file (plist-get record :file))
                             ((file-exists-p file))
                             (name (name-of file)))
                   (cond ((plist-get record :marks) (puthash name t marked))
                         ((chai-marks--current-p record) (remhash name marked)))))
               (chai-marks--table)))
    (maphash (lambda (name _) (push name files)) marked)
    ;; IDs are timestamps, so the most recently added books come first.
    (sort files #'string>)))

(defun chai--read-book-file ()
  "Ask for a book of the Library that holds marks and return its path."
  (let ((files (chai--marked-book-files)))
    (unless files
      (user-error "No book in %s has highlights or comments yet"
                  chai-library-directory))
    (let ((completion-ignore-case t))
      (expand-file-name (completing-read "Show marks of book: " files nil t)
                        chai-library-directory))))

;;; Export - Highlights

(defun chai--export-source-id (file-path)
  "Return the Chai Library ID encoded in FILE-PATH, or nil."
  (when (and file-path
             (string-match
              "\\`\\([0-9]\\{14\\}\\|[0-9]\\{8\\}T[0-9]\\{6\\}\\)__"
              (file-name-nondirectory file-path)))
    (match-string 1 (file-name-nondirectory file-path))))

(defun chai--export-make-file-links (file-path lnum text)
  "Return a list with the line link for FILE-PATH and LNUM.
TEXT is accepted for compatibility with older callers."
  (ignore text)
  (let ((id (chai--export-source-id file-path)))
    (list (when (and file-path lnum)
            (if id
                (format "[[chai:%s::%d][L%d]]" id lnum lnum)
              (format "[[file:%s::%d][L%d]]" file-path lnum lnum))))))

(defun chai--export-heading-path (position)
  "Return the source heading path at POSITION, outermost first.
Each heading records its source position, original level and title.
The caller must widen the buffer to include ancestors outside the scope."
  (save-excursion
    (goto-char position)
    (unless (org-before-first-heading-p)
      (org-back-to-heading t)
      (let (path)
        (while
            (progn
              (push (list :beg (point)
                          :level (org-outline-level)
                          :title (org-get-heading t t t t))
                    path)
              (org-up-heading-safe)))
        path))))

(defun chai--collect-items ()
  "Collect Chai items in source order with their export heading paths.
Collect before widening so scope only selects notes, not their ancestors."
  (let ((items (chai--collect-entries)))
    (save-restriction
      (widen)
      (dolist (item items)
        (plist-put item :heading-path
                   (chai--export-heading-path (plist-get item :beg)))
        (plist-put item :line
                   (line-number-at-pos (or (plist-get item :contents-beg)
                                           (plist-get item :beg))))))
    items))

(defun chai--collect-items-in-scope (scope &optional beg end)
  "Collect Chai items for SCOPE.
SCOPE is one of: \\='buffer\\=, \\='region\\=, or \\='subtree\\=.
For \\='region\\=, BEG and END override the active region."
  (pcase scope
    ('region
     (if (or (and beg end) (use-region-p))
         (save-restriction
           (narrow-to-region (or beg (region-beginning)) (or end (region-end)))
           (chai--collect-items))
       (user-error "No region selected")))
    ('subtree
     (unless (eq major-mode 'org-mode)
       (user-error "Not in an Org buffer"))
     (save-restriction
       (org-narrow-to-subtree)
       (chai--collect-items)))
    (_
     (chai--collect-items))))

(defun chai--export-render-source (file-path line &optional text)
  "Return the source line link for FILE-PATH and LINE.
TEXT is accepted for compatibility with older callers."
  (ignore text)
  (if file-path
      (string-join (delq nil (chai--export-make-file-links file-path line nil)) " ")
    ""))

(defun chai--export-one-line-title (text)
  "Collapse TEXT to one line for an Org headline."
  (let* ((one-line (replace-regexp-in-string "[\n\r\t]+" " " (or text "")))
         (spaced (replace-regexp-in-string "  +" " " one-line)))
    (string-trim spaced)))

(defun chai--export-render-property-drawer (file-path line)
  "Return the single source property drawer for FILE-PATH and LINE."
  (concat ":PROPERTIES:\n"
          ":SOURCE: " (chai--export-render-source file-path line) "\n"
          ":END:"))

(defun chai--export-render-entry (item file-path &optional level)
  "Render normalized ITEM as an Org entry at LEVEL (default one)."
  (let* ((kind (plist-get item :kind))
         (text (or (plist-get item :text) ""))
         (type (if (eq kind 'comment)
                   "COMMENT"
                 (upcase (or (plist-get item :type) ""))))
         (title (chai--export-one-line-title text))
         (entry (concat (format "%s [%s]%s"
                               (make-string (or level 1) ?*)
                               type
                               (if (string-empty-p title)
                                   ""
                                 (concat " " title)))
                       "\n"
                       (chai--export-render-property-drawer
                        file-path (plist-get item :line))))
         (body '()))
    (unless (string-empty-p text)
      (when (string-match-p "\n" text)
        (push text body))
      (when-let* ((note (plist-get item :note)))
        (unless (string-empty-p note)
          (push note body))))
    (unless (and (string-empty-p text)
                 (eq kind 'comment))
      (if body
          (concat entry "\n\n" (string-join (nreverse body) "\n\n"))
        entry))))

(defun chai--export-items-as-org (items &optional file-path depth)
  "Render normalized ITEMS beneath their original source heading paths.
Only ancestors of rendered notes are included, once per source position.
Each note owns its source link in a properties drawer.  DEPTH, when
non-nil, demotes every rendered heading by that many levels."
  (let ((seen (make-hash-table :test #'eql))
        (depth (or depth 0))
        entries)
    (dolist (item items)
      (let* ((path (plist-get item :heading-path))
             (parent (car (last path)))
             (level (+ depth (if parent (1+ (plist-get parent :level)) 1)))
             (entry (chai--export-render-entry item file-path level)))
        (when entry
          (dolist (heading path)
            (unless (gethash (plist-get heading :beg) seen)
              (puthash (plist-get heading :beg) t seen)
              (push (concat (make-string (+ depth (plist-get heading :level)) ?*)
                            " " (plist-get heading :title))
                    entries)))
          (push entry entries))))
    (if entries
        (concat (string-join (nreverse entries) "\n\n") "\n")
      "")))

(defun chai--export-items-as-text (items &optional file-path)
  "Render ITEMS into plain text.
ITEMS is a list of plists representing highlights and comments.  FILE-PATH is
included as context when available."
  (let ((lines '()))
    (dolist (item items)
      (pcase (plist-get item :kind)
        ('highlight
         (let ((note (plist-get item :note))
               (text (plist-get item :text)))
           (push (format "- %s" (or text "")) lines)
           (when (and note (not (string-empty-p note)))
             (push (format "-- %s" note) lines))))
        ('comment
         (let ((text (plist-get item :text)))
           (unless (string-empty-p text)
             (push (format "[Comment] %s" text) lines))))
        (_ nil)))
    (when (and file-path (not (string-empty-p file-path)))
      (when lines (push "" lines))
      (push file-path lines))
    (string-join (nreverse lines) "\n")))

;;;###autoload
(defun chai-export-highlights-copy (&optional scope)
  "Copy highlights and comments to the kill ring as plain text.
Scope selection precedence:
- Active region exports the region.
- With prefix arg, exports the current subtree.
- Otherwise exports the whole buffer."
  (interactive
   (list (cond
          ((use-region-p) 'region)
          (current-prefix-arg 'subtree)
          (t 'buffer))))
  (let* ((items (chai--collect-items-in-scope scope))
         (file-path (buffer-file-name))
         (out (chai--export-items-as-text items file-path)))
    (kill-new out)
    (message "Copied %d item(s) as text." (length items))))

;;;###autoload
(defun chai-export-highlights-copy-org (&optional scope)
  "Copy highlights and comments to the kill ring as clean Org.
Scope selection precedence:
- Active region exports the region.
- With prefix arg, exports the current subtree.
- Otherwise exports the whole buffer."
  (interactive
   (list (cond
          ((use-region-p) 'region)
          (current-prefix-arg 'subtree)
          (t 'buffer))))
  (let* ((items (chai--collect-items-in-scope scope))
         (file-path (buffer-file-name))
         (out (chai--export-items-as-org items file-path)))
    (kill-new out)
    (message "Copied %d item(s) as Org." (length items))))

;;;###autoload
(defun chai-export-heading (&optional scope)
  "Open the current Chai export in an editable Org heading buffer.
SCOPE selection mirrors `chai-export-highlights-copy-org'.  The buffer is
never a file: copy what you need into your own notes."
  (interactive
   (list (cond
          ((use-region-p) 'region)
          (current-prefix-arg 'subtree)
          (t 'buffer))))
  (let* ((source-file (buffer-file-name))
         (items (chai--collect-items-in-scope scope))
         (out (chai--export-items-as-org items source-file))
         (buf (get-buffer-create "*Chai Heading Export*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (when (and (buffer-modified-p)
                   (not (y-or-n-p "Heading export has unsaved edits; replace it? ")))
          (user-error "Heading export update cancelled"))
        (erase-buffer)
        (insert out)
        (org-mode)
        (org-set-regexps-and-options)
        (set-buffer-modified-p t)))
    (pop-to-buffer buf)))

;;; Store and insert notes

(defun chai--stored-notes-title ()
  "Return the current document's title for stored notes.
Prefer #+TITLE, then the title part of a managed Library file name."
  (or (save-restriction
        (widen)
        (cadr (assoc "TITLE" (org-collect-keywords '("TITLE")))))
      (and buffer-file-name
           (require 'chai-library nil t)
           (nth 2 (chai-library--parse-managed-filename buffer-file-name)))
      (and buffer-file-name (file-name-base buffer-file-name))
      (buffer-name)))

(defun chai--stored-notes-source-link (file-path title)
  "Return a link to FILE-PATH described by TITLE, or nil."
  (let ((id (chai--export-source-id file-path)))
    (cond
     (id (format "[[chai:%s][%s]]" id title))
     (file-path (format "[[file:%s][%s]]" file-path title)))))

(defun chai--stored-notes-as-org (items title file-path)
  "Render ITEMS as one Org subtree headed by TITLE.
The source chapter tree sits one level below the title heading, so the
result is always a valid subtree for `org-paste-subtree'."
  (let ((link (chai--stored-notes-source-link file-path title)))
    (concat "* " (chai--export-one-line-title title) "\n"
            (when link
              (concat ":PROPERTIES:\n:SOURCE: " link "\n:END:\n"))
            "\n"
            (chai--export-items-as-org items file-path 1))))

(defun chai--stored-notes-label (entry)
  "Return the completion label for stored ENTRY."
  (format "%s  (%d item(s), %s, %s)"
          (plist-get entry :title)
          (plist-get entry :count)
          (plist-get entry :scope)
          (format-time-string "%H:%M:%S" (plist-get entry :time))))

;;;###autoload
(defun chai-store-notes (&optional scope beg end)
  "Store this document's highlights and comments for later insertion.
Unlike the copy commands, this does not touch the kill ring; insert the
stored notes anywhere with `chai-insert-stored-notes'.  Storing a whole
buffer replaces earlier stored notes from the same source.
Scope selection precedence:
- Active region stores the region.
- With prefix arg, stores the current subtree.
- Otherwise stores the whole buffer.
BEG and END give the region explicitly, e.g. from a context menu."
  (interactive
   (list (cond
          ((use-region-p) 'region)
          (current-prefix-arg 'subtree)
          (t 'buffer))))
  (let* ((scope (or scope 'buffer))
         (items (chai--collect-items-in-scope scope beg end))
         (file-path (buffer-file-name))
         (source (or file-path (buffer-name)))
         (title (chai--stored-notes-title)))
    (unless items
      (user-error "No Chai highlights or comments to store"))
    (let ((entry (list :title title
                       :source source
                       :file file-path
                       :scope scope
                       :count (length items)
                       :time (current-time)
                       :text (substring-no-properties
                              (chai--stored-notes-as-org items title file-path)))))
      (setq chai-stored-notes
            (cons entry
                  (cl-remove-if
                   (lambda (old)
                     (and (equal (plist-get old :source) source)
                          (or (eq scope 'buffer)
                              (equal (plist-get old :text)
                                     (plist-get entry :text)))))
                   chai-stored-notes)))
      (message "Stored %d item(s) from %s; insert with M-x chai-insert-stored-notes"
               (length items) title))))

(defun chai--read-stored-notes ()
  "Return a stored notes entry, prompting only when there are several."
  (unless chai-stored-notes
    (user-error "No stored Chai notes; run M-x chai-store-notes in a document first"))
  (if (null (cdr chai-stored-notes))
      (car chai-stored-notes)
    (let* ((choices (mapcar (lambda (entry)
                              (cons (chai--stored-notes-label entry) entry))
                            chai-stored-notes))
           (choice (completing-read "Insert stored notes: " choices nil t
                                    nil nil (caar choices))))
      (cdr (assoc choice choices)))))

;;;###autoload
(defun chai--paste-stored-notes (text &optional sibling)
  "Paste TEXT as the last child of the heading at point.
With SIBLING, paste it at the heading's own level after its subtree.
Before the first heading, paste it as a top-level heading there."
  (let ((level
         (if (org-before-first-heading-p)
             (progn
               (goto-char (or (save-excursion (outline-next-heading))
                              (point-max)))
               1)
           (org-back-to-heading t)
           (prog1 (+ (org-current-level) (if sibling 0 1))
             (org-end-of-subtree t t)))))
    (unless (bolp)
      (insert "\n"))
    (org-paste-subtree level text)))

;;;###autoload
(defun chai-insert-stored-notes (entry &optional sibling)
  "Insert stored notes ENTRY as a subtree of the heading at point.
With one stored entry it is inserted directly; otherwise choose one.
The notes become the last child of the heading at point, or a
top-level heading when point is before the first heading.  With a
prefix argument (SIBLING), they follow the heading's subtree at the
same level instead.  The entry is removed once inserted unless
`chai-stored-notes-keep-after-insertion' is non-nil."
  (interactive
   (progn
     (unless (derived-mode-p 'org-mode)
       (user-error "Stored Chai notes can only be inserted into an Org buffer"))
     (list (chai--read-stored-notes) current-prefix-arg)))
  (chai--paste-stored-notes (plist-get entry :text) sibling)
  (unless chai-stored-notes-keep-after-insertion
    (setq chai-stored-notes (delq entry chai-stored-notes)))
  (message "Inserted %d item(s) from %s"
           (plist-get entry :count) (plist-get entry :title)))

;;; Chirp Capture

(defun chai--chirp-entry-value (entry key)
  "Return ENTRY's string value at KEY without text properties, or nil."
  (let ((value (plist-get entry key)))
    (when (and (stringp value) (not (string-empty-p (string-trim value))))
      (substring-no-properties value))))

(defun chai--capture-title (text)
  "Return a short, one-line title derived from captured TEXT."
  (truncate-string-to-width
   (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim text))
   80 nil nil "…"))

(defun chai--capture-quote-text (text)
  "Return TEXT safe to place inside a standard Org QUOTE block."
  (let ((case-fold-search t))
    (replace-regexp-in-string
     (rx line-start "#+END_QUOTE" word-end) ",#+END_QUOTE" text)))

(defun chai--chirp-entry-as-org (entry capture-id title)
  "Render Chirp ENTRY as a normal Org document with CAPTURE-ID and TITLE."
  (let* ((text (or (chai--chirp-entry-value entry :raw-text)
                   (chai--chirp-entry-value entry :text)))
         (tweet-id (chai--chirp-entry-value entry :id))
         (url (chai--chirp-entry-value entry :url))
         (handle (or (chai--chirp-entry-value entry :author-handle) "unknown"))
         (author (or (chai--chirp-entry-value entry :author-name) handle))
         (created-at (or (chai--chirp-entry-value entry :created-at) "unknown")))
    (unless text
      (user-error "Chirp entry has no text to capture"))
    (unless tweet-id
      (user-error "Chirp entry has no tweet ID"))
    (unless url
      (user-error "Chirp entry has no source URL"))
    (format (concat "#+TITLE: %s\n"
                    "#+AUTHOR: %s\n"
                    "#+FILETAGS: :chirp:\n"
                    "#+DATE: %s\n\n"
                    "* %s\n"
                    ":PROPERTIES:\n"
                    ":ID: %s\n"
                    ":CHIRP_ID: %s\n"
                    ":CHIRP_URL: %s\n"
                    ":CHIRP_CREATED_AT: %s\n"
                    ":END:\n\n"
                    "#+BEGIN_QUOTE\n%s\n#+END_QUOTE\n\n"
                    "Source: %s\n")
            title author created-at title capture-id tweet-id url created-at
            (chai--capture-quote-text text)
            (org-link-make-string url (format "@%s · %s" handle created-at)))))

;;;###autoload
(defun chai-capture-chirp-entry ()
  "Save the Chirp tweet at point as a normal Chai Library Org file."
  (interactive)
  (unless (derived-mode-p 'chirp-view-mode)
    (user-error "Chai capture is only available in a Chirp timeline"))
  (unless (fboundp 'chirp-entry-at-point)
    (user-error "Chirp is not loaded"))
  (let ((entry (chirp-entry-at-point)))
    (unless (eq (plist-get entry :kind) 'tweet)
      (user-error "No Chirp tweet at point"))
    (require 'chai-library)
    (let* ((capture-id (chai-library--generate-id))
           (text (or (chai--chirp-entry-value entry :raw-text)
                     (chai--chirp-entry-value entry :text)))
           (tweet-id (chai--chirp-entry-value entry :id))
           (url (chai--chirp-entry-value entry :url))
           (handle (or (chai--chirp-entry-value entry :author-handle) "unknown")))
      (unless text
        (user-error "Chirp entry has no text to capture"))
      (unless tweet-id
        (user-error "Chirp entry has no tweet ID"))
      (unless url
        (user-error "Chirp entry has no source URL"))
      (let* ((title (string-trim
                     (read-string "Chirp title: " (chai--capture-title text))))
             (book (chai-book-create :id capture-id
                                     :author handle
                                     :title title
                                     :keywords '("chirp")))
             (file (expand-file-name (chai-library--generate-filename book)
                                     chai-library-directory)))
        (when (string-empty-p title)
          (user-error "Chirp capture title cannot be empty"))
        (when (file-exists-p file)
          (user-error "Chai capture already exists: %s" file))
        (make-directory chai-library-directory t)
        (with-temp-file file
          (insert (chai--chirp-entry-as-org entry capture-id title)))
        (find-file file)
        (message "Saved Chirp capture: %s" file)
        file))))

;;; Telega Capture

;;;###autoload
(defun chai-capture-telega-message ()
  "Save the Telega message at point as a normal Chai Library Org file."
  (interactive)
  (unless (derived-mode-p 'telega-chat-mode)
    (user-error "Chai capture is only available in a Telega chat"))
  (unless (and (fboundp 'telega-msg-for-interactive)
               (fboundp 'telega-msg-content-text)
               (fboundp 'telega-msg-sender)
               (fboundp 'telega-msg-sender-title)
               (fboundp 'telega-msg-sender-username)
               (fboundp 'telega-msg-chat)
               (fboundp 'telega-chat-title)
               (fboundp 'telega-tme-internal-link-to))
    (user-error "Telega is not loaded"))
  (let ((message (telega-msg-for-interactive)))
    (require 'chai-library)
    (let* ((text (when-let* ((value (telega-msg-content-text message)))
                   (let ((clean (string-trim (substring-no-properties value))))
                     (unless (string-empty-p clean) clean))))
           (message-id (plist-get message :id))
           (chat-id (plist-get message :chat_id))
           (sender (telega-msg-sender message))
           (author (if sender
                       (substring-no-properties (telega-msg-sender-title sender))
                     "unknown"))
           (username (and sender (telega-msg-sender-username sender)))
           (chat (telega-msg-chat message 'offline))
           (chat-title (if chat
                           (substring-no-properties (telega-chat-title chat nil t))
                         "unknown"))
           (timestamp (plist-get message :date))
           (created-at (if (numberp timestamp)
                           (format-time-string "%Y-%m-%d %H:%M"
                                               (seconds-to-time timestamp))
                         "unknown"))
           (source (condition-case nil
                       (telega-tme-internal-link-to message)
                     (error nil))))
      (unless text
        (user-error "Telega message has no text or caption to capture"))
      (unless (and (integerp message-id) (> message-id 0)
                   (integerp chat-id))
        (user-error "Telega message has no stable chat or message ID"))
      (unless source
        (user-error "Telega message has no source link"))
      (let* ((capture-id (chai-library--generate-id))
             (title (chai--capture-title text))
             (book (chai-book-create :id capture-id
                                     :author (or username author "unknown")
                                     :title (format "%s-%s-%s" title chat-id message-id)
                                     :keywords '("telega")))
             (file (expand-file-name (chai-library--generate-filename book)
                                     chai-library-directory)))
        (when (file-exists-p file)
          (user-error "Chai capture already exists: %s" file))
        (make-directory chai-library-directory t)
        (with-temp-file file
          (insert
           (format (concat "#+TITLE: %s\n"
                           "#+AUTHOR: %s\n"
                           "#+FILETAGS: :telega:\n"
                           "#+DATE: %s\n\n"
                           "* %s\n"
                           ":PROPERTIES:\n"
                           ":ID: %s\n"
                           ":TELEGA_CHAT_ID: %s\n"
                           ":TELEGA_MESSAGE_ID: %s\n"
                           ":TELEGA_CHAT: %s\n"
                           ":TELEGA_URL: %s\n"
                           ":TELEGA_CREATED_AT: %s\n"
                           ":END:\n\n"
                           "#+BEGIN_QUOTE\n%s\n#+END_QUOTE\n\n"
                           "Source: %s\n")
                   title author created-at title capture-id chat-id message-id
                   chat-title source created-at (chai--capture-quote-text text)
                   (org-link-make-string
                    source (format "%s · %s · %s" chat-title author created-at)))))
        (find-file file)
        (message "Saved Telega capture: %s" file)
        file))))

;;; EWW Capture

;;;###autoload
(defun chai-capture-eww-region ()
  "Save the active EWW page region as a normal Chai Library Org file."
  (interactive)
  (unless (derived-mode-p 'eww-mode)
    (user-error "Chai capture is only available in an EWW page"))
  (unless (use-region-p)
    (user-error "Select EWW content to capture"))
  (let* ((text (string-trim
                (buffer-substring-no-properties (region-beginning) (region-end))))
         (url (and (boundp 'eww-current-url) eww-current-url))
         (raw-title (and (boundp 'eww-current-title) eww-current-title))
         (page-title (if (and (stringp raw-title)
                              (not (string-empty-p (string-trim raw-title))))
                         (string-trim (substring-no-properties raw-title))
                       url)))
    (when (string-empty-p text)
      (user-error "Selected EWW content is empty"))
    (unless (and (stringp url) (not (string-empty-p (string-trim url))))
      (user-error "EWW page has no source URL"))
    (require 'chai-library)
    (let* ((capture-id (chai-library--generate-id))
           (created-at (format-time-string "%Y-%m-%d %H:%M"))
           (title (chai--capture-title text))
           (book (chai-book-create :id capture-id
                                   :author "web"
                                   :title page-title
                                   :keywords '("eww")))
           (file (expand-file-name (chai-library--generate-filename book)
                                   chai-library-directory)))
      (when (file-exists-p file)
        (user-error "Chai capture already exists: %s" file))
      (make-directory chai-library-directory t)
      (with-temp-file file
        (insert
         (format (concat "#+TITLE: %s\n"
                         "#+AUTHOR: web\n"
                         "#+FILETAGS: :eww:\n"
                         "#+DATE: %s\n\n"
                         "* %s\n"
                         ":PROPERTIES:\n"
                         ":ID: %s\n"
                         ":EWW_URL: %s\n"
                         ":EWW_TITLE: %s\n"
                         ":EWW_CAPTURED_AT: %s\n"
                         ":END:\n\n"
                         "#+BEGIN_QUOTE\n%s\n#+END_QUOTE\n\n"
                         "Source: %s\n")
                 page-title created-at title capture-id url page-title created-at
                 (chai--capture-quote-text text)
                 (org-link-make-string url page-title))))
      (find-file file)
      (message "Saved EWW capture: %s" file)
      file)))

;;; Generic Capture

;;;###autoload
(defun chai-capture ()
  "Save the current selection, or the current line, as a Chai Library Org file.

Works in any buffer.  File buffers record the file and line as source;
non-file buffers record the buffer name and major mode."
  (interactive)
  (let* ((region (use-region-p))
         (text (string-trim
                (if region
                    (buffer-substring-no-properties
                     (region-beginning) (region-end))
                  (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position)))))
         (file-name (buffer-file-name))
         (mode (symbol-name major-mode))
         (source (or file-name (buffer-name)))
         (line (line-number-at-pos (when region (region-beginning)))))
    (when (string-empty-p text)
      (user-error "Nothing to capture"))
    (require 'chai-library)
    (let* ((capture-id (chai-library--generate-id))
           (created-at (format-time-string "%Y-%m-%d %H:%M"))
           (title (chai--capture-title text))
           (kw (replace-regexp-in-string "-mode$" "" mode))
           (book (chai-book-create
                  :id capture-id
                  :author (file-name-nondirectory source)
                  :title title
                  :keywords (list "capture" kw)))
           (file (expand-file-name (chai-library--generate-filename book)
                                   chai-library-directory))
           (source-link (if file-name
                            (org-link-make-string
                             (format "file:%s::%d" file-name line)
                             (format "%s:%d" (abbreviate-file-name file-name) line))
                          (format "%s (%s)" source mode))))
      (when (file-exists-p file)
        (user-error "Chai capture already exists: %s" file))
      (make-directory chai-library-directory t)
      (with-temp-file file
        (insert (format (concat "#+TITLE: %s\n"
                                "#+AUTHOR: %s\n"
                                "#+FILETAGS: :capture:%s:\n"
                                "#+DATE: %s\n\n"
                                "* %s\n"
                                ":PROPERTIES:\n"
                                ":ID: %s\n"
                                ":CHAI_SOURCE: %s\n"
                                ":CHAI_SOURCE_LINE: %s\n"
                                ":CHAI_SOURCE_MODE: %s\n"
                                ":CHAI_CAPTURED_AT: %s\n"
                                ":END:\n\n"
                                "#+BEGIN_QUOTE\n%s\n#+END_QUOTE\n\n"
                                "Source: %s\n")
                        title (file-name-nondirectory source) kw created-at
                        title capture-id source (number-to-string line)
                        mode created-at
                        (chai--capture-quote-text text)
                        source-link)))
      (find-file file)
      (message "Saved Chai capture: %s" file)
      file)))

;;; Annotation display in ordinary Org buffers

(defun chai--org-buffer-render-annotations ()
  "Render Chai annotations and source block faces in the current Org buffer."
  (chai--render-annotations))

(defun chai--org-buffer-setup ()
  "Setup Chai features in the current Org buffer."
  (chai--org-buffer-render-annotations)
  ;; Typing moves the marks that follow, so a saved book is recorded again.
  (when (chai-marks--book-id buffer-file-name)
    (add-hook 'after-save-hook #'chai-marks-note-buffer nil t))
  (when (boundp 'context-menu-functions)
    (add-hook 'context-menu-functions #'chai-context-menu nil t)
    (chai--install-context-menu-keys)))

(add-hook 'org-mode-hook #'chai--org-buffer-setup)

(when (derived-mode-p 'org-mode)
  (chai--org-buffer-setup))

;;; Integration with Chai Library

(autoload 'chai-library-open "chai-library-table" "Open the Chai Library interface." t)
(autoload 'chai-library-open-book "chai-library" "Select a Chai Library filename and open it." t)
(autoload 'chai-library-import "chai-library" "Import external files into Chai Library." t)
(autoload 'chai-library-open-book-by-id "chai-library" "Open book by ID." t)

;;; Integration with Chai Search

;; Declared here rather than left to `;;;###autoload' cookies: those only take
;; effect when a package manager generates an autoloads file, and Chai documents
;; a plain `load-path' installation.  These forms keep the search commands
;; visible in `M-x' with no configuration, while the modules themselves load on
;; first use.

(autoload 'chai-index-rebuild "chai-index" "Bring the Chai search index up to date with the Library." t)
(autoload 'chai-index-update-file "chai-index" "Re-index one book in the Chai search index." t)
(autoload 'chai-index-status "chai-index" "Report what the Chai search index holds." t)
(autoload 'chai-index-reset "chai-index" "Delete the Chai search index." t)
(autoload 'chai-index-stop "chai-index" "Stop a running Chai index rebuild." t)
(autoload 'chai-search "chai-search" "Search the Chai Library and show the ranked passages." t)
(autoload 'chai-search-highlights "chai-search" "Search only the annotated passages of the Chai Library." t)
(autoload 'chai-search-query "chai-search" "Return ranked hits for a query across the indexed Chai Library.")
(autoload 'chai-ask "chai-ask" "Answer a question from the Chai Library, citing the passages used." t)
(autoload 'chai-context-for "chai-context" "Return numbered Library passages relevant to a query.")
(autoload 'chai-superchat-mode "chai-superchat" "Wire Chai into superchat." t)
(autoload 'chai-superchat-cowork "chai-superchat" "Answer this superchat conversation from the Chai Library." t)

;; The superchat integration registers hooks and a slash command when superchat
;; loads.  That registration cannot be an `autoload' form — nothing calls it —
;; and putting the `with-eval-after-load' inside `chai-superchat.el' would make
;; it dead code, since that file is only loaded when one of its commands runs.
;; So the form lives here, in the file every configuration requires.
(with-eval-after-load 'superchat
  (require 'chai-superchat nil t))
(autoload 'chai-ask-again "chai-ask" "Ask the last Chai question again." t)
(autoload 'chai-search-semantic "chai-search" "Search the Chai Library by meaning as well as wording." t)
(autoload 'chai-library-search "chai-search" "Search the whole Chai Library." t)
(autoload 'chai-library-search-book "chai-search" "Search only the book at point." t)
(autoload 'chai-index-auto-mode "chai-index" "Keep the Chai search index in step with the Library." t)
(autoload 'chai-vector-build "chai-vector" "Give the Chai Library semantic recall." t)
(autoload 'chai-vector-stop "chai-vector" "Stop a running Chai embedding run." t)
(autoload 'chai-vector-status "chai-vector" "Report how much of the Chai Library has semantic recall." t)

(provide 'chai)

;;; chai.el ends here
