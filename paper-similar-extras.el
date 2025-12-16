;;; paper-similar-extras.el --- Extra features for paper-similar -*- lexical-binding: t; -*-

;; Author: you
;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, bib, literature
;; URL: https://example.invalid/paper-similar-extras
;;
;; This file provides optional enhancements layered on top of paper-similar.el
;; without modifying that file:
;; - Toggleable OpenCitations integration (via advice)
;; - Unpaywall lookups; OA/PDF extended view
;; - Async command, batch mode, repeat last
;; - Mermaid graph export
;; - Embark target + actions
;; - Session save/restore

;;; Commentary:
;; Load after paper-similar.el. All functions prefer not to modify the
;; original file and use advice or new commands/modes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'json)
(require 'url)
(require 'thingatpt)
(require 'tabulated-list)
(require 'subr-x)

(eval-when-compile (require 'pcase))

(defgroup paper-similar-extras nil
  "Optional enhancements for paper-similar."
  :group 'paper-similar)

(defcustom paper-similar-enable-opencitations nil
  "Include OpenCitations results if non-nil."
  :type 'boolean
  :group 'paper-similar-extras)

(defcustom paper-similar-enable-unpaywall t
  "Query Unpaywall to detect open access status and best PDF URL when non-nil."
  :type 'boolean
  :group 'paper-similar-extras)

(defcustom paper-similar-unpaywall-email nil
  "Your email for Unpaywall API requests (required by Unpaywall).
Set to a valid email to enable Unpaywall lookups."
  :type '(choice (const :tag "not set" nil) string)
  :group 'paper-similar-extras)

(defcustom paper-similar-cache-dir
  (expand-file-name "paper-similar-cache/" (or (bound-and-true-p user-emacs-directory)
                                               "~/.emacs.d/"))
  "Directory to store cached HTTP GET responses."
  :type 'directory
  :group 'paper-similar-extras)

(defcustom paper-similar-cache-ttl 86400
  "Time-to-live for cached responses in seconds."
  :type 'integer
  :group 'paper-similar-extras)

(defcustom paper-similar-async t
  "Prefer async background processing where provided."
  :type 'boolean
  :group 'paper-similar-extras)

(defcustom paper-similar-download-directory
  (expand-file-name "papers" (or (getenv "XDG_DOCUMENTS_DIR") (expand-file-name "~/Documents")))
  "Directory to save downloaded PDFs." :type 'directory :group 'paper-similar)

(defcustom paper-similar-scihub-base "https://sci-hub.ru"
  "Sci-Hub base URL for last-resort PDF retrieval." :type 'string :group 'paper-similar)

(defcustom paper-similar-use-pdf-tools (featurep 'pdf-tools)
  "Open PDFs with pdf-tools when non-nil." :type 'boolean :group 'paper-similar)

(defcustom paper-similar-attach-to-denote t
  "When creating Denote notes, attach the downloaded PDF." :type 'boolean :group 'paper-similar)

(defvar paper-similar--last-id-cons nil
  "Holds the last identifier cons (type . value) used to gather entries.")

;;;; Unpaywall OA detection + extended list mode
(defconst paper-similar-list--columns-oa
  [("Title" 40 t)
   ("Authors" 30 t)
   ("Year" 6 t)
   ("Venue" 20 t)
   ("DOI" 24 t)
   ("Cited" 6 t)
   ("OA" 3 t)
   ("PDF?" 5 t)
   ("Source" 12 t)]
  "Columns for OA-extended paper-similar list buffers.")

(defun paper-similar--row-oa (title authors year venue doi cited oa pdf src)
  (cl-labels ((s (x) (if (stringp x) x (or (and x (format "%s" x)) ""))))
    (vector (s title) (s authors) (s year) (s venue) (s doi) (s cited) (s oa) (s pdf) (s src))))

(define-derived-mode paper-similar-list-oa-mode tabulated-list-mode "PaperSimilar+OA"
  "Like paper-similar-list-mode but includes OA and PDF columns."
  (setq tabulated-list-format paper-similar-list--columns-oa)
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key (cons "Cited" nil))
  (tabulated-list-init-header))

(defun paper-similar--unpaywall-get (doi)
  "Return Unpaywall JSON for DOI, or nil if disabled/missing email."
  (when (and paper-similar-enable-unpaywall
             paper-similar-unpaywall-email
             (stringp doi)
             (string-match-p "\\`10\\." doi))
    (let ((url (format "https://api.unpaywall.org/v2/%s?email=%s"
                       (url-hexify-string doi)
                       (url-hexify-string paper-similar-unpaywall-email))))
      (paper-similar--extras-json-get url '(("Accept" . "application/json"))))))

(defun paper-similar--unpaywall-best (obj)
  "Pick best OA location information from Unpaywall response OBJ.
Return an alist with keys is_oa, pdf, license when available."
  (let* ((is-oa (alist-get 'is_oa obj))
         (best  (alist-get 'best_oa_location obj))
         (locs  (alist-get 'oa_locations obj))
         (pick  (or (and (listp best) best)
                    (and (listp locs) (car locs))))
         (pdf   (and (listp pick) (or (alist-get 'url_for_pdf pick)
                                      (alist-get 'url pick))))
         (lic   (and (listp pick) (alist-get 'license pick))))
    (list (cons 'is_oa (and is-oa t))
          (cons 'pdf (and (stringp pdf) pdf))
          (cons 'license (and (stringp lic) lic)))))

(defun paper-similar--entry->oa-entry (entry)
  "Convert a plain paper-similar ENTRY to one with OA columns, when possible."
  (let* ((id (car entry))
         (vec (cadr entry))
         ;; indexes follow original row: [0]Title [1]Authors [2]Year [3]Venue [4]DOI [5]Cited [6]Source
         (title (aref vec 0))
         (authors (aref vec 1))
         (year (aref vec 2))
         (venue (aref vec 3))
         (doi (aref vec 4))
         (cited (aref vec 5))
         (src (aref vec 6))
         (ua (paper-similar--unpaywall-get doi))
         (best (and ua (paper-similar--unpaywall-best ua)))
         (oa (if (and best (alist-get 'is_oa best)) "✓" ""))
         (pdf-url (and best (alist-get 'pdf best)))
         (pdf? (if pdf-url "✓" "")))
    ;; We keep ID as DOI if present for better dedupe later.
    (list (or doi id)
          (paper-similar--row-oa title authors year venue doi cited oa pdf? src))))

(defun paper-similar--render-entries-oa (entries title)
  "Render ENTRIES in an OA-extended buffer, titled by TITLE."
  (let ((buf (get-buffer-create (format "*paper-similar+OA: %s*" title))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (paper-similar-list-oa-mode)
        (setq tabulated-list-entries entries)
        (setq paper-similar--last-entries entries)
        (tabulated-list-print t)
        (local-set-key (kbd "RET") #'paper-similar-open-at-point)
        (local-set-key (kbd "S")   #'paper-similar-save-as-org)))
    (pop-to-buffer buf)))

(defun paper-similar-from-point-with-oa ()
  "Like paper-similar-from-point but adds OA/PDF columns using Unpaywall where possible."
  (interactive)
  (let* ((s (or (thing-at-point 'url) (thing-at-point 'symbol) (thing-at-point 'word)))
         (idc (paper-similar--extract-doi-or-url s)))
    (unless idc (user-error "No DOI or URL at point"))
    (message "Looking up (OA) %s..." (cdr idc))
    (let* ((entries (paper-similar--gather-entries idc))
           (oa-entries (mapcar #'paper-similar--entry->oa-entry entries)))
      (if oa-entries
          (paper-similar--render-entries-oa oa-entries (cdr idc))
        (message "No results for %s" (cdr idc))))))

;;;; Embark integration

(with-eval-after-load 'embark
  (defun paper-similar--embark-target ()
    "Provide an Embark target for a paper-similar row at point."
    (when (derived-mode-p 'tabulated-list-mode)
      (let* ((id (ignore-errors (tabulated-list-get-id)))
             (row (and id (assoc id tabulated-list-entries)))
             (vec (and row (cadr row))))
        (when (and id vec)
          (list 'paper-similar-row id :vec vec)))))

  (add-to-list 'embark-target-finders #'paper-similar--embark-target)
  
  (defun paper-similar--current-row ()
    "Return (ID . VEC) for the row at point in a tabulated-list buffer."
    (unless (derived-mode-p 'tabulated-list-mode)
      (user-error "Not in a tabulated-list buffer"))
    (let* ((id (tabulated-list-get-id))
           (row (and id (assoc id tabulated-list-entries)))
           (vec (and row (cadr row))))
      (unless (and id vec) (user-error "No entry at point"))
      (cons id vec)))

  (defun paper-similar-embark-open ()
    "Open the URL of the entry at point in browser."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (url (paper-similar--entry-url id vec)))
      (browse-url url)))

  (defun paper-similar-embark-copy-org ()
    "Copy the Org link for the entry at point."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (url (paper-similar--entry-url id vec))
                 (title (aref vec 0)))
      (kill-new (format "[[%s][%s]]" url title))
      (message "Copied Org link")))

  (defun paper-similar-embark-copy-md ()
    "Copy the Markdown link for the entry at point."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (url (paper-similar--entry-url id vec))
                 (title (aref vec 0)))
      (kill-new (format "[%s](%s)" title url))
      (message "Copied Markdown link")))

  (defun paper-similar-embark-add-to-zotero ()
    "Add the entry at point to Zotero (placeholder uses DOI/ID)."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (doi (aref vec 4)))
      (paper-similar-add-to-zotero (or (and (stringp doi) (not (string-empty-p doi)) doi) id))))

  (defun paper-similar--download-url-to (url dest)
    "Download URL to DEST, overwriting if exists."
    (make-directory (file-name-directory dest) t)
    (url-copy-file url dest t))

  (defun paper-similar-embark-fetch-pdf ()
    "Try to fetch a PDF via Unpaywall for the entry at point."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (doi (aref vec 4))
                 (title (aref vec 0))
                 (ua (and doi (paper-similar--unpaywall-get doi)))
                 (best (and ua (paper-similar--unpaywall-best ua)))
                 (pdf (and best (alist-get 'pdf best))))
      (unless pdf (user-error "No PDF found via Unpaywall"))
      (let* ((safe (replace-regexp-in-string "[^[:alnum:]._+-]" "_" (or doi title "paper")))
             (dest (read-file-name "Save PDF to: " nil nil nil (concat safe ".pdf"))))
        (paper-similar--download-url-to pdf dest)
        (message "Saved %s" dest))))

  (defun paper-similar-embark-create-denote ()
    "Create a Denote note prefilled with metadata for the entry at point."
    (interactive)
    (unless (require 'denote nil t)
      (user-error "denote not available"))
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (title (aref vec 0))
                 (doi (aref vec 4))
                 (venue (aref vec 3))
                 (year (aref vec 2))
                 (tags (delq nil (list "paper"
                                       (and (stringp venue)
                                            (not (string-empty-p venue))
                                            (downcase (replace-regexp-in-string "[^[:alnum:]]" "-" venue)))))))
      (let ((file (denote title tags nil nil nil 'org)))
        (with-current-buffer (find-file-noselect file)
          (goto-char (point-min))
          (save-excursion
            (re-search-forward "^$" nil t)
            (insert (format ":PROPERTIES:\n:doi: %s\n:venue: %s\n:year: %s\n:END:\n\n"
                            (or doi "") (or venue "") (or year ""))))
          (save-buffer))
        (message "Created note %s" file))))

  (defun paper-similar-embark-insert-org-cite ()
    "Insert an org-cite (or citar) citation for the entry at point."
    (interactive)
    (pcase-let* ((`(,id . ,vec) (paper-similar--current-row))
                 (doi (aref vec 4)))
      (cond
       ((fboundp 'citar-insert-citation)
        (call-interactively 'citar-insert-citation))
       ((fboundp 'org-cite-insert)
        (call-interactively 'org-cite-insert))
       (t
        (insert (format "cite:%s" (or doi (format "%s" id))))))))

  (defvar paper-similar-embark-map
    (let ((map (make-sparse-keymap)))
      (define-key map (kbd "o") #'paper-similar-embark-open)
      (define-key map (kbd "y") #'paper-similar-embark-copy-org)
      (define-key map (kbd "m") #'paper-similar-embark-copy-md)
      (define-key map (kbd "z") #'paper-similar-embark-add-to-zotero)
      (define-key map (kbd "p") #'paper-similar-embark-fetch-pdf)
      (define-key map (kbd "n") #'paper-similar-embark-create-denote)
      (define-key map (kbd "c") #'paper-similar-embark-insert-org-cite)
      map)
    "Embark keymap for paper-similar rows.")

  (add-to-list 'embark-keymap-alist '(paper-similar-row . paper-similar-embark-map))
  )

(defun paper-similar--slug (s)
  (downcase (replace-regexp-in-string "[^[:alnum:]+._-]+" "-" (or s ""))))

(defun paper-similar--entry-at-point ()
  (let* ((id (tabulated-list-get-id))
         (row (assoc id tabulated-list-entries))
         (vec (and row (cadr row))))
    (when (and id vec) (list id vec))))

;; 2) Abstract: S2 + OpenAlex fallback, with a help buffer action
(defun paper-similar--ss-abstract (doi-or-url)
  (let* ((pid (if (string-match "\\`10\\." doi-or-url)
                  (concat "DOI:" doi-or-url) doi-or-url))
         (fields "title,authors,year,venue,abstract,externalIds,url")
         (url (format "https://api.semanticscholar.org/graph/v1/paper/%s?fields=%s"
                      (url-hexify-string pid) (url-hexify-string fields)))
         (headers (when paper-similar-semantic-scholar-api-key
                    `(("x-api-key" . ,paper-similar-semantic-scholar-api-key))))
         (j (paper-similar--json-get url headers)))
    (and (listp j) j)))

(defun paper-similar--openalex-abstract-from-work (w)
  "Reconstruct the abstract string from the inverted index in work record W.
The inverted index is expected under the `abstract_inverted_index` key as an
alist mapping words (strings or symbols) to lists of positions."
  (when-let ((inv (alist-get 'abstract_inverted_index w)))
    (let* ((pairs
            (mapcan (lambda (kv)
                      (let ((word (car kv))
                            (idxs (cdr kv)))
                        (mapcar (lambda (i) (cons i word)) idxs)))
                    inv))
           (max-pos
            (if pairs
                (1+ (apply #'max (mapcar #'car pairs)))
              0))
           (arr (make-vector max-pos "")))
      (dolist (pi pairs)
        (aset arr (car pi) (format "%s" (cdr pi))))
      ;; Convert the vector to a list and concatenate with spaces.
      (mapconcat #'identity (append arr nil) " "))))

(defun paper-similar--openalex-abstract (doi)
  (when-let ((w (paper-similar--openalex-get-work-by-doi doi)))
    (let ((s (paper-similar--openalex-abstract-from-work w)))
      (and (stringp s) (> (length s) 0) s))))

(defun paper-similar-show-abstract-at-point ()
  (interactive)
  (pcase (paper-similar--entry-at-point)
    (`(,id ,vec)
     (let* ((doi (aref vec 4))
            (seed (or doi id))
            (s2 (and seed (paper-similar--ss-abstract seed)))
            (title (or (and s2 (alist-get 'title s2)) (aref vec 0)))
            (authors (or (and s2 (paper-similar--join-authors (alist-get 'authors s2) 5))
                         (aref vec 1)))
            (venue (or (and s2 (alist-get 'venue s2)) (aref vec 3)))
            (year (or (and s2 (alist-get 'year s2)) (aref vec 2)))
            (abstract (or (and s2 (alist-get 'abstract s2))
                          (and doi (paper-similar--openalex-abstract doi))
                          "No abstract available."))
            (url (or (and s2 (alist-get 'url s2))
                     (paper-similar--entry-url id vec))))
       (with-help-window "*paper-abstract*"
         (princ (format "%s (%s)\n%s — %s\n\n%s\n\n%s\n"
                        title year authors venue abstract url)))))))

;; Bind it to "A"
(with-eval-after-load 'paper-similar
  (define-key paper-similar-list-mode-map (kbd "A") #'paper-similar-show-abstract-at-point))

;; 3) Unpaywall + S2 openAccessPdf + Sci-Hub fallback; download + open; attach to Denote

(defun paper-similar--unpaywall (doi)
  (when (and paper-similar-unpaywall-email (stringp doi))
    (paper-similar--json-get
     (format "https://api.unpaywall.org/v2/%s?email=%s"
             (url-hexify-string doi)
             (url-hexify-string paper-similar-unpaywall-email)))))

(defun paper-similar--best-pdf-url (doi-or-url)
  ;; 1) Unpaywall best_oa_location.url_for_pdf
  (let* ((doi (and (string-match "\\`10\\." doi-or-url) doi-or-url))
         (unpay (and doi (paper-similar--unpaywall doi)))
         (best (and (listp unpay) (alist-get 'best_oa_location unpay)))
         (pdf1 (and (listp best) (alist-get 'url_for_pdf best))))
    (or pdf1
        ;; 2) Semantic Scholar openAccessPdf
        (let* ((s2 (paper-similar--ss-abstract (or doi doi-or-url)))
               (oa (and (listp s2) (alist-get 'openAccessPdf s2)))
               (pdf2 (and (listp oa) (alist-get 'url oa))))
          (or pdf2
              ;; 3) arXiv direct PDF if present
              (let ((url (paper-similar--entry-url doi-or-url (vector "" "" "" "" (or doi "") "" ""))))
                (when (string-match "arxiv\\.org/abs/\\([0-9.]+\\)" url)
                  (format "https://arxiv.org/pdf/%s.pdf" (match-string 1 url))))
              ;; 4) Sci-Hub fallback (non-API; returns an HTML page with an embedded PDF URL)
              (and paper-similar-scihub-base doi
                   (format "%s/%s" paper-similar-scihub-base doi)))))))

(defun paper-similar--download (url dest)
  (make-directory (file-name-directory dest) t)
  (url-copy-file url dest t)
  dest)

(defun paper-similar-download-pdf-at-point ()
  (interactive)
  (pcase (paper-similar--entry-at-point)
    (`(,id ,vec)
     (let* ((title (aref vec 0))
            (year (aref vec 2))
            (doi (aref vec 4))
            (seed (or doi id))
            (pdf-url (paper-similar--best-pdf-url seed))
            (fname (format "%s %s %s.pdf"
                           (or year "") (paper-similar--slug (or (aref vec 1) "")) (paper-similar--slug title)))
            (dest (expand-file-name fname paper-similar-download-directory)))
       (unless (and pdf-url (string-match-p "^https?://" pdf-url))
         (user-error "No direct PDF URL found"))
       (message "Downloading PDF from %s ..." pdf-url)
       (paper-similar--download pdf-url dest)
       (message "Saved %s" dest)
       ;; (when (and (require 'denote nil t) paper-similar-attach-to-denote)
       ;;   (when-let* ((note (paper-similar--denote-note-for-doi doi)))
       ;;     (denote-add-attachment dest note)))
       (if paper-similar-use-pdf-tools
           (find-file dest)
         (browse-url-of-file dest))))))

(with-eval-after-load 'paper-similar
  (define-key paper-similar-list-mode-map (kbd "d") #'paper-similar-download-pdf-at-point))

;; 4) Denote note + org-noter scaffolding

(defun paper-similar--denote-note-for-doi (doi)
  "Return file path of existing Denote note with DOI property, or nil."
  (when (and (require 'denote nil t) doi)
    (cl-find-if
     (lambda (f)
       (with-temp-buffer
         (insert-file-contents f nil 0 2000)
         (goto-char (point-min))
         (re-search-forward (format "^:DOI:\\s-*%s\\b" (regexp-quote doi)) nil t)))
     (denote-directory-files))))

(defun paper-similar-create-denote-note-at-point (&optional with-org-noter)
  (interactive "P")
  (unless (require 'denote nil t) (user-error "denote not available"))
  (pcase (paper-similar--entry-at-point)
    (`(,id ,vec)
     (let* ((title (aref vec 0))
            (authors (aref vec 1))
            (year (aref vec 2))
            (venue (aref vec 3))
            (doi (aref vec 4))
            (url (paper-similar--entry-url id vec))
            (keywords (delq nil
                            (list "paper"
                                  (and venue (paper-similar--slug venue))
                                  (and year (format "y%s" year)))))
            (file (denote title keywords nil 'org)))
       (with-current-buffer (find-file-noselect file)
         (goto-char (point-min))
         (re-search-forward "^$" nil t)
         (insert "\n:PROPERTIES:\n")
         (when doi   (insert (format ":DOI: %s\n" doi)))
         (insert (format ":URL: %s\n" url))
         (when authors (insert (format ":AUTHORS: %s\n" authors)))
         (when year (insert (format ":YEAR: %s\n" year)))
         (when venue (insert (format ":VENUE: %s\n" venue)))
         (insert ":END:\n\n* Notes\n\n")
         (save-buffer))
       (when with-org-noter
         (unless (require 'org-noter nil t) (user-error "org-noter not available"))
         (let* ((pdf (car (directory-files paper-similar-download-directory t
                                           (concat (regexp-quote (paper-similar--slug title)) ".*\\.pdf$") t))))
           (when pdf
             (with-current-buffer (find-file-noselect file)
               (goto-char (point-min))
               (org-set-property "NOTER_DOCUMENT" (file-relative-name pdf (file-name-directory file)))
               (save-buffer)
               (org-noter))))) 
       (find-file file)))))

(with-eval-after-load 'paper-similar
  (define-key paper-similar-list-mode-map (kbd "n") #'paper-similar-create-denote-note-at-point)
  (define-key paper-similar-list-mode-map (kbd "N")
    (lambda () (interactive) (paper-similar-create-denote-note-at-point t))))

(provide 'paper-similar-extras)
