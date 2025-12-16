;;; paper-similar.el --- Fetch related / citing papers into a tabulated-list buffer -*- lexical-binding: t; -*-

;; Author: you
;; Version: 0.2
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, bib, literature
;; URL: https://example.invalid/paper-similar
;;
;; Minimal dependency: Emacs 27+ (json-parse-buffer). Uses url-retrieve-synchronously.
;; Provides:
;;  - paper-similar-from-point (interactive / Embark action compatible)
;;  - paper-similar-list-mode (tabulated-list-mode view)
;;  - paper-similar-save-as-org

;;; Commentary:
;;
;; Put point on a DOI (e.g., “10.x/…”) or a paper URL (doi.org/…, arXiv, S2, etc.),
;; then run M-x paper-similar-from-point. It queries:
;;  - OpenAlex   (related works)
;;  - OpenAlex   (incoming citations)
;;  - OpenCitations (incoming citations)
;;  - Semantic Scholar Recommendations (recommended papers for a seed/given paper)
;;
;; Results are shown in a tabulated-list buffer with columns:
;; Title | Authors | Year | Venue | DOI | Cited | Source
;;
;; Notes
;; -----
;; • We always parse JSON arrays as Lisp lists and convert JSON nulls to nil.
;; • OpenCitations “index/v2/citations/doi:<DOI>” returns minimal citation edges.
;;   We parse the “citing” identifier string to extract a DOI when available.
;; • Semantic Scholar Recommendations “forpaper” returns an object with key
;;   “recommendedPapers”; we normalize that to a list of paper objects.
;;
;; Embark example:
;; (add-to-list 'embark-action-alist
;;              '(url . (("Find similar papers" . paper-similar-from-point))))


;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tabulated-list)
(require 'thingatpt)
(require 'url)

(defgroup paper-similar nil
  "Find similar / citing papers and show them in a tabulated list."
  :group 'tools)

(defcustom paper-similar-semantic-scholar-api-key nil
  "Optional Semantic Scholar API key. If nil, requests proceed unauthenticated."
  :type '(choice (const :tag "not set" nil) string)
  :group 'paper-similar)

(defvar paper-similar--last-entries nil
  "Holds the last tabulated entries (for saving/export).")

;;;; -------------------------
;;;; Utilities
;;;; -------------------------

(defmacro paper-similar--with-url-headers (headers &rest body)
  "Temporarily extend `url-request-extra-headers` with HEADERS while running BODY.
HEADERS is an alist of (NAME . VALUE)."
  (declare (indent 1))
  `(let ((url-request-extra-headers
          (append (mapcar (lambda (h) (cons (car h) (cdr h))) ,headers)
                  url-request-extra-headers)))
     ,@body))

(defun paper-similar--json-get (url &optional headers)
  "GET URL and parse JSON as alists/lists. Return object or nil on error.
HEADERS is an alist of additional request headers."
  (paper-similar--with-url-headers headers
    (when-let* ((buf (url-retrieve-synchronously url t 30)))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (when (re-search-forward "\r?\n\r?\n" nil t)
              (condition-case nil
                  (json-parse-buffer
                   :object-type 'alist
                   :array-type 'list
                   :null-object nil
                   :false-object nil)
                (error nil))))
        (kill-buffer buf)))))

(defun paper-similar--json-post (url data &optional headers)
  "POST JSON-encoded DATA to URL and parse response as JSON alists/lists."
  (let* ((url-request-method "POST")
         (url-request-data (json-encode data))
         (default-headers '(("Content-Type" . "application/json")
                            ("Accept" . "application/json")))
         (headers* (append default-headers headers)))
    (paper-similar--with-url-headers headers*
      (when-let* ((buf (url-retrieve-synchronously url t 30)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-min))
              (when (re-search-forward "\r?\n\r?\n" nil t)
                (condition-case nil
                    (json-parse-buffer
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil)
                  (error nil))))
          (kill-buffer buf))))))

(defun paper-similar--string-trim (s)
  "Trim whitespace from string S."
  (and (stringp s) (string-trim s)))

(defun paper-similar--take (n xs)
  "Take first N elements from list XS."
  (cl-subseq xs 0 (min (or n 0) (length xs))))

(defun paper-similar--extract-doi-or-url (s)
  "Return (TYPE . VALUE) where TYPE ∈ {doi,url} if S contains a DOI or URL; otherwise nil."
  (let* ((str (cond
               ((stringp s) s)
               ((symbolp s) (symbol-name s))
               (t (format "%s" s))))
         (url (or (thing-at-point 'url)
                  (and (string-match "\\(https?://[^]\t\n ]+\\)" str)
                       (match-string 1 str))))
         (doi (or (and (string-match "\\b10\\.[0-9][0-9.]+/[^ \t\n<>\"]+" str)
                       (match-string 0 str))
                  (and url (string-match "doi\\.org/\\(10\\.[^/?#]+\\)" url)
                       (match-string 1 url)))))
    (cond
     (doi (cons 'doi (paper-similar--string-trim doi)))
     (url (cons 'url (paper-similar--string-trim url)))
     (t nil))))

(defun paper-similar--doi->doi-url (doi)
  "Turn DOI like \"10.1000/xyz\" into canonical resolver URL."
  (concat "https://doi.org/" (url-hexify-string doi)))

;; (defun paper-similar--join-authors (authors &optional max)
;;   "Return a short author string from AUTHORS list of objects (with key 'name)."
;;   (let* ((max (or max 3))
;;          (names (delq nil (mapcar (lambda (a) (alist-get 'name a)) (paper-similar--take max authors)))))
;;     (mapconcat #'identity names ", ")))
(defun paper-similar--join-authors (authors &optional max)
  "Return a short author string from AUTHORS list.
AUTHORS can be a list of strings or a list of alists with a `name' key.
If MAX is supplied, only the first MAX authors are used."
  (let* ((max (or max 3))
         (subset (paper-similar--take max authors))
         (names
          (cond
           ;; List of alists with `name' key.
           ((and (consp (car subset))
                 (alist-get 'name (car subset) nil nil))
            (delq nil (mapcar (lambda (a) (or (alist-get 'name a) "")) subset)))
           ;; List of plain strings.
           (t (delq nil (mapcar (lambda (s) (when (stringp s) s)) subset))))))
    (mapconcat #'identity names ", ")))

(defun paper-similar--row (title authors year venue doi cited source)
  "Build a tabulated-list row vector from fields, normalizing nil to empty strings."
  (cl-labels ((s (x) (if (stringp x) x (or (and x (format "%s" x)) ""))))
    (vector (s title) (s authors) (s year) (s venue) (s doi) (s cited) (s source))))

(defun paper-similar--dedupe-entries (entries)
  "De-duplicate ENTRIES by their cons car (id). Keep first occurrence."
  (let ((seen (make-hash-table :test 'equal)) out)
    (dolist (e entries (nreverse out))
      (let ((k (car e)))
        (unless (gethash k seen)
          (puthash k t seen)
          (push e out))))))

;;;; -------------------------
;;;; OpenAlex backend
;;;; -------------------------

(defun paper-similar--openalex-get-work-by-doi (doi)
  "Return OpenAlex work object for DOI (10.x/...)."
  (let* ((id (paper-similar--doi->doi-url doi))
         (url (concat "https://api.openalex.org/works/" (url-hexify-string id))))
    (paper-similar--json-get url)))

(defun paper-similar--openalex-get-related-works (work)
  "Given OpenAlex WORK object, return a list of related work objects.
We resolve the list in one shot using a `filter=openalex:` query."
  (let* ((ids (alist-get 'related_works work))
         (ids* (when (listp ids)
                 (delq nil
                       (mapcar (lambda (x)
                                 (when (and (stringp x)
                                            (string-match ".*/\\(W[0-9]+\\)$" x))
                                   (match-string 1 x)))
                               ids))))
         (id-filter (and ids* (mapconcat #'identity ids* "|")))
         (select (mapconcat #'identity
                            '("id" "display_name" "authorships" "publication_year"
                              "primary_location" ;; "host_venue"
                              "locations" "ids" "cited_by_count")
                            ","))
         (url (and id-filter
                   (format "https://api.openalex.org/works?filter=openalex:%s&per-page=50&select=%s"
                           (url-hexify-string id-filter)
                           (url-hexify-string select)))))
    (when url
      (let ((resp (paper-similar--json-get url)))
        (alist-get 'results resp)))))

(defun paper-similar--openalex-venue (w)
  "Best-effort venue string for OpenAlex work W."
  (or (alist-get 'display_name (alist-get 'host_venue w))
      (let* ((loc (alist-get 'primary_location w))
             (src (and (listp loc) (alist-get 'source loc))))
        (or (and (listp src) (alist-get 'display_name src))
            (when-let* ((locs (alist-get 'locations w))
                        (first (car locs))
                        (src2 (alist-get 'source first)))
              (alist-get 'display_name src2))))))

(defun paper-similar--openalex-doi (w)
  "Extract DOI for OpenAlex work W."
  (or (alist-get 'doi (alist-get 'ids w))
      (let* ((loc (alist-get 'primary_location w))
             (url (and (listp loc) (alist-get 'url loc))))
        (when (and (stringp url) (string-match "doi\\.org/\\(10\\.[^/?#]+\\)" url))
          (match-string 1 url)))))

(defun paper-similar--openalex-work->entry (w &optional source)
  "Convert OpenAlex work object W to a tabulated entry.
SOURCE is the string to place in the \"Source\" column; defaults to \"OpenAlex\"."
  (let* ((title (or (alist-get 'display_name w) ""))
         (year  (or (alist-get 'publication_year w) ""))
         (cited (or (alist-get 'cited_by_count w) 0))
         (authors (paper-similar--join-authors
                   (mapcar (lambda (a)
                             (let ((author (or (alist-get 'author a) a)))
                               (or (alist-get 'display_name author) "")))
                           (alist-get 'authorships w))
                   3))
         (venue (or (paper-similar--openalex-venue w) ""))
         (doi   (paper-similar--openalex-doi w))
         (id    (or doi (alist-get 'id w)))
         (src   (or source "OpenAlex")))
    (list id (paper-similar--row title authors year venue doi cited src))))

(defun paper-similar--try-openalex-flow (id-cons)
  "Return tabulated entries from OpenAlex given ID-CONS = (TYPE . VALUE)."
  (pcase id-cons
    (`(doi . ,doi)
     (when-let* ((work (paper-similar--openalex-get-work-by-doi doi))
                 (related (paper-similar--openalex-get-related-works work)))
       (mapcar #'paper-similar--openalex-work->entry related)))
    (`(url . ,url)
     ;; Let OpenAlex resolve arbitrary external URL identifiers too.
     (when-let* ((work (paper-similar--json-get
                        (concat "https://api.openalex.org/works/" (url-hexify-string url))))
                 (related (paper-similar--openalex-get-related-works work)))
       (mapcar #'paper-similar--openalex-work->entry related)))))

;; ----- OpenAlex cited-by backend -------------------------------------------------
(defun paper-similar--openalex--extract-id (work)
  "Extract the OpenAlex identifier (e.g., \"W123456789\") from WORK alist."
  (let ((id-url (alist-get 'id work)))
    (when (and (stringp id-url)
               (string-match ".*/\\(W[0-9]+\\)$" id-url))
      (match-string 1 id-url))))

(defun paper-similar--openalex-get-cited-by (work &optional limit)
  "Return a list of works that cite WORK via the OpenAlex API.
If LIMIT is non-nil, request at most LIMIT results (default 50)."
  (let* ((openalex-id (paper-similar--openalex--extract-id work))
         (per-page (or limit 50))
         (select (mapconcat #'identity
                            '("id" "display_name" "authorships" "publication_year"
                              "primary_location" "locations" "ids" "cited_by_count")
                            ","))
         (url (when openalex-id
                (format "https://api.openalex.org/works?filter=cites:%s&per-page=%d&select=%s"
                        (url-hexify-string openalex-id) per-page
                        (url-hexify-string select)))))
    (when url
      (let ((resp (paper-similar--json-get url)))
        (when (and resp (listp resp))
          (alist-get 'results resp))))))

(defun paper-similar--try-openalex-cited-by-flow (id-cons)
  "Return tabulated entries for works that cite the paper identified by ID-CONS.
ID-CONS is a cons cell (TYPE . VALUE) where TYPE is `doi' or `url'."
  (pcase id-cons
    (`(doi . ,doi)
     (when-let* ((work (paper-similar--openalex-get-work-by-doi doi))
                 (cited-by (paper-similar--openalex-get-cited-by work)))
       (mapcar (lambda (w) (paper-similar--openalex-work->entry w "OpenAlex-CitedBy"))
               cited-by)))
    (`(url . ,url)
     (when (string-match "doi\\.org/\\(10\\.[^/?#]+\\)" url)
       (paper-similar--try-openalex-cited-by-flow
        (cons 'doi (match-string 1 url)))))))

;;;; -------------------------
;;;; Semantic Scholar Recommendations backend
;;;; -------------------------

(defun paper-similar--ss-normalize-id (paper-id)
  "Return a Semantic Scholar id string for PAPER-ID.
For DOIs, prefix with \"DOI:\" (as used by the Graph API family)."
  (let ((s (cond
            ((stringp paper-id) paper-id)
            ((symbolp paper-id) (symbol-name paper-id))
            (t (format "%s" paper-id)))))
    (if (string-match-p "\\`10\\." s)
        (concat "DOI:" s)
      s)))

(defun paper-similar--ss-recommendations-forpaper (paper-id &optional limit fields pool-from)
  "Call Semantic Scholar Recommendations for a single PAPER-ID.
Returns an alist. We normalize outputs so the caller can just map over a list."
  (let* ((pid (url-hexify-string (paper-similar--ss-normalize-id paper-id)))
         (params (delq nil
                       (list (and limit (format "limit=%d" (abs (floor limit))))
                             (and pool-from (format "pool_from=%s" (url-hexify-string (format "%s" pool-from))))
                             (cond
                              ((null fields) nil)
                              ((stringp fields) (format "fields=%s" (url-hexify-string fields)))
                              ((listp fields)  (format "fields=%s" (url-hexify-string (mapconcat #'identity fields ","))))
                              (t (format "fields=%s" (url-hexify-string (format "%s" fields))))))))
         (qs (mapconcat #'identity params "&"))
         (url (concat "https://api.semanticscholar.org/recommendations/v1/papers/forpaper/"
                      pid (if (string-empty-p qs) "" (concat "?" qs))))
         (headers (when paper-similar-semantic-scholar-api-key
                    `(("x-api-key" . ,paper-similar-semantic-scholar-api-key)))))
    (paper-similar--json-get url headers)))

(defun paper-similar--ss-recommended-list (resp)
  "Extract the list of recommended paper objects from RESP."
  (cond
   ((and (listp resp) (alist-get 'recommendedPapers resp))
    (alist-get 'recommendedPapers resp))
   ((listp resp) resp)
   (t nil)))

(defun paper-similar--ss-paper->entry (paper)
  "Convert a Semantic Scholar PAPER object to a tabulated entry."
  (let* ((title  (or (alist-get 'title paper) ""))
         (authors (paper-similar--join-authors (alist-get 'authors paper) 3))
         (year   (or (alist-get 'year paper) ""))
         (venue  (or (alist-get 'venue paper) ""))
         (ext    (alist-get 'externalIds paper))
         (doi    (or (and (listp ext) (alist-get 'DOI ext))
                     (alist-get 'doi paper)))
         (id     (or doi (alist-get 'paperId paper) (alist-get 'id paper))))
    (list id (paper-similar--row title authors year venue (or doi "") "" "SemanticScholar"))))

(defun paper-similar--try-semanticscholar-flow (id-cons)
  "Return tabulated entries from Semantic Scholar Recommendations given ID-CONS."
  (pcase id-cons
    (`(doi . ,doi)
     (when-let* ((resp (paper-similar--ss-recommendations-forpaper
                        doi 20 '("title" "authors" "year" "venue" "externalIds") "recent"))
                 (items (paper-similar--ss-recommended-list resp)))
       (mapcar #'paper-similar--ss-paper->entry items)))
    (`(url . ,url)
     (when-let* ((resp (paper-similar--ss-recommendations-forpaper
                        url 20 '("title" "authors" "year" "venue" "externalIds") "recent"))
                 (items (paper-similar--ss-recommended-list resp)))
       (mapcar #'paper-similar--ss-paper->entry items)))))

;; TODO: Add semantic-scholar relavance query search (instead of siilar paper)
;; e.g. https://api.semanticscholar.org/graph/v1/paper/search?query=QUERY&fields=url,abstract,authors&year=2020-2023&limit=25
;; Semantic Scholar search backend (free-text query)
(defun paper-similar--ss-search (query &optional limit fields year-range)
  "Search Semantic Scholar for free-text QUERY.
LIMIT, FIELDS and YEAR-RANGE are optional parameters.
FIELDS should be a list of field names (strings) or a comma-separated string;
if omitted we request the default fields needed for a tabulated entry."
  (let* ((base "https://api.semanticscholar.org/graph/v1/paper/search")
         (default-fields '("title" "authors" "year" "venue" "externalIds"))
         (fields-str (cond
                      ((null fields) (mapconcat #'identity default-fields ","))
                      ((listp fields) (mapconcat #'identity fields ","))
                      ((stringp fields) fields)
                      (t (mapconcat #'identity default-fields ","))))
         (params (delq nil
                       (list (format "query=%s" (url-hexify-string query))
                             (and limit (format "limit=%d" (abs (floor limit))))
                             (and fields-str (format "fields=%s" (url-hexify-string fields-str)))
                             (and year-range
                                  (let ((yr (if (listp year-range)
                                                (format "%s-%s"
                                                        (car year-range) (cadr year-range))
                                              year-range)))
                                    (format "year=%s" (url-hexify-string yr)))))))
         (url (concat base "?" (mapconcat #'identity params "&")))
         (headers (when paper-similar-semantic-scholar-api-key
                    `(("x-api-key" . ,paper-similar-semantic-scholar-api-key)))))
    (paper-similar--json-get url headers)))

(defun paper-similar--ss-search-results (resp)
  "Extract the list of paper objects from a Semantic Scholar search response RESP."
  (cond
   ((and (listp resp) (alist-get 'data resp)) (alist-get 'data resp))
   ((listp resp) resp)
   (t nil)))

(defun paper-similar--ss-search-paper->entry (paper)
  "Convert a Semantic Scholar PAPER object (from search) to a tabulated entry."
  (let* ((title  (or (alist-get 'title paper) ""))
         (authors (paper-similar--join-authors (alist-get 'authors paper) 3))
         (year   (or (alist-get 'year paper) ""))
         (venue  (or (alist-get 'venue paper) ""))
         (ext    (alist-get 'externalIds paper))
         (doi    (or (and (listp ext) (alist-get 'DOI ext))
                     (alist-get 'doi paper)))
         (id     (or doi (alist-get 'paperId paper) (alist-get 'id paper))))
    (list id (paper-similar--row title authors year venue (or doi "") "" "SemanticScholar-Search"))))

(defun paper-similar--try-semanticscholar-search-flow (query &optional limit fields year-range)
  "Return tabulated entries from a Semantic Scholar free-text QUERY search.
Optional LIMIT, FIELDS and YEAR-RANGE are passed to `paper-similar--ss-search'."
  (when-let* ((resp (paper-similar--ss-search query limit fields year-range))
              (items (paper-similar--ss-search-results resp)))
    (mapcar #'paper-similar--ss-search-paper->entry items)))

;;;; -------------------------
;;;; Tabulated-list UI
;;;; -------------------------

(defconst paper-similar-list--columns
  [("Title" 40 t)
   ("Authors" 30 t)
   ("Year" 6 t)
   ("Venue" 20 t)
   ("DOI" 24 t)
   ("Cited" 6 t)
   ("Source" 12 t)]
  "Column specification for `paper-similar-list-mode'.")

;;;###autoload
(define-derived-mode paper-similar-list-mode tabulated-list-mode "PaperSimilar"
  "Major mode for viewing similar / citing papers."
  (setq tabulated-list-format paper-similar-list--columns)
  (setq tabulated-list-padding 2)
  ;; Default sort by Cited descending when present.
  (setq tabulated-list-sort-key (cons "Cited" nil))
  (add-hook 'tabulated-list-revert-hook #'paper-similar-list-refresh nil t)
  (tabulated-list-init-header))

(defun paper-similar-list-refresh ()
  "Re-render current `paper-similar' buffer."
  (tabulated-list-print t))



(defun paper-similar--render-entries (entries title)
  "Create a buffer showing ENTRIES (list of (id . vector)) with TITLE."
  (let ((buf (get-buffer-create (format "*paper-similar: %s*" title))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (paper-similar-list-mode)
        (setq tabulated-list-entries entries)
        (setq paper-similar--last-entries entries)
        (tabulated-list-print t)
        (local-set-key (kbd "RET") #'paper-similar-open-at-point)
        (local-set-key (kbd "S")   #'paper-similar-save-as-org)))
    (pop-to-buffer buf)))

(defun paper-similar--entry-url (id vec)
  "Return a URL for the entry given its ID and tabulated VECTOR.
Prefer DOI if present, otherwise use ID if it looks like a URL,
fallback to a Google Scholar search for the title."
  (let ((doi (and (vectorp vec) (aref vec 4))))
    (cond
     ((and doi (not (string-empty-p doi)))
      (paper-similar--doi->doi-url doi))
     ((and (stringp id) (string-match-p "^https?://" id))
      id)
     (t
      (let ((title (and (vectorp vec) (aref vec 0))))
        (format "https://scholar.google.com/scholar?q=%s"
                (url-hexify-string (or title ""))))))))

(defun paper-similar-add-to-zotero (doi-or-url)
  "Placeholder for adding a paper to Zotero.
DOI-OR-URL is the identifier of the paper."
  (message "Zotero add: %s (function not implemented)" doi-or-url))

(defun paper-similar--action-menu (id vec)
  "Present a menu of actions for the entry with ID and VECTOR."
  (let* ((url (paper-similar--entry-url id vec))
         (title (and (vectorp vec) (aref vec 0)))
         (choice (completing-read
                  (format "Action for \"%s\": " title)
                  '("Open in Browser"
                    "Open in EWW"
                    "Copy as Org link"
                    "Copy as Markdown link"
                    "Add to Zotero"
                    "Find similar papers (this entry)"))))
    (cond
     ((string= choice "Open in Browser")
      (browse-url url))
     ((string= choice "Open in EWW")
      (eww-browse-url url))
     ((string= choice "Copy as Org link")
      (kill-new (format "[[%s][%s]]" url title))
      (message "Org link copied to kill ring"))
     ((string= choice "Copy as Markdown link")
      (kill-new (format "[%s](%s)" title url))
      (message "Markdown link copied to kill ring"))
     ((string= choice "Add to Zotero")
      (paper-similar-add-to-zotero (or (and (vectorp vec) (aref vec 4)) id)))
     ((string= choice "Find similar papers (this entry)")
      (paper-similar-from-point nil))
     (t (message "No action taken")))))

(defun paper-similar-open-at-point ()
  "Prompt for an action on the entry at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (row (assoc id tabulated-list-entries))
         (vec (and row (cadr row))))
    (if (and id vec)
        (paper-similar--action-menu id vec)
      (message "No entry at point"))))

;; Rebind RET in `paper-similar-list-mode' to the new interactive function.
(with-eval-after-load 'paper-similar
  (let ((map paper-similar-list-mode-map))
    (define-key map (kbd "RET") #'paper-similar-open-at-point)))


(defun paper-similar-save-as-org (&optional filename)
  "Save current tabulated list to an Org file. Prompt for FILENAME."
  (interactive)
  (unless (and paper-similar--last-entries (listp paper-similar--last-entries))
    (user-error "No entries to save"))
  (let ((file (or filename (read-file-name "Save as Org file: " nil nil nil "papers.org"))))
    (with-temp-file file
      (insert "#+TITLE: paper-similar export\n\n")
      (insert (format "* Saved: %s\n\n" (current-time-string)))
      (insert "| Title | Authors | Year | Venue | DOI | Cited | Source |\n")
      (insert "|-\n")
      (dolist (ent paper-similar--last-entries)
        (let ((vec (cadr ent)))
          (insert (format "| %s | %s | %s | %s | %s | %s | %s |\n"
                          (aref vec 0) (aref vec 1) (aref vec 2)
                          (aref vec 3) (aref vec 4) (aref vec 5) (aref vec 6))))))
    (message "Saved %d rows to %s" (length paper-similar--last-entries) file)))

;;;; -------------------------
;;;; High-level orchestration
;;;; -------------------------

(defun paper-similar--gather-entries (id-cons)
  "Run all backends for ID-CONS and return a list of tabulated entries."
  (let (entries)
    ;; 1) OpenAlex related works
    (condition-case err
        (setq entries (append entries (or (paper-similar--try-openalex-flow id-cons) '())))
      (error (message "OpenAlex related error: %s" err)))
    ;; 2) OpenAlex cited-by works
    (condition-case err
        (setq entries (append entries (or (paper-similar--try-openalex-cited-by-flow id-cons) '())))
      (error (message "OpenAlex cited-by error: %s" err)))
        ;; 2) OpenCitations incoming citations
    ;; (condition-case err
    ;;     (setq entries (append entries (or (paper-similar--try-opencitations-flow id-cons) '())))
    ;;   (error (message "OpenCitations error: %s" err)))
    ;; 3) Semantic Scholar recommendations
    (condition-case err
        (setq entries (append entries (or (paper-similar--try-semanticscholar-flow id-cons) '())))
      (error (message "Semantic Scholar error: %s" err)))
    (paper-similar--dedupe-entries entries)))

;;;###autoload
(defun paper-similar-from-point (&optional _backend)
  "Find DOI/URL at point, query APIs, and show a tabulated list of results.
With prefix arg (C-u) prompt for a DOI or URL instead of using thing at point."
  (interactive "P")
  (let* ((input (if current-prefix-arg
                    (read-string "DOI or URL: ")
                  (or (thing-at-point 'url)
                      (thing-at-point 'symbol)
                      (thing-at-point 'word))))
         (idc (paper-similar--extract-doi-or-url input)))
    (unless idc (user-error "No DOI or URL found at point or input"))
    (message "Looking up %s..." (cdr idc))
    (let ((entries (paper-similar--gather-entries idc)))
      (if (and (listp entries) (> (length entries) 0))
          (paper-similar--render-entries entries (cdr idc))
        (message "No results found for %s" (cdr idc))))))

;;;###autoload
(defun paper-similar-from-input (input &optional _backend)
  "Find DOI/URL specified by INPUT, query APIs, and show a tabulated list of results.
INPUT should be a DOI string or a URL."
  (interactive "sDOI or URL: ")
  (let* ((idc (paper-similar--extract-doi-or-url input)))
    (unless idc
      (user-error "No DOI or URL found in the provided input"))
    (message "Looking up %s..." (cdr idc))
    (let ((entries (paper-similar--gather-entries idc)))
      (if (and (listp entries) (> (length entries) 0))
          (paper-similar--render-entries entries (cdr idc))
        (message "No results found for %s" (cdr idc))))))

(provide 'paper-similar)
;;; paper-similar.el ends here


;; TODO: OpenAlex, add whether it has been retracted or not ("is_retracted" field)

;; TODO: Ask the user, when using `paper-similar-from-point' for from what year /
;; until what year, so we can decide whether we want more recent papers or
;; older papers. The request to the API would then need to change (lookup API
;; docs for each). If no range is chosen, then we just omit any URL parameter
;; for filtering (i.e. the current layout)
 

