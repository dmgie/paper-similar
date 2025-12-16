# paper-similar

A tiny Emacs package to discover papers related to a DOI or URL.

## Features
- **Related works** (OpenAlex) and **cited-by** (OpenAlex) retrieval.
- **Semantic Scholar** recommendation support.
- Tabulated list buffer with columns: Title, Authors, Year, Venue, DOI, Cited, Source.
- Interactive actions on each entry (open in browser, copy links, add to Zotero, save as Org, fetch PDF, create Denote notes, etc.) via built-in keybindings and an Embark target.
- Optional **extras** (`paper-similar-extras.el`):
  - OpenCitations integration (toggleable).
  - Unpaywall OA detection and PDF fetching.
  - Async processing, PDF download
  - OA-extended list view (`paper-similar-from-point-with-oa`).
  - Embark actions for PDF, citation, note creation.

## Installation
```elisp
;; from MELPA (or local clone)
(use-package paper-similar
  :ensure t
  :bind ("C-c p" . paper-similar-from-point))

(use-package paper-similar-extras
  :after paper-similar)
```

## Basic usage
1. Put point on a DOI (e.g. `10.1234/xyz`) or a URL (doi.org, arXiv, Semantic Scholar, etc.).
2. Run `M-x paper-similar-from-point` (or the bound key).
3. A `*paper-similar:*` buffer appears with the results.
4. Press `RET` on a line to choose an action (open, copy link, etc.).
5. Press `A` to view the abstract in a help window.
6. Press `d` to download the best PDF (Unpaywall → Semantic Scholar → arXiv → Sci-Hub).
7. Press `n`/`N` to create a Denote note, optionally with an attached PDF and Org-noter session.

## OA view
Use `M-x paper-similar-from-point-with-oa` to get an extra two columns:
- **OA** - a check-mark when the paper is open access.
- **PDF?** - a check-mark when a PDF URL could be resolved.

## Configuration variables
- `paper-similar-semantic-scholar-api-key` - optional API key for higher rate limits.
- `paper-similar-enable-opencitations` - enable OpenCitations backend.
- `paper-similar-enable-unpaywall` - enable Unpaywall OA lookup.
- `paper-similar-unpaywall-email` - required email for Unpaywall.
- `paper-similar-download-directory` - where PDFs are saved.
- `paper-similar-scihub-base` - base URL for Sci-Hub fallback.
- `paper-similar-use-pdf-tools` - open PDFs with pdf-tools if available.

## Extending / Contributing
The core package is deliberately small; extra functionality lives in `paper-similar-extras.el`. Feel free to add new back-ends, improve the UI, or submit patches via the project's repository.
