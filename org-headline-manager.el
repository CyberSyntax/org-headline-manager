;;; org-headline-manager.el -*- lexical-binding: t -*-

(defun extract-words ()
  "Extract words from text, classified as Latin and non-Latin."
  (interactive)
  (let* ((content (if (use-region-p)
                      (buffer-substring-no-properties (region-beginning) (region-end))
                    (buffer-substring-no-properties (point-min) (point-max))))
         (latin-words '())
         (non-latin-words '())
         (output-buffer (get-buffer-create "*Words*")))
    
    (with-temp-buffer
      (insert content)
      ;; Remove parentheses content and full sentences
      (goto-char (point-min))
      (while (re-search-forward "[(),.]+" nil t)
        (replace-match " "))
      
      ;; Extract words
      (goto-char (point-min))
      (while (re-search-forward "\\w+" nil t)
        (let ((word (match-string 0)))
          (if (string-match-p "\\`[[:ascii:]]+\\'" word)
              (push (downcase word) latin-words)
            (push word non-latin-words)))))
    
    (setq latin-words (sort (delete-dups latin-words) #'string<))
    (setq non-latin-words (sort (delete-dups non-latin-words) #'string<))
    
    (with-current-buffer output-buffer
      (erase-buffer)
      (org-mode)
      (when latin-words
        (insert "* Latin\n")
        (dolist (word latin-words)
          (insert (format "** %s\n" word))))
      
      (when non-latin-words
        (insert "* Non-Latin\n")
        (dolist (word non-latin-words)
          (insert (format "** %s\n" word))))
      
      (goto-char (point-min)))
    
    (switch-to-buffer output-buffer)))

(defun han-character-p (code ranges)
  "Return t if CODE falls within any of the RANGES."
  (let ((found nil))
    (while (and ranges (not found))
	 (let ((start (car (car ranges)))
	       (end (cdr (car ranges))))
	   (if (and (>= code start) (<= code end))
	       (setq found t)
	     (setq ranges (cdr ranges)))))
    found))

(defun extract-han-characters ()
  "Extract Han (CJK Unified Ideographs) characters from text and list them individually."
  (interactive)
  ;; Define Unicode ranges for Han characters within the Basic Multilingual Plane (BMP)
  (let* ((han-ranges
	     '(
	       ;; CJK Unified Ideographs Extension A: U+3400–U+4DBF
	       (#x3400 . #x4DBF)
	       ;; CJK Unified Ideographs: U+4E00–U+9FFF
	       (#x4E00 . #x9FFF)
	       ;; CJK Compatibility Ideographs: U+F900–U+FAFF
	       (#xF900 . #xFAFF)
	       ))
	    (content (if (use-region-p)
			 (buffer-substring-no-properties (region-beginning) (region-end))
		       (buffer-substring-no-properties (point-min) (point-max))))
	    (han-chars (make-hash-table :test 'equal))
	    (output-buffer (get-buffer-create "*Han Characters*")))
    ;; Process content
    (let ((len (length content))
	     (i 0))
	 (while (< i len)
	   (let ((char (aref content i)))
	     ;; Ensure char is a character and within BMP range
	     (when (and (characterp char)
			(<= char #xFFFF)
			(han-character-p char han-ranges))
	       (puthash (char-to-string char) t han-chars)))
	   (setq i (1+ i))))
    ;; Get unique Han characters and sort them
    (let ((han-chars-list (sort (hash-table-keys han-chars) #'string<)))
	 ;; Output to buffer
	 (with-current-buffer output-buffer
	   (erase-buffer)
	   (org-mode)
	   (insert "* Han (CJK Unified Ideographs)\n")
	   (dolist (char han-chars-list)
	     (insert (format "** %s\n" char)))
	   (goto-char (point-min)))
	 (switch-to-buffer output-buffer))))

(defun org-sort-by-pure-headline ()
  "Sort Org entries by their headline content, ignoring priorities, keeping duplicates together."
  (interactive)
  (save-excursion
    (let ((headlines-alist '()))
	;; First, collect all headlines with their positions and cleaned content
	(org-map-entries
	 (lambda ()
	   (let* ((pos (point))
		  (element (org-element-at-point))
		  (raw-headline (org-element-property :raw-value element))
		  (clean-headline (replace-regexp-in-string
				   "\\[#[1-9][0-9]?\\]\\s-*" ""
				   raw-headline)))
	     (push (cons clean-headline pos) headlines-alist)))
	 t nil)

	;; Sort the collected headlines
	(setq headlines-alist
	      (sort headlines-alist
		    (lambda (a b)
		      (string< (car b) (car a)))))

	;; Perform the actual sorting
	(let ((sorted-positions (mapcar #'cdr (reverse headlines-alist))))
	  (org-sort-entries
	   nil ?f
	   (lambda ()
	     (let ((pos (point)))
	       (- (length (member pos sorted-positions))))))))))

(require 'org-queue)
    
(defun org-tag-duplicate-headlines ()
  "Tag duplicate headlines in the current Org buffer with :DUPLICATE: tag.
  Skips tagging if:
  1. The entry's parent (but not the entry itself) contains the SRS drawer
     specified by org-srs-log-drawer-name
  2. The headline is empty (possibly containing only a priority marker)"
  (interactive)
  (save-excursion
    (let ((duplicate-tag "DUPLICATE")
          (headline-map (make-hash-table :test 'equal))
          (modified-count 0))
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (let* ((element (org-element-at-point))
                (title (org-element-property :raw-value element))
                (cleaned-title
                 (replace-regexp-in-string
                  "\\[#[1-9][0-9]?\\]\\s-*" "" title)))
           ;; Only process non-empty headlines
           (unless (string-empty-p (string-trim cleaned-title))
             (push (point-marker)
                   (gethash cleaned-title headline-map '())))))
       t nil)

      (maphash
       (lambda (cleaned-title markers)
         (when (> (length markers) 1)
           (dolist (marker markers)
             (goto-char marker)
             ;; Only tag if org-srs-entry-p doesn't return 'parent
             (let ((entry-status (org-srs-entry-p (point))))
               (when (and (not (eq entry-status 'parent))
                          (not (member duplicate-tag (org-get-tags))))
                 (org-toggle-tag duplicate-tag 'on)
                 (cl-incf modified-count))))))
       headline-map)

      (maphash (lambda (_ markers)
                 (mapc (lambda (m) (set-marker m nil)) markers))
               headline-map)

      (message "Tagged %d headlines as duplicates" modified-count))))

(defun org-remove-duplicate-tags ()
  "Remove all :DUPLICATE: tags from the current Org buffer."
  (interactive)
  (save-excursion
    (let ((count 0))
	(org-map-entries
	 (lambda ()
	   (when (member "DUPLICATE" (org-get-tags))
	     (org-toggle-tag "DUPLICATE" 'off)
	     (cl-incf count)))
	 t nil)
	(message "Removed DUPLICATE tag from %d headlines" count))))

(defun org-entry-is-empty-p ()
  "Return t if current heading has no content or subheaders.
Ignores SCHEDULED/DEADLINE properties and priorities."
  (save-excursion
    (org-back-to-heading t)
    (let ((has-content nil)
	    (current-level (org-outline-level)))
	;; Check for subheaders using org-get-next-sibling
	(save-excursion
	  (outline-next-heading)
	  (while (and (not has-content)
		     (not (org-get-next-sibling))  ; No more siblings at current level
		     (< current-level (org-outline-level)))  ; Still inside our subtree
	    (setq has-content t)))  ; Found a subheader
    
	;; If no subheaders, check for content
	(unless has-content
	  (let ((end (save-excursion
		      (org-end-of-subtree t t)
		      (point))))
	    (forward-line 1)
	    (while (and (not has-content)
		       (< (point) end))
	      (let ((line (buffer-substring-no-properties 
			  (line-beginning-position) 
			  (line-end-position))))
		(unless (or (string-match-p "^\\s-*SCHEDULED:" line)
			   (string-match-p "^\\s-*DEADLINE:" line)
			   (string-match-p "^\\s-*$" line))
		  (setq has-content t)))
	      (forward-line 1))))
	(not has-content))))

(defun org-remove-redundant-duplicates ()
  "Remove duplicate headlines following these rules:
1. Never remove headlines with content or subheaders
2. For groups with only content-free headlines, keep exactly one
3. For mixed groups, remove all content-free headlines"
  (interactive)
  (save-excursion
    (let ((duplicate-groups (make-hash-table :test 'equal))
	    (count 0))
	;; Group duplicates
	(org-map-entries
	 (lambda ()
	   (when (member "DUPLICATE" (org-get-tags))
	     (let* ((element (org-element-at-point))
		    (raw-headline (org-element-property :raw-value element))
		    (cleaned-headline (replace-regexp-in-string
				     "\\[#[1-9][0-9]?\\]\\s-*" ""
				     raw-headline))
		    (is-empty (org-entry-is-empty-p)))
	       (push (cons (point-marker) is-empty)
		     (gethash cleaned-headline duplicate-groups '())))))
	 t nil)
    
	;; Process each group
	(maphash
	 (lambda (cleaned-headline entries)
	   (let ((empty-entries (cl-remove-if-not #'cdr entries))
		 (content-entries (cl-remove-if #'cdr entries)))
	     (cond
	      ((null content-entries)  ; All entries are empty - keep only first one
	       (dolist (entry (cdr empty-entries))
		 (goto-char (car entry))
		 (org-cut-subtree)
		 (cl-incf count)))
	      (t  ; Mixed - remove all empty entries
	       (dolist (entry empty-entries)
		 (goto-char (car entry))
		 (org-cut-subtree)
		 (cl-incf count))))))
	 duplicate-groups)
    
	;; Clean up markers
	(maphash (lambda (_ entries)
		   (dolist (entry entries)
		     (set-marker (car entry) nil)))
		 duplicate-groups)
	(message "Removed %d redundant headlines" count))))

(defun org-update-headlines ()
  "Update duplicate tags and sort entries by clean headline content."
  (interactive)
  (org-remove-duplicate-tags)
  (org-tag-duplicate-headlines)
  (org-remove-redundant-duplicates)
  (org-remove-duplicate-tags)
  (org-tag-duplicate-headlines)
  (org-sort-by-pure-headline)
  (when (require 'org-queue nil t)
	(my-ensure-priorities-and-schedules-for-all-headings)
	(my-reset-and-show-current-outstanding-task)))

;; Define a prefix command for your headlines
(define-prefix-command 'my-headlines-map)
(global-set-key (kbd "C-c h") 'my-headlines-map)

;; Bind your functions to keys under the prefix
(define-key my-headlines-map (kbd "u") 'org-update-headlines)
(define-key my-headlines-map (kbd "e") 'extract-words)
(define-key my-headlines-map (kbd "h") 'extract-han-characters)

(provide 'org-headline-manager)

;;; org-headline-manage.el ends here
