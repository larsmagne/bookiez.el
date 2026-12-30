;;; bookiez.el --- Managing Books  -*- lexical-binding: t; -*-
;; Copyright (C) 2013-2025 Lars Magne Ingebrigtsen

;; Author: Lars Magne Ingebrigtsen <larsi@gnus.org>
;; Keywords: books

;; bookiez.el is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation; either version 2, or (at your
;; option) any later version.

;;; Commentary:

;; bookiez is a library for maintaining a database of books.  It uses
;; various external services for querying ISBNs for data on the books,
;; and also allows using various LLMs to get information about new
;; books from authors you're interested in keeping track of.

;;; Code:

;; (bookiez-display-isbn "9780307596888")

(require 'isbn)
(require 'vtable)
(require 'svg)
(require 'server)
(require 'iso8601)
(require 'query-assistant)
(require 'multisession)
(require 'find-func)
(require 'format-spec)

(defvar bookiez-data-file "~/.emacs.d/bookiez.json"
  "The file where the data will be stored.")

(defvar bookiez-cache "~/.emacs.d/bookiez-cache/"
  "Directory where bookiez will cache cover images.")

(defvar bookiez-last-isbn nil)
(defvar bookiez-books nil)

(defvar bookiez-assistant 'claude
  "What assistant to use.")

(defvar bookiez-barcode-device nil
  "The libinput name of the barcode scanner.")

(defvar bookiez-mark-doubles-as-read nil
  "What to do when entering the same ISBN twice.
Setting this to a non-nil value makes sense if you're using a
scanning device to both enter new books and to mark them as read.")

(defvar bookiez-file "~/.emacs.d/bookiez.data"
  "The file where the data will be stored.
This is not used any more.")

(defun bookiez-set (book slot value)
  ;; Note: Can't remove the :author slot, since it's first.
  (if (null value)
      (progn
	(pop book)
	(while (and (cdr book)
		    (not (eq slot (cadr book))))
	  (setq book (cddr book)))
	;; Remove the entry.
	(when (cdr book)
	  (setcdr book (cdddr book))))
    (if (plist-member book slot)
	(setf (plist-get book slot) value)
      (nconc book (list slot value)))))

(defun bookiez-display-isbn (isbn &optional save)
  (when save
    (message "Querying %s" isbn))
  ;; If we have an EAN that contains the ISBN, then chop off the EAN
  ;; stuff and recompute the ISBN.
  (when (and (= (length isbn) 13)
	     (not (string-match "^978" isbn))) ; ISBN-13
    (setq isbn (isbn-compute (substring isbn 3 12))))
  (setq bookiez-last-isbn isbn)
  (if (or (bookiez-lookup isbn)
	  (= (length isbn) 13)
	  (and (= (length isbn) 10)
	       (equal isbn (isbn-compute (substring isbn 0 9)))))
      (bookiez-display-isbn-1 isbn save)
    ;; If the ISBN is totally invalid, say so before querying.
    (message "Invalid ISBN %s" isbn)
    :invalid-isbn))

(defvar-keymap bookiez-isbn-minor-mode-map
  "a" #'bookiez-add-book-manually
  "i" #'bookiez-add-isbn
  "0" #'bookiez-isbn-number
  "1" #'bookiez-isbn-number
  "2" #'bookiez-isbn-number
  "3" #'bookiez-isbn-number
  "4" #'bookiez-isbn-number
  "5" #'bookiez-isbn-number
  "6" #'bookiez-isbn-number
  "7" #'bookiez-isbn-number
  "8" #'bookiez-isbn-number
  "9" #'bookiez-isbn-number)

(define-minor-mode bookiez-isbn-minor-mode
  "Minor mode to enter books by ISBN.")

(defvar-keymap bookiez-book-mode-map
  "&" #'bookiez-book-goodreads
  "l" #'bookiez
  "q" #'bury-buffer
  "E" #'bookiez-export-html
  "J" #'bookiez-change-jacket
  "u" #'bookiez-change-jacket-from-url
  "j" #'bookiez-query-jacket
  "f" #'bookiez-find-isbn
  "c" #'bookiez-book-edit
  "s" #'bookiez-scan-jacket
  "w" #'bookiez-book-jacket-file)

(define-derived-mode bookiez-book-mode special-mode "Bookiez"
  "Mode to display a book."
  (bookiez-isbn-minor-mode 1))

(defvar bookiez-book-isbn nil)

(defun bookiez-book-goodreads ()
  "Go to the Goodreads for the book."
  (interactive)
  (browse-url
   (format "https://www.goodreads.com/search?q=%s" bookiez-book-isbn)))

(defun bookiez--isbn-lookup (isbn)
  (when-let ((data (isbn-find isbn)))
    (let ((book
	   (list :author (plist-get data :author)
		 :title (plist-get data :title)
		 :isbn isbn
		 :published-date (plist-get data :date)
		 :cover-url (plist-get data :thumbnail)
		 :format "paper"
		 :status "unread"
		 :genres (cl-coerce (seq-take (plist-get data :genres) 2)
				    'vector))))
      (when (plist-get data :series)
	(bookiez-set book :series (plist-get data :series)))
      book)))

(defun bookiez-find-isbn ()
  "Find the correct ISBN for the current book."
  (interactive)
  (let* ((book (bookiez-lookup bookiez-book-isbn))
	 (search (read-string "Search for: "
			      (format "%s %s" (plist-get book :author)
				      (plist-get book :title))))
	 (data (isbn-search-goodreads search)))
    (if (not data)
	(message "Couldn't find anything")
      (bookiez-set book :isbn (car data))
      (when (zerop (length (plist-get book :cover-url)))
	(bookiez-set book :cover-url (cadr data)))
      (bookiez-display-isbn-1 (car data))
      (bookiez-write-database))))

(defun bookiez-display-isbn-1 (isbn &optional save)
  (let ((book (or (bookiez-lookup isbn)
		  (bookiez--isbn-lookup isbn))))
    (if (not book)
	(progn
	  (message "No match for %s" isbn)
	  :not-found)
      (switch-to-buffer "*Bookiez Book*")
      (let ((inhibit-read-only t))
	(erase-buffer)
	(bookiez-book-mode)
	(setq-local bookiez-book-isbn (plist-get book :isbn))
	(insert (plist-get book :author) "\n"
		(plist-get book :title) "\n")
	(when (plist-get book :series)
	  (insert "(" (plist-get book :series) ")\n"))
	(insert "\n")
	(insert "Status " (plist-get book :status) "\n")
	(unless (equal (plist-get book :format) "paper")
	  (insert "Format " (plist-get book :format) "\n"))
	(when (plist-get book :published-date)
	  (insert "Published "
		  (bookiez--format-date (plist-get book :published-date) t)
		  "\n"))
	(when (plist-get book :bought-date)
	  (insert "Bought "
		  (bookiez--format-date (plist-get book :bought-date)) "\n"))
	(when (plist-get book :started-dates)
	  (insert "Started "
		  (mapconcat #'bookiez--format-date 
			     (plist-get book :started-dates) ", ")
		  "\n"))
	(when (plist-get book :read-dates)
	  (insert "Read "
		  (mapconcat #'bookiez--format-date 
			     (plist-get book :read-dates) ", ")
		  "\n"))
	(when (plist-get book :skipped-dates)
	  (insert "Skipped "
		  (mapconcat #'bookiez--format-date 
			     (plist-get book :skipped-dates) ", ")
		  "\n"))	
	(when (isbn-valid-p isbn)
	  (insert "ISBN " (isbn-format isbn) "\n"))
	(when (cl-plusp (length (plist-get book :genres)))
	  (insert (mapconcat
		   (lambda (genre)
		     (buttonize genre (lambda (genre)
					(bookiez-view-genre genre))
				genre))
		   (plist-get book :genres)
		   ", ")
		  "\n"))
	(insert "\n")
	(add-face-text-property (point-min) (point-max) 'vtable)
	(when save
	  (bookiez-add-book book nil nil)
	  (when (isbn-valid-p isbn)
	    (bookiez-cache-image isbn (plist-get book :cover-url))))
	(let ((file (bookiez--cache-file isbn)))
	  (when (file-exists-p file)
	    (insert-image (bookiez--create-image
			   file :max-width 800 :max-height 800))
	    (insert "\n")))
	(goto-char (point-min))
	(setq bookiez-last-isbn nil))
      :found)))

(defun bookiez--create-image (file &rest props)
  (when (file-remote-p file)
    (let ((local (expand-file-name (file-name-nondirectory file)
				   "/tmp/bookiez/")))
      (unless (file-exists-p (file-name-directory local))
	(make-directory (file-name-directory local)))
      (unless (file-exists-p local)
	(copy-file file local))
      (setq file local)))
  (apply #'create-image file nil nil props))

(defun bookiez-change-jacket (file)
  "Change the cover jacket image used for the book."
  (interactive "fFile name of new book jacket: " bookiez-book-mode)
  (copy-file file (bookiez--cache-file bookiez-book-isbn) t)
  (clear-image-cache))

(defun bookiez-change-jacket-from-url (url)
  "Change the cover jacket image used for the book."
  (interactive "sURL of the jacket: " bookiez-book-mode)
  (let ((isbn bookiez-book-isbn))
    (with-current-buffer (url-retrieve-synchronously url)
      (goto-char (point-min))
      (search-forward "\n\n")
      (write-region (point) (point-max) (bookiez--cache-file isbn))
      (kill-buffer (current-buffer))))
  (clear-image-cache))

(defun bookiez-scan-jacket ()
  "Scan an image and use that as the cover of the book."
  (interactive nil bookiez-book-mode)
  (scan-single "/tmp/bookiez.jpg")
  (copy-file "/tmp/bookiez.jpg" (bookiez--cache-file bookiez-book-isbn) t)
  ;;(delete-file "/tmp/bookiez.jpg")
  (clear-image-cache)
  (bookiez-display-isbn-1 bookiez-book-isbn))

(defun bookiez-book-jacket-file ()
  "Copy the file name of the jacket to the kill ring."
  (interactive nil bookiez-book-mode)
  (let ((file (bookiez--cache-file bookiez-book-isbn)))
    (unless (file-exists-p file)
      (user-error "No jacket for %s" bookiez-book-isbn))
    (kill-new file)
    (message "Copied %s" file)))

(defun bookiez-query-jacket (&optional force)
  "Re-download the book jacket."
  (interactive "P" bookiez-book-mode)
  (bookiez--possibly-read-database)
  (let ((book (bookiez-lookup bookiez-book-isbn)))
    (if (and (plist-get book :cover-url)
	     force)
	(progn
	  (bookiez-cache-image (plist-get book :isbn)
			       (plist-get book :cover-url) t)
	  (bookiez-display-isbn-1 bookiez-book-isbn)
          (clear-image-cache))
      (unless (isbn-valid-p bookiez-book-isbn)
	(user-error "Invalid ISBN %s; can't look up" bookiez-book-isbn))
      (cl-loop for isbn in (cons bookiez-book-isbn
				 ;; There may be other ISBNs for
				 ;; this book where there is a cover.
				 (delete
				  bookiez-book-isbn
				  (isbn-isbns-librarything bookiez-book-isbn)))
	       while
	       (not
		(cl-loop
		 for cover in (isbn-covers isbn)
		 when
		 (y-or-n-p
		  (format
		   "Use this: %s"
		   (with-current-buffer (url-retrieve-synchronously cover)
		     (goto-char (point-min))
		     (and (search-forward "\n\n" nil t)
			  (propertize
			   " "
			   'display (create-image
				     (buffer-substring (point) (point-max))
				     nil t
				     :max-height 400
				     :max-width 400))))))
		 return
		 (progn
		   (bookiez-set book :cover-url cover)
		   (unless (equal isbn bookiez-book-isbn)
		     (bookiez-set book :cover-isbn isbn))
		   t))))
      (bookiez-write-database)
      (if (and (cl-plusp (length (plist-get book :cover-url)))
	       (isbn-valid-p bookiez-book-isbn))
	  (bookiez-cache-image bookiez-book-isbn (plist-get book :cover-url) t)
	(message "Unable to find cover image for %s" bookiez-book-isbn))
      (clear-image-cache)
      (bookiez-display-isbn-1 bookiez-book-isbn))))

(defun bookiez-book-edit ()
  "Edit the book data in the current buffer."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((isbn bookiez-book-isbn))
    (cl-loop for book in bookiez-books
	     when (equal isbn (plist-get book :isbn))
	     do (let ((author (read-string "New author name: "
					   (plist-get book :author)))
		      (title (read-string "New book title: "
					  (plist-get book :title))))
		  (bookiez-set book :author author)
		  (bookiez-set book :title title)))
    (bookiez-write-database)
    (bookiez-display-isbn-1 isbn)))

(defun bookiez-lookup (isbn)
  (cl-loop for book in bookiez-books
	   when (equal isbn (plist-get book :isbn))
	   return book))

(defun bookiez-play (name)
  (let ((file (format "%s/assets/%s"
		      (file-name-directory (find-library-name "bookiez.el"))
		      name)))
    (when (file-exists-p file)
      (call-process "amixer" nil nil nil "-c" "0" "set" "Speaker" "100%")
      (start-process "*mpg*" nil "mpg123" "-a" "hw:0" "-n" "10" file))))

(defun bookiez-add-ebook-manually ()
  "Add an ebook manually (by typing in author name and title)."
  (interactive)
  (bookiez-add-book-manually "ebook"))

(defun bookiez-add-audiobook-manually ()
  "Add an aubio book manually (by typing in author name and title)."
  (interactive)
  (bookiez-add-book-manually "audiobook"))

(defvar bookiez-author-history nil)

(defvar bookiez--unknown-isbn -4000)

(defun bookiez--authors ()
  (sort (seq-uniq (mapcar (lambda (book)
			    (plist-get book :author))
			  bookiez-books))
	#'string<))

(defun bookiez-add-book-manually (&optional format)
  (interactive)
  (let ((author (completing-read
		 (if (equal format "ebook") "Ebook author: " "Author: ")
		 (bookiez--authors)
		 nil nil nil 'bookiez-author-history))
	(title (read-string "Title: "))
	(date nil)
	(isbn bookiez-last-isbn)
	(thumb nil))
    (unless isbn
      (when-let ((match (isbn-search-goodreads (concat author " " title))))
	(when (y-or-n-p (format "Is this %s? " (car match)))
	  (setq isbn (car match)
		thumb (cadr match)))))
    (if (not isbn)
	(setq isbn (read-string "ISBN: "))
      (when-let ((b (bookiez--isbn-lookup isbn)))
	(setq date (plist-get b :published-date))))
    ;; If we have no ISBN, then use a fake one.
    (when (zerop (length isbn))
      (let ((table (make-hash-table :test #'equal)))
	(dolist (book bookiez-books)
	  (setf (gethash (plist-get book :isbn) table) t))
	(while (gethash (format "%s" bookiez--unknown-isbn) table)
	  (cl-decf bookiez--unknown-isbn))
	(setq isbn (format "%s" bookiez--unknown-isbn))))
    (bookiez-add-book (list :author author
			    :title title
			    :isbn isbn
			    :published-date date
			    :cover-url thumb)
		      format (y-or-n-p "Book read? "))
    (when (isbn-valid-p isbn)
      (bookiez-cache-image isbn thumb))
    (setq bookiez-last-isbn nil)
    (bookiez-refresh-buffer)))

(defvar bookiez-books nil)

(defun bookiez-add-book (new-book format read)
  (bookiez--possibly-read-database)
  (let ((do-insert t)
	(update-read nil))
    (cl-loop for book in bookiez-books
	     when (or (equal (plist-get new-book :isbn) (plist-get book :isbn))
		      (and (equal (plist-get new-book :author)
				  (plist-get book :author))
			   (equal (plist-get new-book :title)
				  (plist-get book :author))))
	     do
	     (message "%s/%s (%s) already exists in the database%s"
		      (plist-get new-book :author)
		      (plist-get new-book :title)
		      (plist-get new-book :isbn)
		      (if (and bookiez-mark-doubles-as-read
			       (setq update-read book))
			  "; marking as read"
			""))
	     (setq do-insert nil))
    (cond
     (do-insert
      (bookiez-set new-book :format (or format "paper"))
      (bookiez-set new-book :status (if read "read" "unread"))
      (bookiez-set new-book :bought-date (format-time-string "%Y-%m-%d"))
      (push new-book bookiez-books)
      (bookiez-write-database))
     (update-read
      (bookiez-set update-read :read-dates
		   (seq-concatenate 'vector
				    (plist-get update-read :read-dates)
				    (vector (format-time-string "%Y-%m-%d"))))
      (bookiez-set update-read :status "read")
      (bookiez-write-database)))))

(defvar bookiez--database-timestamp nil)

(defun bookiez--possibly-read-database ()
  ;; Convert the old database file to the new; if needed.
  (when (and (file-exists-p bookiez-file)
	     (not (file-exists-p bookiez-data-file)))
    (setq bookiez-books (bookiez-read-old-database))
    (setq bookiez-books (bookiez--convert-to-json))
    (bookiez--write-data bookiez-books))
  ;; Then check whether to read the database file.
  (when (or (null bookiez-books)
	    (null bookiez--database-timestamp)
	    (time-less-p bookiez--database-timestamp
			 (file-attribute-modification-time
			  (file-attributes bookiez-data-file))))
    (bookiez-read-database)
    (setq bookiez--database-timestamp
	  (file-attribute-modification-time
	   (file-attributes bookiez-data-file)))))

(defun bookiez-read-database ()
  (setq bookiez-books nil)
  (when (file-exists-p bookiez-data-file)
    (let ((coding-system-for-read 'utf-8))
      (with-temp-buffer
	(insert-file-contents bookiez-data-file)
	(setq bookiez-books 
	      (cl-coerce (json-parse-buffer :object-type 'plist) 'list))))))

(defun bookiez-write-database ()
  (bookiez--write-data bookiez-books)
  (setq bookiez--database-timestamp
	(file-attribute-modification-time (file-attributes bookiez-data-file))))

(defun bookiez ()
  "List the books in the bookiez database."
  (interactive)
  (when (and bookiez-barcode-device
	     (not (process-live-p libinput--process)))
    (bookiez--start-libinput))
  (bookiez--possibly-read-database)
  (switch-to-buffer "*Bookiez*")
  (bookiez-mode)
  (if (not bookiez-books)
      (message "Empty database; add some books with the `i' command")
    (bookiez-display-authors)))

(defvar-keymap bookiez-mode-map
  :parent vtable-map
  "RET" #'bookiez-show-author
  "l" #'bookiez-list
  "q" #'bury-buffer
  "G" #'bookiez-list-genres
  "a" #'bookiez-add-book-manually
  "&" #'bookiez-goodreads
  "c" #'bookiez-edit-author
  "SPC" #'bookiez-toggle-tracking
  "n" #'bookiez-search-tracked-authors
  "g" #'bookiez-refresh-buffer
  "E" #'bookiez-export-html
  "e" #'bookiez-add-ebook-manually)

(defun bookiez-goodreads ()
  "Go to the Goodreads for the author."
  (interactive)
  (browse-url
   (format "https://www.goodreads.com/search?q=%s"
	   (nth 2 (vtable-current-object)))))

(define-multisession-variable bookiez-tracked-authors nil)

(defun bookiez-display-authors ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (bookiez-mode)
    (setq truncate-lines t)
    (let* ((table
	    (make-vtable
	     :columns '((:name "Tracked" :min-width 6)
			(:name "Books" :min-width 6)
			(:name "Author" :max-width 60))
	     :getter
	     (lambda (object column table)
	       (pcase (vtable-column table column)
		 ("Tracked"
		  (if (car object) "✴️" ""))
		 (_
		  (elt object column))))
	     :objects-function #'bookiez--overview-entries
	     :keymap bookiez-mode-map)))
      ;; This may not exist in all vtable versions.
      (when (fboundp 'vtable-comparitor)
	(setf (vtable-comparitor table)
	      (lambda (o1 o2)
		(equal (nth 2 o1) (nth 2 o2))))))))

(defun bookiez--overview-entries (&optional books)
  (let ((tracked (multisession-value bookiez-tracked-authors))
	(authors (make-hash-table :test #'equal)))
    (dolist (book (or books bookiez-books))
      (dolist (author (split-string (plist-get book :author) ", "))
	(cl-incf (gethash author authors 0))))
    (sort
     (sort
      (let ((res nil))
	(maphash (lambda (k v)
		   (push (list (member k tracked) v k)
			 res))
		 authors)
	res)
      (lambda (a1 a2)
	(string< (caddr a1) (caddr a2))))
     (lambda (e1 e2)
       (string< (bookiez--author-sort-key (nth 2 e1))
		(bookiez--author-sort-key (nth 2 e2)))))))

(defun bookiez-mark-as-skipped ()
  "Mark the book under point as skipped."
  (interactive)
  (bookiez-mark-as-read nil "skipped"))

(defun bookiez-mark-as-ongoing ()
  "Mark the book under point as being in the process of being read."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
      (bookiez-set book :started-dates
		   (seq-concatenate 'vector (plist-get book :started-dates)
				    (vector (format-time-string "%Y-%m-%d")))))
  (bookiez-mark-as-read t "reading"))

(defun bookiez-unmark-as-ongoing (new-status)
  "Unmark the book under point as being in the process of being read."
  (interactive (list (completing-read "New status: " '("read" "unread"))))
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
      (bookiez-set book :started-dates nil))
  (bookiez-mark-as-read t new-status))

(defun bookiez-jump-to-ongoing ()
  "Jump to the book being read.
If there are several, visit each one in turn."
  (interactive)
  (let* ((start (point))
	 (found nil)
	 (book (vtable-current-object))
	 (start-book book)
	 (next 2))
    (if (and book
	     (equal (plist-get book :status) "reading"))
	;; We're on a "reading" book, so find the next one.
	(forward-line 1)
      ;; Otherwise, find the first one.
      (goto-char (point-min)))
    (while (and (not found)
		(> next 0))
      (while (and (setq book (vtable-current-object))
		  (not found))
	(if (equal (plist-get book :status) "reading")
	    (setq found t)
	  (forward-line 1)))
      (when (not found)
	(goto-char (point-min)))
      (cl-decf next))
    (if found
	(unless (equal book start-book)
	  (push-mark start))
      (message "No book marked as being read")
      (goto-char start))))

(defun bookiez-mark-as-wishlist ()
  "Mark the book under point as a wishlist item.
I.e., this is a book that you haven't actually got yet, but plan
on getting."
  (interactive)
  (bookiez-mark-as-read nil "wishlist"))

(defun bookiez-mark-as-bought ()
  "Mark the wishlist book under point as bought."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (user-error "No book on the current line"))
    (unless (equal (plist-get book :status) "wishlist")
      (user-error "Not a wishlist item under point"))
    (bookiez-set book :status "bought")
    (bookiez-write-database)
    (vtable-update-object (vtable-current-table) book book)))

(defun bookiez-mark-as-read (&optional unknown-date new-status)
  "Mark the book under point as read.
If given a prefix, don't mark it read on a specific date."
  (interactive "P")
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    (unless unknown-date
      (bookiez-set book :read-dates
		   (seq-concatenate 'vector (plist-get book :read-dates)
				    (vector (format-time-string "%Y-%m-%d")))))
    (bookiez-set book :status (or new-status "read"))
    (bookiez-write-database)
    (vtable-update-object (vtable-current-table) book book)
    (message "Marked %s as %s" (plist-get book :title)
	     (or new-status "read"))))

(defun bookiez-mark-as-unread ()
  "Mark the book under point as unread."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    ;; Remove the previous data (if any) and mark as unread.
    (bookiez-set book :read-dates nil)
    (bookiez-set book :status "unread")
    (bookiez-write-database)
    (vtable-update-object (vtable-current-table) book book)
    (message "Marked %s as unread" (plist-get book :title))))

(defun bookiez-clear-bought-date ()
  "Clear the bought date from the book under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    (bookiez-set book :bought-date nil)
    (bookiez-write-database)
    (vtable-update-object (vtable-current-table) book book)
    (message "Cleared bought date for %s" (plist-get book :title))))

(defun bookiez-query-published-date ()
  "Query the published for the book under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    (unless (isbn-valid-p (plist-get book :isbn))
      (error "Invalid ISBN %s" (plist-get book :isbn)))
    (let ((data (bookiez--isbn-lookup (plist-get book :isbn))))
      (unless (plist-get data :published-date)
	(error "No published date"))
      (bookiez-set book :published-date
		   (plist-get data :published-date))
      (bookiez-write-database)
      (vtable-update-object (vtable-current-table) book book)
      (message "Update published date to %s"
	       (plist-get data :published-date)))))

(defun bookiez-mark-as-hidden ()
  "Mark the book under point as hidden."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    (bookiez-set book :hidden t)
    (bookiez-write-database)
    (message "Marked %s as hidden" (plist-get book :title))))

(defun bookiez-delete-cover ()
  "Delete the cover of the book under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (unless book
      (error "No book on the current line"))
    (let ((file (bookiez--cache-file (plist-get book :isbn))))
      (when (file-exists-p file)
	(delete-file file))
      (bookiez-set book :cover-url nil)
      (bookiez-write-database)
      (vtable-update-object (vtable-current-table) book book)
      (message "Deleted the %s cover" (plist-get book :title)))))

(defun bookiez-author-delete-book ()
  "Delete the book under point."
  (interactive)
  (let ((book (vtable-current-object)))
    (unless book
      (user-error "No book on the current line"))
    (unless (yes-or-no-p (format "Really delete %s: %s? "
				 (plist-get book :author)
				 (plist-get book :title)))
      (user-error "Aborting"))
    (setq bookiez-books (delq book bookiez-books))
    (bookiez-write-database)
    (vtable-remove-object (vtable-current-table) book)
    (message "Removed %s: %s" (plist-get book :author)
	     (plist-get book :title))))

(defun bookiez-toggle-tracking ()
  "Toggle whether to track the author under point.
(A \"tracked author\" is an author you want to keep track of --
for instance, being notified when they publish a new book."
  (interactive)
  (let* ((object (vtable-current-object))
	 (author (nth 2 object)))
    (setf (car object) (not (car object)))
    (setf (multisession-value bookiez-tracked-authors)
	  (delete author (multisession-value bookiez-tracked-authors)))
    (when (car object)
      (push author (multisession-value bookiez-tracked-authors)))
    (vtable-update-object (vtable-current-table) object object)))

(defvar-keymap bookiez-search-mode-map
  "q" #'bury-buffer
  "&" #'bookiez-search-goodreads
  "b" #'bookiez-search-bookshop
  "u" #'bookiez-search-biblio)

(defun bookiez-search-tracked-authors (year)
  "Search for new books from all tracked authors that are newer than YEAR."
  (interactive "nSearch for book never than year: ")
  (switch-to-buffer "*Bookiez Search*")
  (let ((inhibit-read-only t)
	data comments)
    (erase-buffer)
    (bookiez-search-mode)
    (if (eq bookiez-assistant 'perplexity)
	(dolist (author (multisession-value bookiez-tracked-authors))
	  (message "Querying %s..." author)
	  (cl-destructuring-bind (adata acomments)
	      (bookiez-query-assistant-author
	       author
	       (format "Only include books that are published after %s. If there are no books from this author published after %s, don't output anything."
		       year year))
	    (setq data (append data adata)
		  comments (append comments acomments))))
      (cl-multiple-value-setq (data comments)
	(bookiez-query-assistant-author
	 (multisession-value bookiez-tracked-authors)
	 (format "Only include books that are published after %s. If there are no books from this author published after %s, don't output anything."
		 year year))))
    (clear-minibuffer-message)
    (when data
      (make-vtable
       :row-colors '("#404040" "#202020")
       :divider-width 2
       :columns '((:name "Author" :primary t)
		  (:name "Year" :max-width 10)
		  (:name "Title" :max-width 40)
		  (:name "Comment"))
       :objects (mapcar (lambda (b)
			  (list (nth 0 b) (nth 2 b) (nth 1 b) (nth 3 b)))
			data)
       :keymap bookiez-search-mode-map))
    (goto-char (point-max))
    (insert "\n")
    (dolist (comment (delete "" comments))
      (let ((start (point)))
	(insert comment "\n\n")
	(save-restriction
	  (narrow-to-region start (point))
	  (fill-region (point-min) (point-max)))))
    (goto-char (point-min))))

(defun bookiez-edit-author (name new-name)
  "Edit the author name under point."
  (interactive (list (nth 2 (vtable-current-object))
		     (read-string "New name: "
				  (nth 2 (vtable-current-object)))))
  (bookiez--possibly-read-database)
  (cl-loop for book in bookiez-books
	   for authors = (split-string (plist-get book :author) ", ")
	   when (member name authors)
	   do (let ((new-list (delete name authors)))
		(push new-name new-list)
		(bookiez-set book :author (string-join new-list ", "))))
  (bookiez-write-database)
  (forward-line 1)
  (when (eobp)
    (forward-line -2))
  (vtable-revert-command))

(defun bookiez-add-isbn (isbn)
  "Add the book with ISBN to the database."
  (interactive "sISBN of book: ")
  ;; Allow people to paste in ISBNs that are formatted with dashes and
  ;; whatever, but clean out all non-ISBN characters.
  (setq isbn (replace-regexp-in-string "[^0-9X]" "" isbn))
  (let ((buffer (current-buffer)))
    (bookiez-display-isbn isbn t)
    (with-current-buffer buffer
      (when (eq major-mode 'bookiez-list-mode)
	(bookiez-refresh-buffer)))))

(defvar-keymap bookiez-list-mode-map
  :parent vtable-map
  "RET" #'bookiez-author-display-book
  "l" #'bookiez
  "E" #'bookiez-export-html
  "A" #'bookiez-author-display-author
  "&" #'bookiez-author-goodreads
  "t" #'bookiez-author-capitalize-title
  "c" #'bookiez-author-edit-book
  "C" #'bookiez-author-edit-all-data
  "o" #'bookiez-mark-as-ongoing
  "O" #'bookiez-jump-to-ongoing
  "r" #'bookiez-mark-as-read
  "u" #'bookiez-mark-as-unread
  "k" #'bookiez-mark-as-skipped
  "w" #'bookiez-mark-as-wishlist
  "b" #'bookiez-mark-as-bought
  "DEL" #'bookiez-author-delete-book
  "G" #'bookiez-list-genres
  "z" #'bookiez-edit-genres
  "Z" #'bookiez-copy-previous-genres
  "s" #'bookiez-author-search
  "n" #'bookiez-author-search-new-books
  "m" #'bookiez-author-search-missing-books
  "q" #'bury-buffer
  "e" #'bookiez-add-ebook-manually
  "B" #'bookiez-add-audiobook-manually
  "g" #'bookiez-refresh-buffer)

(define-derived-mode bookiez-mode special-mode "Bookiez"
  "Mode for bookiez mode buffers."
  (setq truncate-lines t)
  (bookiez-isbn-minor-mode 1))

(defun bookiez-refresh-buffer ()
  "Regenerate the table in the current buffer."
  (interactive)
  ;; Ensure we're in a table.
  (when (and (not (vtable-current-table))
	     (not (bobp)))
    (forward-line -1))
  (if (not (vtable-current-table))
      (message "Nothing to refresh here"))
  (let ((point (point)))
    (vtable-revert-command)
    (unless (fboundp 'vtable-comparitor)
      (goto-char point))))

(defun bookiez-next-list ()
  "Choose the next author from the *Bookiez* buffer."
  (interactive)
  (unless (get-buffer "*Bookiez*")
    (user-error "No *Bookiez* buffer exists"))
  (let ((current (current-buffer))
	author)
    (set-buffer (get-buffer "*Bookiez*"))
    (forward-line 1)
    (setq author (nth 2 (vtable-current-object)))
    (set-buffer current)
    (bookiez-show-author author)))

(defun bookiez-isbn-number ()
  "Add ISBN from the numbers entered."
  (interactive)
  (let ((chars (list (elt (this-command-keys) 0))))
    (cl-loop for char = (read-char (format "ISBN: %s-"
					   (seq-into chars 'string)))
	     while (not (equal char ?\r))
	     do (setq chars (nconc chars (list char))))
    (bookiez-add-isbn (seq-into chars 'string))))

(define-derived-mode bookiez-list-mode special-mode "Bookiez"
  "Mode to display books."
  (setq truncate-lines t)
  (bookiez-isbn-minor-mode 1))

(defun bookiez-show-author (author)
  "Show the data for AUTHOR."
  (interactive (list (nth 2 (vtable-current-object))))
  (switch-to-buffer "*Bookiez Author*")
  (let ((inhibit-read-only t))
    (erase-buffer)
    (bookiez-list-mode)
    (make-vtable
     :row-colors '("#404040" "#202020")
     :divider-width 2
     ;:column-colors '("#404040" "#202020")
     :columns '((:name "Cover")
		(:name "Format")
		(:name "Status")
		(:name "Published" :primary t :width 5)
		(:name "Bought" :width 5)
		(:name "Read" :min-width 12)
		(:name "Title" :min-width 40)
		(:name "Series" :min-width 40))
     :objects-function (lambda ()
			 (bookiez--author-books author))
     :getter #'bookiez--get-book-data
     :formatter #'bookiez--formatter
     :keymap bookiez-list-mode-map)))

(defun bookiez--author-books (author)
  (seq-filter (lambda (book)
		(member author
			(split-string (plist-get book :author) ", ")))
	      bookiez-books))

(defun bookiez-author-display-author ()
  "Display the author of the book under point."
  (interactive)
  (let ((author (plist-get (vtable-current-object) :author)))
    (when (string-search ", " author)
      (setq author (completing-read "Multiple authors: "
				    (split-string author ", ")
				    nil t)))
    (bookiez-show-author author)))

(defun bookiez-author-search ()
  "Search for books by the author under point."
  (interactive)
  (bookiez-search-author (plist-get (vtable-current-object) :author)))

(defun bookiez-author-search-new-books ()
  "Search for new books by the author under point."
  (interactive)
  (let ((author (plist-get (vtable-current-object) :author)))
    (bookiez-search-author-new-books
     author
     (cl-loop for book in bookiez-books
	      when (and (member author
				(split-string (plist-get book :author) ", "))
			(plist-get book :published-date))
	      maximize (string-to-number
			(substring (plist-get book :published-date) 0 4))))))

(defun bookiez-author-search-missing-books ()
  "Search for missing books by the author under point."
  (interactive)
  (let ((author (plist-get (vtable-current-object) :author)))
    (cl-destructuring-bind (data comments)
      (bookiez-query-assistant-author
       author
       (concat
	"\n\nDo not include books from this list: \n\n"
	(string-join
	 (cl-loop for book in bookiez-books
		  when (member author
			       (split-string (plist-get book :author) ", "))
		  collect (format "Do not include \"%s\". "
				  (replace-regexp-in-string
				   " (.*)\\'" "" (plist-get book :title))))
	 "\n ")
	;; Apparently, something like this is needed to make it shut up
	;; about what it's excluding.
	"\n\n That is, if a book appeared on the preceding list, do not "
	"include that in your output.  You do not need to mention that "
	"you've excluded these books. \n\nThe titles above may be approximate -- don't include books that have very similar-sounding names, either.  After excluding books from the list, very few (or even no) books may remain, and that's fine.  You do not need to mention anything about your reasoning process.  "))
      (unless data
	(error "No data for %s" author))
      (let ((books (cl-loop for book in bookiez-books
			    when (equal (plist-get book :author) author)
			    collect book)))
	;; The LLMs will return data containing the books we asked
	;; them to exclude, anyway, so do some filtering.
	(setq data
	      (cl-loop
	       for elem in data
	       for title = (bookiez--title-normalize (cadr elem))
	       unless (cl-loop for book in books
			       for tit = (bookiez--title-normalize
					  (plist-get book :title))
			       for len = (min (length tit) (length title))
			       when (or
				     (equal title tit)
				     (equal (substring title 0 len)
					    (substring tit 0 len)))
			       return t)
	       collect elem)))
      (bookiez--search-author-render data comments))))

(defun bookiez--title-normalize (title)
  (downcase (replace-regexp-in-string "\\`\\(the \\|a \\|an \\)" "" title)))

(defun bookiez-list (&optional selector)
  "List all the books."
  (interactive)
  (bookiez--possibly-read-database)
  (switch-to-buffer "*Bookiez List*")
  (let ((inhibit-read-only t))
    (erase-buffer)
    (bookiez-list-mode)
    (make-vtable
     :row-colors '("#202020" "#000000")
     :columns '((:name "Format")
		(:name "Status")
		(:name "Read" :min-width 12)
		(:name "Author" :max-width 25)
		(:name "Title" :max-width 40)
		(:name "Series" :max-width 30))
     :objects-function (or selector (lambda () bookiez-books))
     :getter #'bookiez--get-book-data
     :formatter #'bookiez--formatter
     :keymap bookiez-list-mode-map)))

(defun bookiez--format-date (date &optional shorten)
  ;; If a book is registered on Jan 1, it usually means we don't
  ;; actually have the date.
  (cond
   ((and shorten
	 (length= date 10)
	 (equal (substring date 4) "-01-01"))
    (substring date 0 4))
   ((length= date 10)
    (string-clean-whitespace
     (format-time-string
      "%b %e, %Y"
      (encode-time (decoded-time-set-defaults (iso8601-parse-date date))))))
    (t
     date)))
	
(defun bookiez--formatter (value column table)
  (propertize
   (pcase (vtable-column table column)
     ("Read"
      (if (equal value "")
	  ""
	(bookiez--format-date value)))
     ("Published"
      (if (equal value "")
	  ""
	(substring value 0 4)))
     ("Bought"
      (cond
       ((null value)
	"")
       ((< (length value) 4)
	value)
       (t
	(substring value 0 4))))
     (_
      value))
   'face 'vtable))

(defun bookiez--get-book-data (book column table)
  (pcase (vtable-column table column)
    ("Format"
     (pcase (plist-get book :format)
       ("paper" "📖")
       ("ebook" "📄")
       ("audiobook" "🎧")))
    ("Status"
     (cond ((equal (plist-get book :status) "unread")
	    "📕")
	   ((equal (plist-get book :status) "skipped")
	    "🖐️")
	   ((equal (plist-get book :status) "wishlist")
	    "✨")
	   ((equal (plist-get book :status) "reading")
	    "🕯️")
	   (t
	    "📗")))
    ("Published"
     (or (plist-get book :published-date) ""))
    ("Bought"
     (or (plist-get book :bought-date) ""))
    ("Read"
     (or (elt (plist-get book :read-dates) 0) ""))
    ("Author"
     (plist-get book :author))
    ("Title"
     (plist-get book :title))
    ("Series"
     (or (plist-get book :series) ""))
    ("Year"
     (plist-get book :year))
    ("Type"
     (plist-get book :type))
    ("Cover"
     (let ((file (bookiez--cache-file (plist-get book :isbn))))
       (propertize "*" 'display 
		   (if (file-exists-p file)
		       (bookiez--create-image file :height 150 :max-width 150)
		     (let ((svg (svg-create 60 100)))
		       (svg-rectangle svg 0 0 60 100 :fill "#202020")
		       (svg-image svg))))))))

(defun bookiez-author-display-book ()
  "Display the book under point."
  (interactive)
  (bookiez-display-isbn-1 (plist-get (vtable-current-object) :isbn)))

(defun bookiez-author-goodreads ()
  "Go to the Goodreads for the book."
  (interactive)
  (browse-url
   (format "https://www.goodreads.com/search?q=%s"
	   (plist-get (vtable-current-object) :isbn))))

(defun bookiez-author-edit-book ()
  "Edit the author/book name under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let* ((book (vtable-current-object))
	 (author (read-string "New author name: " (plist-get book :author)))
	 (title (read-string "New book title: " (plist-get book :title))))
    (bookiez-set book :author author)
    (bookiez-set book :title title)
    (bookiez-write-database)
    (bookiez--update-line book)))

(defun bookiez-author-capitalize-title ()
  "Capitalize the title under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let* ((book (vtable-current-object)))
    (bookiez-set book :title (bookiez--capitalize (plist-get book :title)))
    (bookiez-write-database)
    (bookiez--update-line book)))

(defun bookiez--update-line (book)
  (let ((column (vtable-current-column)))
    (vtable-update-object (vtable-current-table) book book)
    (vtable-goto-column column)))

(defvar bookiez--short-words
  '("a" "an" "the" "and" "or" "nor" "for" "but" "so" "yet"
    "to" "of" "by" "at" "for" "but" "in" "with" "has" "de" "von"
    "vs" "vs." "is" "on" "from")
  "Words to downcase in titles.")

(defun bookiez--capitalize (string)
  (let ((words (split-string string nil t)))
    (with-syntax-table text-mode-syntax-table
      (string-join
       (cons
	(capitalize (car words))
	(cl-loop for word in (cdr words)
		 for last = (car (last words))
		 collect (if (and (member (downcase word) bookiez--short-words)
				  (not (eq word last)))
			     (downcase word)
			   (capitalize word))))
       " "))))

(defun bookiez-author-edit-all-data ()
  "Edit all the data of the book under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    ;; First edit simple slots.
    (cl-loop for slot in '( :author :title :isbn :published-date :bought-date
			    :cover-url :format)
	     do (bookiez-set
		 book slot
		 (let ((string
			(read-string
			 (format "%s: "
				 (capitalize (substring (symbol-name slot) 1)))
			 (plist-get book slot))))
		   (if (zerop (length string))
		       nil
		     string))))
    ;; Then edit vector slots.
    (cl-loop for slot in '( :read-dates)
	     do (bookiez-set
		 book slot
		 (let ((string
			(read-string
			 (format "%s: "
				 (capitalize (substring (symbol-name slot) 1)))
			 (string-join (plist-get book slot) ", "))))
		   (if (zerop (length string))
		       nil
		     (cl-coerce (split-string string ", ") 'vector)))))
    ;; Refresh the cache.
    (when (isbn-valid-p (plist-get book :isbn))
      (when-let ((urls (isbn-covers (plist-get book :isbn))))
	(bookiez-set book :cover-url (car urls))
	(bookiez-cache-image (plist-get book :isbn) (car urls))))
    (bookiez-write-database)
    (bookiez-refresh-buffer)))

(defun bookiez-fill-isbn ()
  "Query for ISBN for books that lack it."
  (cl-loop with data
	   for book in bookiez-books
	   for isbn = (plist-get book :isbn)
	   for string = (format "%s %s" (plist-get book :author)
				(plist-get book :title))
	   when (and (not (isbn-valid-p isbn))
		     (y-or-n-p (format "Query %s? " string))
		     (setq data (isbn-search-goodreads string))
		     (car data))
	   do
	   (bookiez-set book :isbn (car data))
	   (when (zerop (length (plist-get book :cover-url)))
	     (bookiez-set book :cover-url (cadr data))))
  (bookiez-write-database))

(defun bookiez-missing-isbn ()
  (pop-to-buffer "*missing*")
  (erase-buffer)
  (cl-loop for book in bookiez-books
	   for isbn = (plist-get book :isbn)
	   for string = (format "%s %s" (plist-get book :author)
				(plist-get book :title))
	   when (not (isbn-valid-p isbn))
	   do (insert string "\n")))

(defun bookiez-fill-image-cache ()
  (cl-loop for book in bookiez-books
	   do (when (isbn-valid-p (plist-get book :isbn))
		(bookiez-cache-image (plist-get book :isbn)
				     (plist-get book :cover-url)))))

(defun bookiez--cache-file (isbn)
  (expand-file-name (concat isbn ".jpg") bookiez-cache))

(defun bookiez-cache-image (isbn url &optional force)
  (unless (file-exists-p bookiez-cache)
    (make-directory bookiez-cache))
  (let ((file (bookiez--cache-file isbn)))
    (when (and (or force (not (file-exists-p file)))
	       url
	       (string-match "\\`http" url))
      (when-let ((buf (ignore-errors (url-retrieve-synchronously url))))
	(with-current-buffer buf
	  (goto-char (point-min))
	  (when (and (search-forward "\n\n" nil t)
		     (not (re-search-forward "<div\\b" nil t))
		     (not (eobp)))
	    (write-region (point) (point-max) file))
	  (kill-buffer (current-buffer)))))))

(defun bookiez-query-covers (&optional from)
  (cl-loop with started = (not from)
	   for book in bookiez-books
	   for url = (plist-get book :cover-url)
	   when (equal (plist-get book :title) from)
	   do (setq started t)
	   when (and (isbn-valid-p (plist-get book :isbn))
		     started
		     (or (not url)
			 (not (string-match "\\`http" url))
			 (string-match "bks[0-9]+.books.google.com" url)))
	   do (message "Querying %s" (plist-get book :title))
	   (when-let ((urls (isbn-covers (plist-get book :isbn))))
	     (bookiez-set book :cover-url (car urls))))
  (bookiez-write-database))

(defun bookiez-fill-dates ()
  (let ((isbn-lookup-types '(goodreads)))
    (cl-loop for book in bookiez-books
	     for isbn = (plist-get book :isbn)
	     when (isbn-valid-p isbn)
	     do
	     (message "Querying %s" (plist-get book :title))
	     (when-let ((data (isbn-find isbn)))
	       (when (plist-get data :date)
		 (bookiez-set book :published-date (plist-get data :date))
		 (message "Date for %s is %s" (plist-get book :title)
			  (plist-get book :date))))
	     (sleep-for 2)))
  (bookiez-write-database))

(defvar bookiez-goodreads-data (make-hash-table :test #'equal))

(defun bookiez-get-goodreads-data ()
  (let ((isbn-lookup-types '(goodreads)))
    (cl-loop for i from 1
	     for book in bookiez-books
	     for isbn = (plist-get book :isbn)
	     when (isbn-valid-p isbn)
	     do
	     (message "Querying %d %s" i (plist-get book :title))
	     (when-let ((data (isbn-find isbn)))
	       (setf (gethash isbn bookiez-goodreads-data) data))
	     (sleep-for 2))))

(defun bookiez--lookup-goodreads-genres (isbn)
  (let ((isbn-lookup-types '(goodreads)))
    (when-let ((data (isbn-find isbn)))
      (plist-get data :genres))))

(defun bookiez-get-goodreads-genres ()
  (cl-loop for i from 1
	   for book in bookiez-books
	   for isbn = (plist-get book :isbn)
	   when (isbn-valid-p isbn)
	   do
	   (message "Querying %d %s" i (plist-get book :title))
	   (when-let ((genres (bookiez--lookup-goodreads-genres isbn)))
	     (bookiez-set book :genres
			  (cl-coerce (seq-take genres 2) 'vector)))
	   (sleep-for 2)))

(defun bookiez-list-duplicate-isbn ()
  (pop-to-buffer "*duplicates*")
  (erase-buffer)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (book bookiez-books)
      (let ((isbn (plist-get book :isbn)))
	(when-let ((other (gethash isbn table)))
	  (insert (format "%s %s -> %s %s\n" (nth 0 other) (nth 1 other)
			  (plist-get book :author) (plist-get book :title))))
	(setf (gethash isbn table) book)))))

(defun bookiez-query-assistant-author (author &optional extra-text)
  (let ((result
	 (query-assistant
	  bookiez-assistant
	  (concat
	   (if (consp author)
	       (concat "List, in chronological order, "
		       "all books published by the following authors: "
		       (string-join author ", ")
		       ". ")
	     (concat "List all books (except the ones listed below) published by " author
		     " in chronological order.  "))
	   "For each book, include (in this order) "
	   "the author name, the book name, the publication year, "
	   "and the type of book (i.e., novel, short story collection, etc), "
	   "and use a semicolon as the separator. "
	   "Do not number the responses. "
	   "Do not include omnibus editions. "
	   "Only include books where the author is the main contributor. "
	   "Do not include books that are just edited by the author. "
	   (or extra-text "")))))
    (cl-loop for line in (string-lines result)
	     if (string-match ";.*;.*;" line)
	     collect (split-string
		      (replace-regexp-in-string "\\[[0-9]+\\]" "" line)
		      "; *")
	     into data
	     else
	     collect line into comments
	     finally (cl-return (list data comments)))))

(define-derived-mode bookiez-search-mode special-mode "Bookiez"
  "Mode to search for books."
  (setq truncate-lines t)
  (bookiez-isbn-minor-mode 1))

(defvar bookiez-author)

(defun bookiez-search-author-isbndb ()
  (interactive)
  (let ((author (nth 0 (vtable-current-object))))
    (bookiez--search-author-render
     (cl-loop for book across (gethash "books" (isbn-author-isbndb author))
	      collect (list author
			    (gethash "title" book)
			    (let ((date (gethash "date_published" book)))
			      (if date
				  (string-to-number (substring date 0 4))
				0))
			    (gethash "language" book)))
     nil)))

(defun bookiez-list-author-books (author)
  "List books form AUTHOR."
  (interactive (list (nth 2 (vtable-current-object))))
  (let ((data (sort (sort
		     (isbn-search-openlibrary author)
		     (lambda (b1 b2)
		       (string< (format "%s" (elt b1 3))
				(format "%s" (elt b2 3)))))
		    ;; Sort for shortest list of authors first, to get
		    ;; translated works last (since translators are
		    ;; often listed as authors).
		    (lambda (b1 b2)
		      (< (length (elt b1 0)) (length (elt b2 0))))))
	(works (make-hash-table :test #'equal)))
    (dolist (book (seq-filter (lambda (b)
				(or t
				    (string-match-p "collected\\|completos"
						    (nth 1 b))))
			      data))
      (let ((work nil))
	(dolist (isbn (plist-get book :isbn))
	  (when (gethash isbn works)
	    (setq work (gethash isbn works))))
	(unless work
	  (when-let ((isbn (car (plist-get book :isbn))))
	    (message "Looking up %s" isbn)
	    (dolist (isbn (isbn-isbns-librarything isbn))
	      (unless (gethash isbn works)
		(setf (gethash isbn works) book)))))))
    (let ((books nil))
      (maphash (lambda (_k v)
		 (cl-pushnew v books))
	       works)
      (bookiez--search-author-render
       (cl-loop for (authors title _isbns date id) in books
		collect (list (string-join authors ", ")
			      title
			      date
			      id))))))

(defun bookiez-search-author (author &optional extra-text)
  (cl-destructuring-bind (data comments)
      (bookiez-query-assistant-author author extra-text)
    (unless data
      (error "No data for %s" author))
    (bookiez--search-author-render data comments)))

(defun bookiez-search-author-new-books (author last-year)
  (cl-destructuring-bind (data comments) (bookiez-query-assistant-author author)
    (unless data
      (error "No data for %s" author))
    (bookiez--search-author-render
     (cl-loop for (title year comment) in data
	      when (> (string-to-number year) last-year)
	      collect (list title year comment))
     comments)))

(defun bookiez--search-author-render (data &optional comments)
  (switch-to-buffer "*Bookiez Search*")
  (setq data (cl-loop for (author title year type) in data
		      collect (list :author author
				    :title title
				    :year year
				    :type type)))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (bookiez-search-mode)
    (when data
      (make-vtable
       :row-colors '("#404040" "#202020")
       :divider-width 2
       :columns '((:name "Year" :primary t :max-width 10)
		  (:name "Title" :max-width 40)
		  (:name "Type"))
       :objects data
       :getter #'bookiez--get-book-data
       :keymap bookiez-search-mode-map))
    (goto-char (point-max))
    (insert "\n")
    (dolist (comment comments)
      (let ((start (point)))
	(insert comment "\n\n")
	(save-restriction
	  (narrow-to-region start (point))
	  (fill-region (point-min) (point-max)))))
    (goto-char (point-min))))

(defun bookiez-search-goodreads ()
  "Search Goodreads for the book under point."
  (interactive)
  (browse-url
   (format "https://www.goodreads.com/search?q=%s %s"
	   (plist-get (vtable-current-object) :author)
	   (plist-get (vtable-current-object) :title))))
  
(defun bookiez-search-bookshop ()
  "Search Bookshop for the book under point."
  (interactive)
  (browse-url
   (format "https://bookshop.org/beta-search?keywords=%s %s"
	   (plist-get (vtable-current-object) :author)
	   (plist-get (vtable-current-object) :title))))

(defun bookiez-search-biblio ()
  "Search Biblio for the book under point."
  (interactive)
  (browse-url
   (format "https://www.biblio.com/search.php?stage=1&author=%s&title=%s"
	   (plist-get (vtable-current-object) :author)
	   (plist-get (vtable-current-object) :title))))

(autoload 'libinput-grab "libinput")

(defun bookiez--start-libinput ()
  (libinput-grab #'bookiez--handle-libinput bookiez-barcode-device))

(defvar bookiez--libinput-queue nil)

(defun bookiez--handle-libinput (event)
  (when-let ((key (plist-get event :key)))
    (when (string-match "\\`KEY_\\(.*\\)" key)
      (setq key (match-string 1 key))
      (if (equal key "ENTER")
	  (when bookiez--libinput-queue
	    (bookiez-enter-isbn
	     (string-join (nreverse bookiez--libinput-queue)))
	    (setq bookiez--libinput-queue nil))
	(push key bookiez--libinput-queue)))))

(defun bookiez-enter-isbn (isbn)
  "Enter ISBN into the database, and also make some sounds.
A different sound will be made on invalid ISBN, an ISBN that can't be found,
and a book that's been successfully entered."
  (bookiez--possibly-read-database)
  (bookiez-play "71-On the Beach.mp3")
  (bookiez-play
   (pcase (bookiez-add-isbn isbn)
     (:invalid-isbn "74-kaffe matthews - still striped.mp3")
     (:not-found "45-VENOZ TKS - Carry On Sergeant. Right Oh, Sir!.mp3")
     (:found "61-KREVmorse.mp3"))))

(defun bookiez--convert-to-json ()
  (bookiez--massage-json
   (cl-loop for book in bookiez-books
	    collect (list :author (nth 0 book)
			  :title (nth 1 book)
			  :isbn (nth 2 book)
			  :published-date (nth 3 book)
			  :bought-date (nth 4 book)
			  :cover-url (nth 5 book)
			  :format (nth 6 book)
			  :status
			  (let ((bits (nthcdr 6 book)))
			    (cond
			     ((member "unread" bits)
			      "unread")
			     ((cl-loop for elem in bits
				       when (string-match-p "\\`skipped:" elem)
				       return t)
			      "skipped")
			     ((cl-loop for elem in bits
				       when (string-match-p "\\`wishlist:" elem)
				       return t)
			      "wishlist")
			     (t "read")))
			  :read-dates
			  (cl-coerce
			   (cl-loop for elem in (nthcdr 6 book)
				    when (string-match "\\`read:\\(.*\\)" elem)
				    collect (match-string 1 elem))
			   'vector)
			  :skipped-dates
			  (cl-coerce
			   (cl-loop for elem in (nthcdr 6 book)
				    when (string-match "\\`skipped:\\(.*\\)"
						       elem)
				    collect (match-string 1 elem))
			   'vector)))))

(defun bookiez--massage-json (json)
  (cl-loop for book in json
	   collect (cl-loop for (key val) on book by #'cddr
			    unless (or (and (or (eq key :read-dates)
						(eq key :skipped-dates))
					    (equal val []))
				       (and (eq key :cover-url)
					    (equal val "")))
			    append (list key val))))

(defun bookiez--write-data (books)
  (let ((coding-system-for-write 'utf-8))
    (with-temp-buffer
      (insert "[\n")
      (dolist (book books)
	(insert " ")
	(json-insert book)
	(insert ",\n"))
      (when books
	(delete-region (- (point) 2) (point)))
      (insert "\n]\n")
      (write-region (point-min) (point-max) bookiez-data-file nil 'silent))))

(defun bookiez-read-old-database ()
  (when (file-exists-p bookiez-file)
    (let ((books nil))
      (with-temp-buffer
	(insert-file-contents bookiez-file)
	(while (not (eobp))
	  (let ((book (split-string
		       (buffer-substring (point) (line-end-position))
		       "\t")))
	    (while (< (length book) 7)
	      (nconc book (list "")))
	    (push book books))
	  (forward-line 1))
	(setq books (nreverse books)))
      books)))

(defvar-keymap bookiez-genre-mode-map
  "q" #'bury-buffer
  "RET" #'bookiez-genre-select)

(define-derived-mode bookiez-genre-mode special-mode "Bookiez"
  (setq truncate-lines t))

(defun bookiez--genres ()
  (let ((table (make-hash-table :test #'equal))
	(genres nil))
    (cl-loop for book in bookiez-books
	     do (if (plist-get book :genres)
		    (cl-loop for genre across (plist-get book :genres)
			     do (cl-incf (gethash genre table 0)))
		  (cl-incf (gethash "Unknown" table 0))))
    (maphash (lambda (genre count)
	       (push (list :genre genre
			   :count count)
		     genres))
	     table)
    (nreverse
     (sort genres (lambda (e1 e2)
		    (< (plist-get e1 :count)
		       (plist-get e2 :count)))))))

(defun bookiez--read-years ()
  (let ((table (make-hash-table :test #'equal))
	(years nil))
    (cl-loop for book in bookiez-books
	     for years = (seq-uniq
			  (mapcar
			   (lambda (date)
			     (string-to-number (substring date 0 4)))
			   (append (plist-get book :read-dates)
				   (plist-get book :skipped-date))))
	     when (and years
		       (member (plist-get book :status) '("read" "skipped")))
	     do (cl-loop for year in years
			 do (push book (gethash year table nil))))
    (maphash (lambda (year books)
	       (push (list year (bookiez--sort-by-read-time books)) years))
	     table)
    (sort years #'car-less-than-car)))

(defun bookiez--sort-by-read-time (books)
  (sort
   books
   (lambda (b1 b2)
     (string< (bookiez--latest-read-time b1) (bookiez--latest-read-time b2)))))

(defun bookiez--latest-read-time (book)
  (car
   (sort
    (append (plist-get book :read-dates)
	    (plist-get book :skipped-date))
    #'string>)))

(defun bookiez-list-genres ()
  "List all available genres."
  (interactive)
  (unless (bookiez--genres)
    (user-error "No genres have been registered"))
  (switch-to-buffer "*Bookiez Genres*")
  (let ((inhibit-read-only t))
    (erase-buffer)
    (bookiez-genre-mode)
    (make-vtable
     :columns '("Books" "Genre")
     :objects-function #'bookiez--genres
     :getter
     (lambda (object column table)
       (pcase (vtable-column table column)
	 ("Books" (plist-get object :count))
	 ("Genre" (plist-get object :genre)))))))

(defun bookiez-genre-select ()
  "View books from the genre under point."
  (interactive)
  (let ((object (vtable-current-object)))
    (unless object
      (user-error "No genre under point"))
    (bookiez-view-genre (plist-get object :genre))))

(defun bookiez-view-genre (genre)
  "View books from a specific genre."
  (interactive (list (completing-read
		      "Genre: "
		      (mapcar (lambda (elem)
				(plist-get elem :genre))
			      (bookiez--genres))
		      nil t)))
  (let ((selector (lambda () (bookiez--genre-books genre))))
    (unless (funcall selector)
      (user-error "No books in the %s genre" genre))
    (bookiez-list selector)))

(defun bookiez--genre-books (genre)
  (cl-loop for book in bookiez-books
	   when (or (seq-position (plist-get book :genres)
				  genre #'equal)
		    (and (equal genre "Unknown")
			 (null (plist-get book :genres))))
	   collect book))

(defun bookiez-edit-genres ()
  "Edit the genre(s) of the book under point."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object)))
    (bookiez-set
     book :genres
     (cl-coerce
      (let ((completion-ignore-case t))
	(completing-read-multiple "Genres: "
				  (mapcar (lambda (elem)
					    (plist-get elem :genre))
					  (bookiez--genres))
				  nil nil
				  (string-join (plist-get book :genres) ",")))
      'vector))
    (message "Updated genres to %s"
	     (string-join (plist-get book :genres) ","))
    (bookiez-write-database))
  (forward-line 1))

(defun bookiez-copy-previous-genres ()
  "Set the genres of the current book to a copy of the previous book's genres."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((book (vtable-current-object))
	(previous (save-excursion
		    (forward-line -1)
		    (vtable-current-object))))
    (when (eq book previous)
      (user-error "No previous book"))
    (let ((genres (plist-get previous :genres)))
      (unless genres
	(user-error "The previous book doesn't have any genres"))
      (bookiez-set book :genres (plist-get previous :genres))
      (message "Updated genres to %s"
	       (string-join (plist-get book :genres) ","))
      (bookiez-write-database)))
  (forward-line 1))

;;; Export data to other format.

(defvar bookiez-export-html-directory "~/.cache/bookiez-html/"
  "The directory where HTML exports will be written to.")

(defvar bookiez-export-html-command nil
  "Command to be run after generating the HTML.

For instance, to deploy to a web server, you could set this to:

  rsync -av %d www@server-name:html/bookiez/

This is a `format-spec' string, and the `d' spec will expand to
`bookiez-export-html-directory'.")

(defvar bookiez-export-html-hook nil
  "Hook run after exporting HTML.")

(defun bookiez-export-html ()
  "Export the database to HTML.
It will be written to `bookiez-export-html-directory'.  Also see
`bookiez-export-html-command'."
  (interactive)
  (bookiez--possibly-read-database)
  (let ((dir bookiez-export-html-directory)
	(exported-files '("bookiez.css" "shelf.webp" "shelf-2x.webp")))
    (message "Exporting to %s ..." dir)
    (unless (file-exists-p dir)
      (make-directory dir))
    (dolist (file exported-files)
      (let ((orig (concat (file-name-directory (find-library-name "bookiez.el"))
			  "assets/" file))
	    (dest (expand-file-name file dir)))
	(when (or (not (file-exists-p dest))
		  (file-newer-than-file-p orig dest))
	  (copy-file orig dest t t))))
    (setq exported-files
	  (append exported-files
		  (bookiez--generate-read-years)
		  (bookiez--generate-html-genres)
		  (bookiez--export-html-overview)
		  (bookiez--export-html-authors)
		  (bookiez--export-html-isbns)
		  (bookiez--export-html-images)))
    (bookiez--export-html-delete-obsolete-files exported-files)
    (message "Exporting...done to %s" bookiez-export-html-directory)
    (when bookiez-export-html-command
      (message "Deploying %s..." bookiez-export-html-command)
      (shell-command (format-spec bookiez-export-html-command
				  `((?d . ,bookiez-export-html-directory)))))
    (run-hooks 'bookiez-export-html-hook)))

(defun bookiez--export-html-delete-obsolete-files (exported-files)
  (cl-loop for file in (directory-files bookiez-export-html-directory)
	   for full = (expand-file-name file bookiez-export-html-directory)
	   when (and (not (member file exported-files))
		     (not (file-directory-p full)))
	   do (delete-file full)))

(defmacro bookiez--html (class title file-name &rest body)
  (declare (debug t) (indent 3))
  `(with-temp-buffer
     (let ((title ,title)
	   (class ,class)
	   (file-name ,file-name))
       (insert (format "<head><title>%s</title><meta charset='utf-8'>" title))
       (insert "<link href='bookiez.css' rel='stylesheet' type='text/css'>")
       (insert "<meta name='viewport' content='width=device-width, initial-scale=1.0'>")
       (insert (format "<body class='%s'>" class))
       (insert "<div class='top'><a href='authors.html'>📚</a></div>")
       (insert "<h1 class='title'>" title "</h1>")
       (insert (format "<table class='%s'>" class))
       ,@body
       (insert "</table>")
       (insert (format
		"<div class='credits'>Sent from my <a href='https://github.com/larsmagne/bookiez.el'>bookiez</a>."))
       (let ((file (expand-file-name
		    (format "%s.html" (bookiez--file-name file-name))
		    bookiez-export-html-directory)))
	 ;; Only write the file if it's different -- this avoids
	 ;; excessive rsyncing when updating the web site.
	 (when (or (not (file-exists-p file))
		   (not (equal (buffer-hash)
			       (with-temp-buffer
				 (insert-file-contents file)
				 (buffer-hash)))))
	   (write-region (point-min) (point-max) file nil 'silent))
	 (file-name-nondirectory file)))))

(defun bookiez--author-sort-key (author)
  (string-join (reverse (cl-loop with name = (split-string author)
				 for elem in '("Jr." "(Editor)" "(editor)")
				 do (setq name (delete elem name))
				 finally (return name)))
	       " "))

(defun bookiez--filter-export (books)
  (cl-loop for book in books
	   unless (plist-get book :hidden)
	   collect book))

(defun bookiez--image-size (file)
  (let ((size (mapcar
	       #'string-to-number
	       (split-string
		(with-temp-buffer
		  (set-buffer-multibyte nil)
		  (call-process "identify" nil t nil "-format" "%w %h"
				(expand-file-name file))
		  (buffer-string))))))
    (cons (car size) (cadr size))))

(defvar bookiez--image-size-table (make-hash-table :test #'equal))

(defun bookiez--img-dimensions (img)
  (let ((size (or (gethash img bookiez--image-size-table)
		  (bookiez--image-size img))))
    (setf (gethash img bookiez--image-size-table) size)
    (format "width='%spx' height='%spx'" (car size) (cdr size))))

(defvar bookiez--random (make-hash-table))

;; A version of `random' that avoids similar subsequent results.
(defun bookiez--random (max wiggle type)
  (let ((result
	 (cl-loop for num = (random max)
		  for prev = (gethash type bookiez--random)
		  when (or (not prev)
			   (> (abs (- num prev)) wiggle))
		  return num)))
    (setf (gethash type bookiez--random) result)
    result))

(defun bookiez--export-html-authors ()
  (cl-loop for (_ _ author)
	   in (bookiez--overview-entries
	       (bookiez--filter-export bookiez-books))
	   collect (bookiez--export-html-author author)))

(defun bookiez--export-html-overview ()
  ;; Have a contant seed so that we don't get different results with
  ;; the same data.
  (random (sha1 (format "%d" (length bookiez-books))))
  (list
   (bookiez--html "authors" "Authors" "authors"
     (insert
      "<tr><th class='count'>Books<th class='author'>Author<th class='covers'>Covers</tr>")
     (cl-loop for elem in (bookiez--overview-entries
			   (bookiez--filter-export bookiez-books))
	      do (insert
		  (format
		   "<tr><td class='count'>%s<td class='author'><a href='author-%s.html'>%s</a>"
		   (nth 1 elem)
		   (bookiez--file-name (nth 2 elem))
		   (nth 2 elem)))
	      (insert
	       (format
		"<td class='covers' style='background: image-set(url(shelf.webp) 1x, url(shelf-2x.webp) 2x) %spx;'>"
		(bookiez--random 780 100 :shift)))
	      (let ((covers
		     (cl-loop for book in (bookiez--author-books (nth 2 elem))
			      for imgs = (bookiez--html-img-file book t)
			      when imgs
			      ;; We're using lazy loading of the covers on the
			      ;; overview page, because otherwise the initial
			      ;; download will be very big.
			      collect
			      (format
			       "<a href='isbn-%s.html'><img loading='lazy' class='cover' src='%s' srcset='%s' %s></a>"
			       (bookiez--file-name
				(plist-get book :isbn))
			       (file-name-nondirectory (car imgs))
			       (string-join
				(cl-loop for img in imgs
					 for i from 1
					 collect (format
						  "%s %dx"
						  (file-name-nondirectory img)
						  i))
				", ")
			       (bookiez--img-dimensions (car imgs))))))
		(cond
		 ((not covers)
		  (insert "<div class='no-image'>&nbsp;</div>"))
		 ((> (length covers) 6)
		  (mapc #'insert covers))
		 (t
		  (let ((before (bookiez--random 6 0 :space)))
		    (cl-loop for i from 0 upto before
			     do (insert
				 (format
				  "<span class='space-image space-image-%d'></span>"
				  i)))
		    (mapc #'insert covers)
		    (cl-loop for i from before upto (- 6 before)
			     do (insert
				 (format
				  "<span class='space-image space-image-%d'></span>"
				  i))))))))
     ;; Reset the seed.
     (random t))))

(defun bookiez--file-name (name)
  (replace-regexp-in-string "[^-0-9a-zA-Z]" "_"
			    (if (stringp name)
				name
			      (format "%s" name))))

(defun bookiez--export-html-author (author)
  (bookiez--html "author" author (concat "author-" author)
    (bookiez--export-html-books
     (bookiez--filter-export (bookiez--author-books author)) t)))

(defun bookiez--export-html-books (books &optional inhibit-author)
  (insert "<tr><th>Cover"
	  "<th>Format<th>Status<th class='date'>Published"
	  (if inhibit-author "<th class='date'>Bought" "")
	  "<th class='date'>Read"
	  (if inhibit-author "" "<th class='author'>Author")
	  "<th>Title</tr>")
  (cl-loop for book in books
	   do
	   (insert "<tr><td>")
	   (if (not (file-exists-p
		     (bookiez--cache-file (plist-get book :isbn))))
	       (insert "<div class='no-image'>&nbsp;</div>")
	     (let ((imgs (bookiez--html-img-file book t)))
	       (insert
		(format
		 "<a href='isbn-%s.html'><img class='cover' loading='lazy' src='%s' srcset='%s' %s></a>"
		 (bookiez--file-name (plist-get book :isbn))
		 (file-name-nondirectory (car imgs))
		 (string-join
		  (cl-loop for img in imgs
			   for i from 1
			   collect (format "%s %dx" (file-name-nondirectory img)
					   i))
		  ", ")
		 (bookiez--img-dimensions (car imgs))))))
	   (insert
	    (format
	     "<td class='format'>%s<td class='status'>%s<td class='date'>%s%s<td class='date'>%s%s<td><a href='%s.html'>%s</a></tr>"
	     (format "<span title='%s'>%s</span>"
		     (plist-get book :format)
		     (pcase (plist-get book :format)
		       ("paper" "📖")
		       ("ebook" "📄")
		       ("audiobook" "🎧")))
	     (cond
	      ((equal (plist-get book :status) "unread")
	       "<span title='unread'>📕</span>")
	      ((equal (plist-get book :status) "skipped")
	       "<span title='skipped'>🖐️</span>")
	      ((equal (plist-get book :status) "wishlist")
	       "<span title='wishlist'>✨</span>")
	      ((equal (plist-get book :status) "reading")
	       "<span title='reading'>🕯️</span>")
	      (t
	       "<span title='read'>📗</span>"))
	     (if (not (plist-get book :published-date))
		 ""
	       (bookiez--format-date (plist-get book :published-date) t))
	     (if (not inhibit-author)
		 ""
	       (concat
		"<td class='date'>"
		(if (plist-get book :bought-date)
		    (bookiez--format-date (plist-get book :bought-date))
		  "")))
	     (if (cl-plusp (length (plist-get book :read-dates)))
		 (bookiez--format-date (elt (plist-get book :read-dates) 0))
	       "")
	     (if inhibit-author
		 ""
	       (format
		"<td class='author'><a href='author-%s.html'>%s</a>"
		(concat (bookiez--file-name (plist-get book :author)))
		(plist-get book :author)))
	     (concat "isbn-" (bookiez--file-name (plist-get book :isbn)))
	     (plist-get book :title)))))

(defun bookiez--export-html-genre (genre)
  (bookiez--html "genre" (concat "Genre: " genre)
		 (concat "genre-" genre)
    (bookiez--export-html-books
     (bookiez--filter-export (bookiez--genre-books genre)))))

(defun bookiez--export-html-images ()
  (cl-loop
   for book in (bookiez--filter-export bookiez-books)
   for img = (bookiez--html-img-file book)
   when img
   append (mapcar #'file-name-nondirectory
		  (cons img (bookiez--html-img-file book t)))))

(defun bookiez--export-html-isbns ()
  (cl-loop
   for book in (bookiez--filter-export bookiez-books)
   collect
   (bookiez--html "book" (plist-get book :title)
		  (concat "isbn-" (plist-get book :isbn))
     (insert
      "<div class='author'>"
      (mapconcat
       (lambda (author)
	 (format "<a href='author-%s.html'>%s</a>"
		 (bookiez--file-name author) author))
       (split-string (plist-get book :author) ", ")
       ", ")
      "</div>")
     (insert "<div class='title'>" (plist-get book :title) "</div>")
     (when (plist-get book :series)
       (insert "<div class='series'>(" (plist-get book :series) ")</div>"))
		
     (insert "<div class='status'>Status <span class='status'>"
	     (plist-get book :status) "</span></div>")
     (unless (equal (plist-get book :format) "paper")
       (insert "<div class='format'>Format <span class='format'>"
	       (plist-get book :format) "</span></div>"))
     ;; Don't output this placeholder date.
     (when (plist-get book :published-date)
       (insert "<div class='published'>Published <span class='date'>"
	       (bookiez--format-date (plist-get book :published-date) t)
	       "</span></div>"))
     (when (cl-plusp (length (plist-get book :bought-date)))
       (insert "<div class='bought'>Bought <span class='date'>"
	       (bookiez--format-date (plist-get book :bought-date))
	       "</span></div>"))
     (when (plist-get book :started-dates)
       (insert "<div class='published'>Started reading "
	       (mapconcat (lambda (date)
			    (concat "<span class='date'>"
				    (bookiez--format-date date)
				    "</span>"))
			  (plist-get book :started-dates) ", ")
	       "</div>"))
     (when (plist-get book :read-dates)
       (insert "<div class='published'>Read "
	       (mapconcat (lambda (date)
			    (concat "<span class='date'>"
				    (bookiez--link-read-year
				     (bookiez--format-date date) date)
				    "</span>"))
			  (plist-get book :read-dates) ", ")
	       "</div>"))
     (when (plist-get book :skipped-dates)
       (insert "<div class='published'>Skipped "
	       (mapconcat (lambda (date)
			    (concat "<span class='date'>"
				    (bookiez--link-read-year
				     (bookiez--format-date date) date)
				    "</span>"))
			  (plist-get book :skipped-dates) ", ")
	       "</div>"))
     (when (isbn-valid-p (plist-get book :isbn))
       (insert "<div class='isbn'>ISBN <span class='isbn'>"
	       (isbn-format (plist-get book :isbn)) "</span></div>"))
     (when (cl-plusp (length (plist-get book :genres)))
       (insert "<div class='genres'>"
	       (mapconcat
		(lambda (genre)
		  (concat "<span class='genre'><a href='genre-"
			  (bookiez--file-name genre)
			  ".html'>"
			  genre "</a></span>"))
		(plist-get book :genres)
		", ")
	       "</div>"))
     (when-let ((img (bookiez--html-img-file book)))
       (insert "<div class='cover-image'><img src='"
	       (file-name-nondirectory img)
	       "'></div>"))
     (when (isbn-valid-p (plist-get book :isbn))
       (insert "<div class='links'>")
       (insert (format "<span class='goodreads'><a href='https://www.goodreads.com/search?q=%s'>Goodreads</a></span>, "
		       (plist-get book :isbn)))
       (insert (format "<span class='goodreads'><a href='https://www.biblio.com/%s'>Biblio</a></span>"
		       (plist-get book :isbn)))
       (insert "</div>")))))

(defun bookiez--link-read-year (formatted date)
  (format "<a href=\"read-year-%s.html\">%s</a>"
	  (substring date 0 4) formatted))

(defun bookiez--html-img-file (book &optional return-small)
  (let ((file (bookiez--cache-file (plist-get book :isbn))))
    ;; We're exporting to webp instead of jpeg because webp is (on the
    ;; dataset I tried, at least) about half the size.
    (when (file-exists-p file)
      (let ((img (expand-file-name
		  (concat "isbn-"
			  (bookiez--file-name (plist-get book :isbn))
			  ".webp")
		  bookiez-export-html-directory))
	    smalls)
	;; The image to display on the book page -- no scaling (but we
	;; strip exif data).
	(when (or (not (file-exists-p img))
		  (file-newer-than-file-p file img))
	  (remhash img bookiez--image-size-table)
	  (call-process "convert" nil nil nil
			"-strip" file img))
	;; The smaller image to display on the overview pages -- scale
	;; down.
	(setq
	 smalls
	 (cl-loop for (size thumb) in
		  (list (list 100 (concat
				   "small-isbn-"
				   (bookiez--file-name (plist-get book :isbn))
				   ".webp"))
			(list 200 (concat
				   "small-isbn-"
				   (bookiez--file-name (plist-get book :isbn))
				   "-2x.webp")))
		  for small = (expand-file-name
			       thumb bookiez-export-html-directory)
		  do (let ()
		       (when (or (not (file-exists-p small))
				 (file-newer-than-file-p file small))
			 (remhash small bookiez--image-size-table)
			 (call-process "convert" nil nil nil
				       "-strip"
				       "-resize" (format "x%d" size)
				       file small)))
		  collect small))
	(if return-small smalls img)))))

(defun bookiez--generate-html-genres ()
  (cl-loop for genre in (mapcar (lambda (elem) (plist-get elem :genre))
				(bookiez--genres))
	   collect (bookiez--html "genre" genre (concat "genre-" genre)
		     (bookiez--export-html-books
		      (bookiez--filter-export (bookiez--genre-books genre))))))

(defun bookiez--generate-read-years ()
  (cl-loop for (year books) in (bookiez--read-years)
	   for filtered = (bookiez--filter-export books)
	   collect (bookiez--html "read-year"
		       (format "Read in %d (%d:%d)" year
			       (cl-loop for book in filtered
					when (equal (plist-get book :status)
						    "read")
					sum 1)
			       (cl-loop for book in filtered
					when (equal (plist-get book :status)
						    "skipped")
					sum 1))
		       (format "read-year-%s" year)
		     (bookiez--export-html-books filtered))))

(defun bookiez--clear-bought-date (date)
  (dolist (book bookiez-books)
    (when (and (plist-get book :bought-date)
	       (string= (plist-get book :bought-date) date))
      (bookiez-set book :bought-date nil))))

(defun bookiez--check-duplicate-isbn ()
  (let ((table (make-hash-table :test #'equal)))
    (dolist (book bookiez-books)
      (when (gethash (plist-get book :isbn) table)
	(error "Duplicate %s %s %s" (plist-get book :author)
	       (plist-get book :title)
	       (plist-get book :isbn)))
      (setf (gethash (plist-get book :isbn) table) t))))

(defun bookiez--convert-to-series ()
  (dolist (book bookiez-books)
    (let ((title (plist-get book :title)))
      (when (string-match "\\(.*\\) (\\(.*\\))$" title)
	(let ((series (match-string 2 title))
	      (actual-title (match-string 1 title)))
	  (bookiez-set book :title actual-title)
	  (bookiez-set book :series series))))))

(provide 'bookiez)
