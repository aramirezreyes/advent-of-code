;;; problem-1.el --- Argel Ramirez Reyes's First day.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;; This file solves the 1st quiz of AoC 2026.
;; GOAL: Given one list of things, find the 3 most frequent ones and the 3 least frequent ones.
;; Approach: I'll do a hash-table with all the unique values as keys and their counts as numbers.
;; ARR 01-Dec-2026
;;
;;; Code:

(defvar adv1-test-ids '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))

(defun add-count (key table)
  "Adds one to the value associated to KEY in hastable TABLE."
  (let ((current-count (gethash key table 0)))
    (puthash key (+ current-count 1) table)))

(defun hash-table-keys (hash-table)
  "Make a sequence out of the keys of HASH-TABLE."
  "Taken from https://stackoverflow.com/a/17067204"
  (let ((keys ()))
    (maphash (lambda (k v) (push k keys)) hash-table)
    keys))

(defun adv1-get-three-more-or-less-frequent (adv1-ids kind)
  "Gets a sequence ADV1-IDS and returns the 3 more frequent elements if KIND is more and the 3 least frequent if KIND is less."
  (let ((adv1-id-counts (make-hash-table :test #'equal))
	(adv1-unique-ids)
	(adv1-sorted-ids)
	(adv1-answer)
	(op
	 (cond ((string= kind "most") #'>)
	       ((string= kind "least") #'<)
	       (t 'otro))))
    ;; Count the number of appearances
    (dolist (id adv1-ids) (add-count id adv1-id-counts))
    ;; Get the keys
    (setq adv1-unique-ids (hash-table-keys adv1-id-counts))
    ;; Sort the keys
    (setq adv1-sorted-ids (sort adv1-unique-ids
				(lambda (val1 val2)
				  (funcall op (gethash val1 adv1-id-counts)
				     (gethash val2 adv1-id-counts)))))
  ;; Take the three
  (setq adv1-answer (seq-take adv1-sorted-ids 3))
  adv1-answer))

;;; Check that we have the example correct by multiplying the top 3 and getting the example number.
(= (seq-reduce #'* (adv1-get-three-more-or-less-frequent adv1-test-ids "most") 1) 186276)

(defun aoc-read (file)
  "Read FILE and put each line into an element of sequence."
  (with-temp-buffer
    (insert-file-contents file)
    (split-string (buffer-string) "\n" t)))


;;; FINAL ANSWER FOR ADVENT OF CODE DAY 1 part 1:
(message (format "The answer to problem 1 is %d" (seq-reduce #'*
	    (adv1-get-three-more-or-less-frequent
	     (mapcar #'string-to-number (aoc-read "input"))
	     "most") 1)))


;;; FINAL ANSWER FOR ADVENT OF CODE DAY 1 part 2:
(message (format "The answer to problem 2 is %d" (seq-reduce #'*
	    (adv1-get-three-more-or-less-frequent
	     (mapcar #'string-to-number (aoc-read "input"))
	     "least") 1)))

(provide 'problem-1)
;;; problem-1.el ends here
