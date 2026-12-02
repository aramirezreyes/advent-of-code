;;; problem-2.el --- Argels's second day. -*- lexical-binding: t; -*-
;; By Argel Ramirez Reyes. December 2 2026
;;; Commentary:
;;
;; For the first part there are two approaches here: the first approach is a brute force one:
;; just writing out all the combinations, which are not that many.
;; The second approach notices that the "colors" are just labels, what matters more is the order.
;; Once we encode the colors as a sequence of integers, we see that the distance is just
;; the substraction modulo 6.
;; The second part becomes transparent with this encoding, as it is enough to sort the numbers in
;; descending order.  Because the distance wraps around with the modulo, this causes the distances
;; to lap around.  A last trick is to make R be mapped to '6', becase every program starts with "r"
;; which ensures that R appears at the beginning of each program, maximising initial distance.

;;; Code:
(defun aoc-read (file)
  "Read FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defvar adv2-test-waypoints "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv")
(defvar adv2-test-robot-program-1 "obbvb")
(defvar adv2-test-robot-program-2 "roygbv")
(defvar adv2-test-robot-program-3 "vbgyor")
(defvar adv2-test-robot-program-4 "vvvvvv")

(defvar adv2-test-answer-1 16)
(defvar adv2-test-answer-2 11)
(defvar adv2-test-answer-3 30)
(defvar adv2-test-answer-4 35)

(defun adv2-distance (current next)
  "Get the distance between CURRENT and NEXT."
  (cond
   ((string= current next) 6)
   ((and (string= current "r") (string= next "v")) 5)
   ((and (string= current "r") (string= next "b")) 4)
   ((and (string= current "r") (string= next "g")) 3)
   ((and (string= current "r") (string= next "y")) 2)
   ((and (string= current "r") (string= next "o")) 1)
   ((and (string= current "v") (string= next "b")) 5)
   ((and (string= current "v") (string= next "g")) 4)
   ((and (string= current "v") (string= next "y")) 3)
   ((and (string= current "v") (string= next "o")) 2)
   ((and (string= current "v") (string= next "r")) 1)
   ((and (string= current "b") (string= next "g")) 5)
   ((and (string= current "b") (string= next "y")) 4)
   ((and (string= current "b") (string= next "o")) 3)
   ((and (string= current "b") (string= next "r")) 2)
   ((and (string= current "b") (string= next "v")) 1)
   ((and (string= current "g") (string= next "y")) 5)
   ((and (string= current "g") (string= next "o")) 4)
   ((and (string= current "g") (string= next "r")) 3)
   ((and (string= current "g") (string= next "v")) 2)
   ((and (string= current "g") (string= next "b")) 1)
   ((and (string= current "y") (string= next "o")) 5)
   ((and (string= current "y") (string= next "r")) 4)
   ((and (string= current "y") (string= next "v")) 3)
   ((and (string= current "y") (string= next "b")) 2)
   ((and (string= current "y") (string= next "g")) 1)
   ((and (string= current "o") (string= next "r")) 5)
   ((and (string= current "o") (string= next "v")) 4)
   ((and (string= current "o") (string= next "b")) 3)
   ((and (string= current "o") (string= next "g")) 2)
   ((and (string= current "o") (string= next "y")) 1)))
;;; Idea: the colors are just labels, we can identify them as numbers and just do mod substraction

(defun adv2-compute-path-length (waypoints)
  "Distance traversed by visiting the spots in WAYPOINTS, starting in \"r\"."
  (let
      ((nwaypoints (length waypoints))
       (count 0)
       (distance (adv2-distance "r" (substring waypoints 0 1)))
       (current 0)
       (next 0))
    ;;(message "Initial distance: %d" (adv2-distance "r" (substring waypoints 0 1)))
    (while (< count (- nwaypoints 1))         ; true-or-false-test
      (setq current (substring waypoints count (+ 1 count)))
      (setq next (substring waypoints (+ count 1) (+ count 2)))
      (setq distance (+ distance (adv2-distance current next)))
      ;; (message "Count: %d, Current: %s, Next: %s Adding: %d, Distance: %d" count current next (adv2-distance current next) distance)
      (setq count (1+ count)))
    distance))

(defun assert (condi)
  "Error if CONDI is false."
  (if (not condi)
      (error "Condition not met"))
  t)

(assert (= (adv2-compute-path-length adv2-test-robot-program-1) adv2-test-answer-1))
(assert (= (adv2-compute-path-length adv2-test-robot-program-2) adv2-test-answer-2))
(assert (= (adv2-compute-path-length adv2-test-robot-program-3) adv2-test-answer-3))
(assert (= (adv2-compute-path-length adv2-test-robot-program-4) adv2-test-answer-4))


;;; second approach
;;; Approach 2:
;; Let's convert every:
;; r -> 6 ! it was 1 at first but it turns out it works better as 6 for the second part!
;; o -> 2
;; y -> 3
;; g -> 4
;; b -> 5
;; v -> 1
;; New solution if equal: 6 if not next - current mod 6
(defvar adv2-letter-map-c #s(hash-table data (?r 6 ?o 1 ?y 2 ?g 3 ?b 4 ?v 5)))

(defun adv2-distance-c (current next)
  "Get the distance between CURRENT and NEXT."
  (cond
   ((= current next) 6)
   (t (mod (- next current) 6))))

(defun adv2-encode-program (program hashmap)
  "Encode PROGRAM according to HASHMAP."
  (mapcar (lambda (key) (gethash key hashmap)) program))

(defun adv2-compute-path-length-c (waypoints hashmap sort)
  "Distance traversed by visiting the spots in WAYPOINTS, starting in \"r\". Uses HASHMAP to encode the program. Sorts descending if SORT is true."
  (let*
      ((nwaypoints (length waypoints)); Length of the program
       ;; Convert to numbers
       (waypoints-c (adv2-encode-program waypoints hashmap))
       (distance 0)
       (count 0)
       (current 0)
       (next 0))
    ;; Sort in descending order for problem 2
    (if sort (setq waypoints-c (sort waypoints-c '>)))
    (setq distance (adv2-distance-c (gethash ?r adv2-letter-map-c) (elt waypoints-c 0)))
    ;;(message "Initial distance: %d" (adv2-distance-c ?r (elt waypoints-c 0)))
    (while (< count (- nwaypoints 1))         ; true-or-false-test
      (setq current (elt waypoints-c count))
      (setq next (elt waypoints-c (+ count 1)))
      (setq distance (+ distance (adv2-distance-c current next)))
      ;; (message "Count: %d, Current: %s, Next: %s, Adding: %d New distance: %d" count current next (adv2-distance-c current next) distance)
      (setq count (1+ count)))
    distance))

; Turn the program into numbers
(setq adv2-prog1-c (mapcar (lambda (key) (gethash key adv2-letter-map-c)) adv2-test-robot-program-1))
(assert (= (adv2-compute-path-length-c adv2-test-robot-program-1 adv2-letter-map-c nil) adv2-test-answer-1))
(assert (= (adv2-compute-path-length-c adv2-test-robot-program-2 adv2-letter-map-c nil) adv2-test-answer-2))
(assert (= (adv2-compute-path-length-c adv2-test-robot-program-3 adv2-letter-map-c nil) adv2-test-answer-3))
(assert (= (adv2-compute-path-length-c adv2-test-robot-program-4 adv2-letter-map-c nil) adv2-test-answer-4))

;;Here we go!
;; Problem 1
(adv2-compute-path-length (aoc-read "input"))
(message "The answer to probem 1 is: %d "(adv2-compute-path-length-c (aoc-read "input") adv2-letter-map-c nil))

;; Examples for part 2
(assert (= (adv2-compute-path-length-c "vrvbvg" adv2-letter-map-c t) 33))
(assert (= (adv2-compute-path-length-c "groovyyoyo" adv2-letter-map-c t) 55))
(assert (= (adv2-compute-path-length-c "roygbvroygbvroygbv" adv2-letter-map-c t) 103))
;; Problem 2
(message "The answer to probem 2 is: %d "(adv2-compute-path-length-c (aoc-read "input") adv2-letter-map-c t))

(provide 'problem-2)
;;; problem-2.el ends here
