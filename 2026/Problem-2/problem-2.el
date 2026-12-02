;;; problem-2.el --- Argels's second day. -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:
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

(defun compute-path-length (waypoints)
  "Distance traversed by visiting the spots in WAYPOINTS, starting in \"r\"."
  (let
      ((nwaypoints (length waypoints))
       (count 0)
       (distance (adv2-distance "r" (substring waypoints 0 1)))
       (current 0)
       (next 0))
    (message "Initial distance: %d" (adv2-distance "r" (substring waypoints 0 1)))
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

(assert (= (compute-path-length adv2-test-robot-program-1) adv2-test-answer-1))
(assert (= (compute-path-length adv2-test-robot-program-2) adv2-test-answer-2))
(assert (= (compute-path-length adv2-test-robot-program-3) adv2-test-answer-3))
(assert (= (compute-path-length adv2-test-robot-program-4) adv2-test-answer-4))


;;; second approach
;;; Approach 2:
;; Let's convert every:
;; r -> 1
;; o -> 2
;; y -> 3
;; g -> 4
;; b -> 5
;; v -> 6
;; New solution if equal: 6 if not next - current mod 6
(defvar adv2-letter-map #s(hash-table test equal data ("r" 1 "o" 2 "y" 3 "g" 4 "b" 5 "v" 6)))
(defvar adv2-letter-map-c #s(hash-table data (?r 1 ?o 2 ?y 3 ?g 4 ?b 5 ?v 6)))
(gethash "r" adv2-letter-map)

(defun adv2-distance-c (current next)
  "Get the distance between CURRENT and NEXT."
  (cond
   ((= current next) 6)
   (t (mod (- next current) 6))))

(defun compute-path-length-c (waypoints)
  "Distance traversed by visiting the spots in WAYPOINTS, starting in \"r\"."
  (let*
      ((nwaypoints (length waypoints))
       (waypoints-c (mapcar (lambda (key) (gethash key adv2-letter-map-c)) waypoints))
       (count 0)
       (distance (adv2-distance-c (gethash ?r adv2-letter-map-c) (elt waypoints-c 0)))
       (current 0)
       (next 0))
    (message "Initial distance: %d" (adv2-distance-c ?r (elt waypoints-c 0)))
    (while (< count (- nwaypoints 1))         ; true-or-false-test
      (setq current (elt waypoints-c count))
      (setq next (elt waypoints-c (+ count 1)))
      (setq distance (+ distance (adv2-distance-c current next)))
      ;; (message "Count: %d, Current: %s, Next: %s, Adding: %d New distance: %d" count current next (adv2-distance-c current next) distance) 
      (setq count (1+ count)))
    distance))
  
; Turn the program into numbers
(setq adv2-prog1-c (mapcar (lambda (key) (gethash key adv2-letter-map-c)) adv2-test-robot-program-1))
(assert (= (compute-path-length-c adv2-test-robot-program-1) adv2-test-answer-1))
(assert (= (compute-path-length-c adv2-test-robot-program-2) adv2-test-answer-2))
(assert (= (compute-path-length-c adv2-test-robot-program-3) adv2-test-answer-3))
(assert (= (compute-path-length-c adv2-test-robot-program-4) adv2-test-answer-4))






(provide 'problem-2)
;;; problem-2.el ends here
