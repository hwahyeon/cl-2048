(defparameter *size* 4)  ; board dimension (4x4)
(defparameter *board* (make-array (* *size* *size*) :initial-element 0)) ; flat array for the board
(defparameter *rng* (make-random-state t)) ; random state
(defparameter *score* 0) ; game score

(defun idx (r c) (+ (* r *size*) c)) ; convert (row, col) to flat index

(defun empty-cells ()
  ;; return list of indices where the board has 0
  (loop for i from 0 below (length *board*)
        when (zerop (aref *board* i)) collect i))

(defun spawn-tile (&optional (p4 0.1))
  "Spawn 2 or 4 on a random empty cell (10% chance for 4)."
  (let ((cells (empty-cells)))
    (when cells
      (let* ((i (nth (random (length cells) *rng*) cells))
             (tile (if (< (random 1.0 *rng*) p4) 4 2)))
        (setf (aref *board* i) tile)))))

(defun reset-game ()
  "Reset the board and score, then spawn two initial tiles."
  (fill *board* 0)
  (setf *score* 0)
  (spawn-tile)
  (spawn-tile))

(defun print-board ()
  "Print the current board state to the terminal."
  (format t "score: ~a~%" *score*)
  (dotimes (r *size*)
    (format t "+------+------+------+------+
|")
    (dotimes (c *size*)
      (let* ((v (aref *board* (idx r c)))
             (s (if (zerop v) "." (write-to-string v))))
        (format t " ~4a |" s)))
    (format t "~%"))
  (format t "+------+------+------+------+
"))

(defun init-and-show ()
  "Helper: reset the game and show the initial board."
  (reset-game)
  (print-board))