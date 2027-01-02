;;; lispm-ui-algebra.el --- Check a tree of layout constraints  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Leaves measure content, products combine their children's demands,
;; and a bound can reject the result.  Build the entire tree before
;; publishing it.  No buffer, frame, theme or painting operation is
;; involved.  The caller supplies the font metrics.
;;
;;   (lispm-ui-algebra-plan
;;    '(row :gap (px 8) :width (at-most (px 100))
;;          :children ((icon :width (exact (px 16)) :height (exact (px 16)))
;;                     (text :value "Save" :face title)))
;;    :measure (lambda (s _face) (cons (* 8 (length s)) 16)))

;;; Code:

(require 'cl-lib)

(define-error 'lispm-ui-constraint-error "Unsatisfied UI constraint")

(defun lispm-ui-algebra-reject (path rule required available)
  "Signal a structured violation of RULE at PATH, with REQUIRED and AVAILABLE."
  (signal 'lispm-ui-constraint-error
          (list (list :path path :rule rule :required required :available available))))

(cl-defstruct (lispm-ui-algebra-node (:constructor lispm-ui-algebra--node))
  "Checked node with coordinates relative to the parent's top left.
OUTSET extends paint on all four sides, never the hit target.  Children
are ordered back to front.  Treat the resulting tree as read-only."
  tag id unit x y width height outset pointer children)

(defun lispm-ui-algebra--length (value unit path)
  "Read a nonnegative length VALUE in UNIT at PATH."
  (pcase value
    (`(,u ,n)
     (unless (eq u unit)
       (lispm-ui-algebra-reject path 'unit unit u))
     (unless (natnump n)
       (lispm-ui-algebra-reject path 'length 'natural n))
     n)
    (_ (lispm-ui-algebra-reject path 'length (list unit 'natural) value))))

(defun lispm-ui-algebra--size (bound demand unit path axis)
  "Resolve BOUND against DEMAND in UNIT along AXIS at PATH."
  (let (minimum maximum)
    (pcase bound
      ('intrinsic (setq minimum 0))
      (`(exact ,n)
       (setq minimum (lispm-ui-algebra--length n unit path) maximum minimum))
      (`(at-most ,n)
       (setq minimum 0 maximum (lispm-ui-algebra--length n unit path)))
      (`(at-least ,n) (setq minimum (lispm-ui-algebra--length n unit path)))
      (`(between ,lo ,hi)
       (setq minimum (lispm-ui-algebra--length lo unit path)
             maximum (lispm-ui-algebra--length hi unit path)))
      (_ (lispm-ui-algebra-reject path 'bound axis bound)))
    (when (and maximum (> minimum maximum))
      (lispm-ui-algebra-reject path 'empty-interval minimum maximum))
    (when (and maximum (> demand maximum))
      (lispm-ui-algebra-reject path axis demand maximum))
    (max minimum demand)))

(defun lispm-ui-algebra--properties (tag args parent path)
  "Validate TAG and its property list ARGS inside PARENT at PATH."
  (let ((keys (append '(:id :width :height :pointer)
                      (when (eq parent 'canvas) '(:x :y))
                      (pcase tag
                        ('text '(:value :face))
                        ('button '(:value :face :inset :outset))
                        ('icon nil)
                        ((or 'row 'column) '(:children :gap :align))
                        ((or 'canvas 'stack) '(:children))
                        (_ (lispm-ui-algebra-reject path 'element 'known-tag tag)))
                      nil)))
    (while args
      (let ((key (pop args)))
        (unless (and args (memq key keys))
          (lispm-ui-algebra-reject path 'property keys key))
        (setq keys (delq key keys))
        (pop args)))))

(defun lispm-ui-algebra--measure (args measure path)
  "Measure one unbroken line from ARGS using MEASURE, or reject at PATH."
  (let ((text (plist-get args :value)))
    (unless (and (stringp text) (not (string-match-p "[\r\n\t]" text)))
      (lispm-ui-algebra-reject path 'line 'single-line text))
    (unless measure
      (lispm-ui-algebra-reject path 'metrics 'measure nil))
    (let ((size (funcall measure text (plist-get args :face))))
      (unless (and (natnump (car-safe size)) (integerp (cdr-safe size))
                   (> (cdr size) 0))
        (lispm-ui-algebra-reject path 'metrics '(width . height) size))
      size)))

(defun lispm-ui-algebra-paint-bounds (node)
  "Return NODE's half-open paint rectangle (LEFT TOP RIGHT BOTTOM)."
  (let ((x (lispm-ui-algebra-node-x node)) (y (lispm-ui-algebra-node-y node))
        (r (lispm-ui-algebra-node-outset node)))
    (list (- x r) (- y r)
          (+ x (lispm-ui-algebra-node-width node) r)
          (+ y (lispm-ui-algebra-node-height node) r))))

(defun lispm-ui-algebra--check-paint (children tag width height path)
  "Check CHILDREN of TAG fit WIDTH by HEIGHT at PATH, including rings."
  (let ((check-flow (cl-some (lambda (n) (> (lispm-ui-algebra-node-outset n) 0))
                              children))
        previous)
    (dolist (child children)
      (let* ((id (lispm-ui-algebra-node-id child))
             (rect (lispm-ui-algebra-paint-bounds child))
             (here (append path (list id))))
        (pcase-let ((`(,left ,top ,right ,bottom) rect))
          (unless (and (>= left 0) (>= top 0) (<= right width) (<= bottom height))
            (lispm-ui-algebra-reject here 'paint-bounds rect (list 0 0 width height)))
          ;; Flow positions without outsets are disjoint by construction.
          (when (or (eq tag 'canvas)
                    (and (memq tag '(row column)) check-flow))
            (pcase-dolist (`(,other ,x ,y ,end-x ,end-y) previous)
              (when (and (< (max x left) (min end-x right))
                         (< (max y top) (min end-y bottom)))
                (lispm-ui-algebra-reject here 'overlap id other)))
            (push (cons id rect) previous)))))))

(defun lispm-ui-algebra--arrange (tag children gap align width height)
  "Place CHILDREN of TAG with GAP and ALIGN in WIDTH by HEIGHT."
  (let ((cursor 0))
    (dolist (child children)
      (let* ((row (eq tag 'row))
             (w (lispm-ui-algebra-node-width child))
             (h (lispm-ui-algebra-node-height child))
             (room (if row (- height h) (- width w)))
             (offset (pcase align ('start 0) ('center (/ room 2)) ('end room))))
        (setf (lispm-ui-algebra-node-x child) (if row cursor offset)
              (lispm-ui-algebra-node-y child) (if row offset cursor))
        (cl-incf cursor (+ gap (if row w h)))))))

(defun lispm-ui-algebra--get (args key default)
  "Read KEY from ARGS, reserving DEFAULT for an absent property."
  (if (plist-member args key) (plist-get args key) default))

(defun lispm-ui-algebra--build (spec unit measure targets path parent index)
  "Build SPEC in UNIT with MEASURE, recording TARGETS below PATH.
PARENT and INDEX identify the enclosing constructor and child position."
  (unless (and (consp spec) (proper-list-p spec))
    (lispm-ui-algebra-reject path 'element 'list spec))
  (let* ((tag (car spec))
         (args (cdr spec))
         (id (lispm-ui-algebra--get args :id index))
         (path (append path (list id)))
         (flow (memq tag '(row column)))
         (align (lispm-ui-algebra--get args :align 'start))
         (pointer (lispm-ui-algebra--get args :pointer
                                         (if (eq tag 'button) 'capture 'pass)))
         (children (plist-get args :children))
         (number (lambda (key)
                   (lispm-ui-algebra--length
                    (lispm-ui-algebra--get args key (list unit 0)) unit path)))
         (gap (funcall number :gap))
         (w 0) (h 0) nodes)
    (lispm-ui-algebra--properties tag args parent path)
    (unless (and id (proper-list-p children))
      (lispm-ui-algebra-reject path 'structure 'id-and-children spec))
    (unless (memq align '(start center end))
      (lispm-ui-algebra-reject path 'align '(start center end) align))
    (unless (memq pointer '(pass capture block))
      (lispm-ui-algebra-reject path 'pointer '(pass capture block) pointer))
    (when (eq pointer 'capture)
      (unless (plist-get args :id)
        (lispm-ui-algebra-reject path 'target 'explicit-id nil))
      (when (gethash id targets)
        (lispm-ui-algebra-reject path 'duplicate-target 'unique id))
      (puthash id t targets))
    (pcase tag
      ((or 'text 'button)
       (let ((size (lispm-ui-algebra--measure args measure path)))
         (setq w (+ (car size) (* 2 (funcall number :inset))) h (cdr size))))
      ('icon (setq w 1 h 1))
      (_
       (let ((seen (make-hash-table :test #'equal)))
         (cl-loop for child in children for i from 0
                  for node = (lispm-ui-algebra--build child unit measure targets path tag i)
                  for name = (lispm-ui-algebra-node-id node)
                  for right = (+ (lispm-ui-algebra-node-x node)
                                 (lispm-ui-algebra-node-width node))
                  for bottom = (+ (lispm-ui-algebra-node-y node)
                                  (lispm-ui-algebra-node-height node))
                  do (when (gethash name seen)
                       (lispm-ui-algebra-reject path 'duplicate-id 'unique name))
                  do (puthash name t seen)
                  do (setq w (if (eq tag 'row) (+ w right (if nodes gap 0)) (max w right))
                           h (if (eq tag 'column) (+ h bottom (if nodes gap 0)) (max h bottom)))
                  do (push node nodes)))
       (setq nodes (nreverse nodes))))
    (setq w (lispm-ui-algebra--size (lispm-ui-algebra--get args :width 'intrinsic)
                                    w unit path 'width)
          h (lispm-ui-algebra--size (lispm-ui-algebra--get args :height 'intrinsic)
                                    h unit path 'height))
    (when (and (eq pointer 'capture) (zerop (* w h)))
      (lispm-ui-algebra-reject path 'target 'positive-area (cons w h)))
    (when flow (lispm-ui-algebra--arrange tag nodes gap align w h))
    (lispm-ui-algebra--check-paint nodes tag w h path)
    (lispm-ui-algebra--node
     :tag tag :id id :unit unit :x (funcall number :x) :y (funcall number :y)
     :width w :height h :outset (funcall number :outset) :pointer pointer
     :children nodes)))

(cl-defun lispm-ui-algebra-plan (spec &key (unit 'px) measure)
  "Check SPEC and return a `lispm-ui-algebra-node' or signal a constraint error.
UNIT is px or cell.  MEASURE takes a string and a face and returns
\(WIDTH . HEIGHT) in UNIT.  It is called once per text or button.
Lengths are (UNIT N), with N a natural number.  Width and height are
intrinsic, (exact LENGTH), (at-most LENGTH), (at-least LENGTH) or
\(between LOW HIGH).  No branch silently truncates content.

Leaves are text and button with :value and optional :face, and icon.
Button :inset reserves horizontal space per side, :outset reserves paint.
Row and column take :children, :gap and cross-axis :align (start, center
or end).  Canvas positions children by :x and :y.  Stack alone allows
overlap, in paint order.  :pointer is pass, block or capture.  Capturing
nodes (buttons by default) require unique :id values."
  (unless (memq unit '(px cell))
    (lispm-ui-algebra-reject nil 'unit '(px cell) unit))
  (lispm-ui-algebra--build spec unit measure (make-hash-table :test #'equal)
                           nil nil 0))

(defun lispm-ui-algebra-hit (plan x y)
  "Return the topmost capturing id at X, Y of PLAN, or nil.
Stop at a blocking layer.  The right and bottom edges are exclusive."
  (catch 'hit
    (cl-labels ((visit (node left top)
                  (let ((dx (- left (lispm-ui-algebra-node-x node)))
                        (dy (- top (lispm-ui-algebra-node-y node))))
                    (when (and (<= 0 dx) (< dx (lispm-ui-algebra-node-width node))
                               (<= 0 dy) (< dy (lispm-ui-algebra-node-height node)))
                      (dolist (child (reverse (lispm-ui-algebra-node-children node)))
                        (visit child dx dy))
                      (pcase (lispm-ui-algebra-node-pointer node)
                        ('capture (throw 'hit (lispm-ui-algebra-node-id node)))
                        ('block (throw 'hit nil)))))))
      (visit plan x y)
      nil)))

(provide 'lispm-ui-algebra)
;;; lispm-ui-algebra.el ends here
