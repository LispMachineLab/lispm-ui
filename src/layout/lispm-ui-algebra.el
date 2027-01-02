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
  tag id path unit x y width height outset pointer children
  value face role action fill margin-x padding gap align justify
  height-bound line-height inset)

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
                      (when (eq parent 'row) '(:margin-x))
                      (pcase tag
                        ('text '(:value :face))
                        ('paragraph '(:value :face :line-height))
                        ('button '(:value :face :inset :outset :role :action))
                        ('icon '(:value))
                        ('spacer nil)
                        ((or 'row 'column) '(:children :gap :align :padding :justify))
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

(defun lispm-ui-algebra--get (args key default)
  "Read KEY from ARGS, reserving DEFAULT for an absent property."
  (if (plist-member args key) (plist-get args key) default))

(defun lispm-ui-algebra--padding (args unit path)
  "Read the four insets of ARGS in UNIT at PATH in clockwise order."
  (if (not (plist-member args :padding))
      '(0 0 0 0)
    (let ((edges (plist-get args :padding)))
      (unless (and (proper-list-p edges) (length= edges 4))
        (lispm-ui-algebra-reject path 'padding '(top right bottom left) edges))
      (mapcar (lambda (edge) (lispm-ui-algebra--length edge unit path)) edges))))

(defun lispm-ui-algebra-copy-text (text)
  "Copy TEXT and the mutable face specifications held by its intervals."
  (when text
    (let ((copy (copy-sequence text)))
      (pcase-dolist (`(,start ,end ,props) (object-intervals text))
        (when-let* ((faces (plist-get props 'face))
                    ((consp faces)))
          (put-text-property start end 'face (copy-tree faces) copy)))
      copy)))

(defun lispm-ui-algebra--copy-id (id)
  "Own mutable parts of ID without copying any associated action."
  (cond ((consp id) (cons (lispm-ui-algebra--copy-id (car id))
                          (lispm-ui-algebra--copy-id (cdr id))))
        ((stringp id) (copy-sequence id))
        ((vectorp id) (apply #'vector (mapcar #'lispm-ui-algebra--copy-id id)))
        (t id)))

(defun lispm-ui-algebra--children (specs unit measure targets path tag competing)
  "Compile SPECS below PATH for TAG using UNIT, MEASURE and TARGETS.
COMPETING asks paragraphs for indivisible minima when sharing row space."
  (let ((seen (make-hash-table :test #'equal))
        (share (or competing
                   (and (eq tag 'row)
                        (> (cl-count-if (lambda (s) (eq (plist-get (cdr-safe s) :width) 'fill))
                                        specs)
                           1)))))
    (cl-loop for spec in specs for index from 0
             for node = (lispm-ui-algebra--prepare spec unit measure targets path tag index share)
             for id = (lispm-ui-algebra-node-id node)
             when (gethash id seen)
             do (lispm-ui-algebra-reject path 'duplicate-id 'unique id)
             do (puthash id t seen)
             collect node)))

(defun lispm-ui-algebra--demand (nodes tag gap)
  "Combine the minimum horizontal demands of NODES in TAG with GAP."
  (let ((width 0))
    (cl-loop for node in nodes for index from 0
             for w = (lispm-ui-algebra-node-width node)
             do (setq width
                      (if (eq tag 'row)
                          (+ width (if (zerop index) 0 gap)
                             (* 2 (lispm-ui-algebra-node-margin-x node)) w)
                        (max width (+ (lispm-ui-algebra-node-x node) w)))))
    width))

(defun lispm-ui-algebra--prepare (spec unit measure targets path parent index &optional competing)
  "Build SPEC in UNIT with MEASURE, recording TARGETS below PATH.
PARENT and INDEX identify the enclosing constructor and child position.
COMPETING marks a subtree sharing horizontal space with another fill."
  (unless (and (consp spec) (proper-list-p spec))
    (lispm-ui-algebra-reject path 'element 'list spec))
  (let* ((tag (car spec))
         (args (cdr spec))
         (id (lispm-ui-algebra--copy-id (lispm-ui-algebra--get args :id index)))
         (path (append path (list id)))
         (width (lispm-ui-algebra--get args :width 'intrinsic))
         (fill (eq width 'fill))
         (justify (lispm-ui-algebra--get args :justify 'start))
         (padding (lispm-ui-algebra--padding args unit path))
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
    (when (and fill (not (memq parent '(row column))))
      (lispm-ui-algebra-reject path 'fill '(row column) parent))
    (unless (memq justify '(start center end))
      (lispm-ui-algebra-reject path 'justify '(start center end) justify))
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
      ('paragraph
       (unless (and (stringp (plist-get args :value))
                    (> (funcall number :line-height) 0)
                    (or fill (eq (car-safe width) 'exact)))
         (lispm-ui-algebra-reject path 'paragraph '(text line-height width) args))
       (when (and fill competing)
         ;; Reserve indivisible glyphs before dividing spare row space.
         (dolist (s (string-glyph-split (plist-get args :value)))
           (unless (string-match-p "\\`[ \t\r\n]+\\'" s)
             (setq w (max w (car (lispm-ui-algebra--measure
                                  (list :value s :face (plist-get args :face)) measure path))))))))
      (_
       (setq nodes (lispm-ui-algebra--children children unit measure targets path tag competing)
             w (+ (nth 1 padding) (nth 3 padding)
                  (lispm-ui-algebra--demand nodes tag gap)))))
    (setq w (lispm-ui-algebra--size (if fill 'intrinsic width) w unit path 'width))
    (lispm-ui-algebra--node
     :tag tag :id id :path path :unit unit :x (funcall number :x) :y (funcall number :y)
     :width w :height h :fill fill :margin-x (funcall number :margin-x)
     :outset (funcall number :outset) :pointer pointer :children nodes
     :value (if (eq tag 'icon) (plist-get args :value)
              (lispm-ui-algebra-copy-text (plist-get args :value)))
     :inset (funcall number :inset) :face (copy-tree (plist-get args :face))
     :role (plist-get args :role) :action (plist-get args :action)
     :height-bound (lispm-ui-algebra--get args :height 'intrinsic)
     :line-height (funcall number :line-height)
     :padding padding :gap gap :align align :justify justify)))

(defun lispm-ui-algebra--paragraph (node measure wrap path)
  "Break NODE using MEASURE and WRAP after allocating its width at PATH."
  (unless (and measure wrap)
    (lispm-ui-algebra-reject path 'metrics '(measure wrap) nil))
  (let* ((width (lispm-ui-algebra-node-width node))
         (height (lispm-ui-algebra-node-line-height node))
         (face (lispm-ui-algebra-node-face node))
         (unit (lispm-ui-algebra-node-unit node))
         (fits (lambda (s)
                 (<= (car (lispm-ui-algebra--measure
                           (list :value s :face face) measure path)) width)))
         (lines (funcall wrap (lispm-ui-algebra-node-value node) fits)))
    (unless (and (proper-list-p lines) (cl-every #'stringp lines))
      (lispm-ui-algebra-reject path 'lines 'strings lines))
    ;; Breaking may normalize whitespace.  A faulty wrapper that drops or
    ;; reorders visible characters must fail even when every result fits.
    (let ((visible (lambda (s) (replace-regexp-in-string "[ \t\r\n]+" "" s))))
      (unless (equal-including-properties
               (funcall visible (lispm-ui-algebra-node-value node))
               (funcall visible (mapconcat #'identity lines "")))
        (lispm-ui-algebra-reject path 'content (lispm-ui-algebra-node-value node) lines)))
    (cl-loop for line in lines for index from 0
             for here = (append path (list index))
             for size = (lispm-ui-algebra--measure (list :value line :face face) measure here)
             do (when (> (car size) width)
                  (lispm-ui-algebra-reject here 'width (car size) width))
             do (when (> (cdr size) height)
                  (lispm-ui-algebra-reject here 'height (cdr size) height))
             collect (lispm-ui-algebra--node
                      :tag 'text :id index :path here :unit unit :value line :face face
                      :x 0 :y (* index height) :width (car size)
                      :height height :pointer 'pass :outset 0))))

(defun lispm-ui-algebra--distribute (node inner-width)
  "Distribute INNER-WIDTH among the flexible children of NODE."
  (let* ((children (lispm-ui-algebra-node-children node))
         (row (eq (lispm-ui-algebra-node-tag node) 'row))
         (count (cl-count-if #'lispm-ui-algebra-node-fill children))
         (extra (when row
                  (- inner-width (lispm-ui-algebra--demand
                                  children 'row (lispm-ui-algebra-node-gap node))))))
    (dolist (child children)
      (when (lispm-ui-algebra-node-fill child)
        (if row
            (let ((share (/ extra count)))
              (cl-incf (lispm-ui-algebra-node-width child) share)
              (cl-decf extra share)
              (cl-decf count))
          (setf (lispm-ui-algebra-node-width child) inner-width))))))

(defun lispm-ui-algebra--offset (alignment room)
  "Offset for ALIGNMENT in ROOM units of unused space."
  (pcase alignment ('start 0) ('center (/ room 2)) ('end room)))

(defun lispm-ui-algebra--arrange (node height)
  "Position the children of a flow NODE requiring HEIGHT, including padding."
  (pcase-let* ((`(,top ,right ,bottom ,left) (lispm-ui-algebra-node-padding node))
               (row (eq (lispm-ui-algebra-node-tag node) 'row))
               (children (lispm-ui-algebra-node-children node))
               (gap (lispm-ui-algebra-node-gap node))
               (w (- (lispm-ui-algebra-node-width node) left right))
               (h (lispm-ui-algebra-node-height node))
               (extra (if row (- w (lispm-ui-algebra--demand children 'row gap)) (- h height)))
               (cursor (lispm-ui-algebra--offset (lispm-ui-algebra-node-justify node) extra)))
    (dolist (child children)
      (let* ((cw (lispm-ui-algebra-node-width child))
             (ch (lispm-ui-algebra-node-height child))
             (margin (lispm-ui-algebra-node-margin-x child))
             (room (if row (- h top bottom ch) (- w cw)))
             (offset (lispm-ui-algebra--offset (lispm-ui-algebra-node-align node) room)))
        (setf (lispm-ui-algebra-node-x child) (+ left (if row (+ cursor margin) offset))
              (lispm-ui-algebra-node-y child) (+ top (if row offset cursor)))
        (cl-incf cursor (+ gap (if row (+ cw margin margin) ch)))))))

(defun lispm-ui-algebra--reflow (node measure wrap parent-path)
  "Resolve heights in NODE after width allocation with MEASURE and WRAP.
PARENT-PATH names its ancestors.  Only fresh unpublished nodes are mutated."
  (let* ((path (append parent-path (list (lispm-ui-algebra-node-id node))))
         (tag (lispm-ui-algebra-node-tag node))
         (padding (lispm-ui-algebra-node-padding node))
         (width (lispm-ui-algebra-node-width node))
         (height (lispm-ui-algebra-node-height node))
         (children (lispm-ui-algebra-node-children node)))
    (cond
     ((eq tag 'paragraph)
      (setq children (lispm-ui-algebra--paragraph node measure wrap path)
            height (* (length children) (lispm-ui-algebra-node-line-height node)))
      (setf (lispm-ui-algebra-node-children node) children))
     (t
      (when (memq tag '(row column))
        (lispm-ui-algebra--distribute node (- width (nth 1 padding) (nth 3 padding))))
      (cl-loop for child in children for i from 0
               do (lispm-ui-algebra--reflow child measure wrap path)
               do (let ((h (lispm-ui-algebra-node-height child)))
                    (setq height (if (eq tag 'column)
                                     (+ height h (if (zerop i) 0 (lispm-ui-algebra-node-gap node)))
                                   (max height (+ (lispm-ui-algebra-node-y child) h))))))
      (cl-incf height (+ (nth 0 padding) (nth 2 padding)))))
    (setf (lispm-ui-algebra-node-height node)
          (lispm-ui-algebra--size (lispm-ui-algebra-node-height-bound node) height
                                  (lispm-ui-algebra-node-unit node) path 'height))
    (let ((actual (lispm-ui-algebra-node-height node)))
      (when (and (eq (lispm-ui-algebra-node-pointer node) 'capture)
                 (zerop (* width actual)))
        (lispm-ui-algebra-reject path 'target 'positive-area (cons width actual)))
      (when (memq tag '(row column)) (lispm-ui-algebra--arrange node height))
      (lispm-ui-algebra--check-paint children tag width actual path))
    node))

(defun lispm-ui-algebra-walk (plan visit)
  "Call VISIT with each node of PLAN and its absolute x and y, in paint order."
  (cl-labels ((walk (node x y)
                (cl-incf x (lispm-ui-algebra-node-x node))
                (cl-incf y (lispm-ui-algebra-node-y node))
                (funcall visit node x y)
                (dolist (child (lispm-ui-algebra-node-children node))
                  (walk child x y))))
    (walk plan 0 0)))

(cl-defun lispm-ui-algebra-plan (spec &key (unit 'px) measure wrap)
  "Check SPEC and return a `lispm-ui-algebra-node' or signal a constraint error.
UNIT is px or cell.  MEASURE takes a string and a face and returns
\(WIDTH . HEIGHT) in UNIT.  WRAP takes a string and a fits predicate and
returns lines.  Every line is measured again against the allocated width
and the paragraph's :line-height.
Lengths are (UNIT N), with N a natural number.  Width and height are
intrinsic, (exact LENGTH), (at-most LENGTH), (at-least LENGTH) or
\(between LOW HIGH).  No branch silently truncates content.

Leaves are text and button with :value and optional :face, and icon.
Button :inset reserves horizontal space per side, :outset reserves paint.
Row and column take :children, :gap, :padding (top right bottom left),
main-axis :justify and cross-axis :align (start, center or end).  A child
with :width fill gets a share of spare row width or full column width.
A row child can reserve :margin-x on each side.  An empty spacer may fill.
Paragraphs take :width fill or an exact width, :value and :line-height.
Canvas positions children by :x and :y.  Stack alone allows
overlap, in paint order.  :pointer is pass, block or capture.  Capturing
nodes (buttons by default) require unique :id values."
  (unless (memq unit '(px cell))
    (lispm-ui-algebra-reject nil 'unit '(px cell) unit))
  (lispm-ui-algebra--reflow
   (lispm-ui-algebra--prepare spec unit measure (make-hash-table :test #'equal) nil nil 0)
   measure wrap nil))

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
