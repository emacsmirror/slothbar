;;; slothbar-bar-layout.el --- Pure multi-bar layout helpers -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.3
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Keywords: frames, hardware

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along
;; with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Pure normalization and geometry for slothbar bar groups.
;;
;; `slothbar-layouts' entries are plists with an optional `:output' selector
;; and `:start', `:center', and `:end' directives (with `:left' and `:right'
;; aliases).  Each directive holds a list of item plists: gap items
;; `(:gap-px PIXELS)' / `(:gap-weight NUMBER)' or bar references
;; `(:bar ID :width PIXELS :weight NUMBER :align ALIGN)'.
;; Referenced bars are resolved against flat `slothbar-bars' definitions by
;; their `:id'.  Bars not referenced by any layout become standalone groups
;; using the default output selector.
;;
;; Bars use `:width' for a fixed width or `:weight' for a share of the
;; remaining space.  A bar with neither fills the remaining space as if its
;; weight were 1.  Weighted bars and weighted gaps share the remaining space
;; using the same proportional allocation.

;;; Code:

(require 'cl-lib)

(cl-defstruct (slothbar-bar-layout-group
               (:constructor slothbar-bar-layout-group-create)
               (:copier nil))
  "A normalized group of bars laid out along one output edge."
  output
  items)

(cl-defstruct (slothbar-bar-layout-item
               (:constructor slothbar-bar-layout-item-create)
               (:copier nil))
  "A normalized bar or gap entry inside a layout group."
  kind
  config
  directive
  weight
  width
  align
  index)

(cl-defstruct (slothbar-bar-layout-placement
               (:constructor slothbar-bar-layout-placement-create)
               (:copier nil))
  "Computed placement for one bar layout item."
  item
  x
  width
  slot-width)

(defun slothbar-bar-layout--normalize-directive (key)
  "Return the normalized directive for KEY."
  (pcase key
    (:start :start)
    (:left :start)
    (:center :center)
    (:end :end)
    (:right :end)
    (_ (error "Unknown bar layout directive: %S" key))))

(defun slothbar-bar-layout--normalize-weight (value what)
  "Validate and return VALUE as a positive weight for WHAT."
  (unless (and (numberp value) (> value 0))
    (error "%s must be a positive number: %S" what value))
  (float value))

(defun slothbar-bar-layout--normalize-align (value)
  "Validate and return a bar's :align VALUE."
  (unless (memq value '(:start :center :end))
    (error "Bar :align must be :start, :center, or :end: %S" value))
  value)

(defun slothbar-bar-layout--normalize-output (output)
  "Validate OUTPUT as a layout output selector."
  (cond
   ((or (null output) (eq output :each) (stringp output)) output)
   ((and (listp output) (cl-every #'stringp output)) output)
   (t
    (error "Bar layout :output must be nil, a string, a list of strings, or :each: %S"
           output))))

(defun slothbar-bar-layout--explicit-width (config)
  "Return CONFIG's explicit :width, or nil."
  (when (plist-member config :width)
    (let ((width (plist-get config :width)))
      (unless (and (integerp width) (>= width 0))
        (error "Bar width must be a non-negative integer: %S" width))
      width)))

(defun slothbar-bar-layout--gap-item-p (item)
  "Return non-nil when ITEM is a gap plist."
  (and (listp item)
       (or (plist-member item :gap-px)
           (plist-member item :gap-weight))))

(defun slothbar-bar-layout--gap-item (item directive)
  "Normalize gap ITEM with DIRECTIVE."
  (cl-loop for key in item by #'cddr
           unless (memq key '(:gap-px :gap-weight))
           do (error "Unknown gap layout item key: %S" key))
  (let ((fixed (plist-member item :gap-px))
        (weight (plist-member item :gap-weight)))
    (when (and fixed weight)
      (error "Gap cannot set both :gap-px and :gap-weight: %S" item))
    (cond
     (fixed
      (let ((width (plist-get item :gap-px)))
        (unless (and (integerp width) (>= width 0))
          (error "Gap :gap-px must be a non-negative integer: %S" width))
        (slothbar-bar-layout-item-create
         :kind :gap :directive directive :width width :align :start)))
     (t
      (slothbar-bar-layout-item-create
       :kind :gap :directive directive
       :weight (slothbar-bar-layout--normalize-weight
                (plist-get item :gap-weight) "Gap :gap-weight")
       :align :start)))))

(defun slothbar-bar-layout--validate-placement (item)
  "Validate layout bar ITEM's placement keys."
  (when (plist-member item :stretch)
    (error "Bar layout item :stretch is not supported; use :weight: %S" item))
  (cl-loop for key in item by #'cddr
           unless (memq key '(:bar :weight :width :align))
           do (error "Unknown bar layout item key: %S" key)))

(defun slothbar-bar-layout--bar-item (config index item directive)
  "Normalize bar CONFIG at bar-definition INDEX with ITEM and DIRECTIVE."
  (when item
    (slothbar-bar-layout--validate-placement item))
  (let* ((explicit
          (cond
           ((and item (plist-member item :width))
            (slothbar-bar-layout--explicit-width item))
           ((plist-member config :width)
            (slothbar-bar-layout--explicit-width config))
           (t nil)))
         (specified
          (when (and item (plist-member item :weight))
            (slothbar-bar-layout--normalize-weight
             (plist-get item :weight) "Bar :weight")))
         (weight (cond (explicit nil)
                       (specified specified)
                       (t 1.0)))
         (align (cond
                 ((and item (plist-member item :align))
                  (plist-get item :align))
                 ((plist-member config :align)
                  (plist-get config :align))
                 (t :center))))
    (slothbar-bar-layout-item-create
     :kind :bar
     :config config
     :directive directive
     :weight weight
     :width explicit
     :align (slothbar-bar-layout--normalize-align align)
     :index index)))

(defun slothbar-bar-layout--validate-bar-definition (config)
  "Validate flat bar definition CONFIG."
  (unless (and (listp config)
               (or (null config) (keywordp (car config))))
    (error "Bar definition must be a plist: %S" config))
  (when (plist-member config :stretch)
    (error "Bar :stretch is not supported; use layout :weight: %S" config))
  (dolist (key '(:group :group-output :output :start :center :end
                 :left :right :weight))
    (when (plist-member config key)
      (error "Bar definition cannot use layout key %S: %S" key config))))

(defun slothbar-bar-layout--bar-definitions (bars)
  "Validate BARS and return (CONFIGS . ID-MAP).
CONFIGS is a list of (CONFIG . INDEX) in BAR order.  ID-MAP maps each
bar `:id' to its (CONFIG . INDEX) entry."
  (let ((id-map (make-hash-table :test 'equal))
        (configs nil))
    (cl-loop for config in bars
             for index from 0
             do (slothbar-bar-layout--validate-bar-definition config)
                (let ((id (plist-get config :id)))
                  (when (and id (gethash id id-map))
                    (error "Duplicate bar :id in `slothbar-bars': %S" id))
                  (when id
                    (puthash id (cons config index) id-map)))
                (push (cons config index) configs))
    (cons (nreverse configs) id-map)))

(defun slothbar-bar-layout--item-list (value)
  "Normalize a layout directive VALUE to a list of items."
  (cond
   ((null value) nil)
   ((and (listp value) (keywordp (car value))) (list value))
   ((listp value) value)
   (t (error "Bar layout directive must contain item plists: %S" value))))

(defun slothbar-bar-layout--group-directive-p (key)
  "Return non-nil when KEY is a bar group directive."
  (memq key '(:start :center :end :left :right)))

(defun slothbar-bar-layout--layout-item
    (item directive id-map referenced)
  "Normalize layout ITEM with DIRECTIVE.
Resolve `:bar' references through ID-MAP and mark referenced bar ids in
REFERENCED."
  (unless (and (listp item) (keywordp (car item)))
    (error "Bar layout item must be a plist: %S" item))
  (if (slothbar-bar-layout--gap-item-p item)
      (slothbar-bar-layout--gap-item item directive)
    (unless (plist-member item :bar)
      (error "Bar layout item must reference :bar or be a gap: %S" item))
    (let* ((id (plist-get item :bar))
           (entry (and id (gethash id id-map))))
      (unless entry
        (error "Unknown bar :id in `slothbar-layouts': %S" id))
      (when (gethash id referenced)
        (error "Bar :id referenced more than once in `slothbar-layouts': %S"
               id))
      (puthash id t referenced)
      (pcase-let ((`(,config . ,index) entry))
        (slothbar-bar-layout--bar-item config index item directive)))))

(defun slothbar-bar-layout--layout-items (layout id-map referenced)
  "Parse LAYOUT plist against ID-MAP and REFERENCED.
Return (OUTPUT OUTPUT-SPECIFIED ITEMS)."
  (let (items (output nil) (output-specified nil))
    (cl-loop for (key value) on layout by #'cddr
             do (cond
                 ((eq key :output)
                  (when output-specified
                    (error "Duplicate layout :output key"))
                  (setq output (slothbar-bar-layout--normalize-output value)
                        output-specified t))
                 ((slothbar-bar-layout--group-directive-p key)
                  (let ((directive
                         (slothbar-bar-layout--normalize-directive key)))
                    (dolist (item (slothbar-bar-layout--item-list value))
                      (push (slothbar-bar-layout--layout-item
                             item directive id-map referenced)
                            items))))
                 (t (error "Unknown bar layout key: %S" key))))
    (list output output-specified (nreverse items))))

(defun slothbar-bar-layout--finish-group (output items)
  "Return a validated group for OUTPUT and ITEMS."
  (unless (cl-some (lambda (item)
                     (eq :bar (slothbar-bar-layout-item-kind item)))
                   items)
    (error "Bar group must contain at least one bar"))
  (slothbar-bar-layout-group-create :output output :items items))

(defun slothbar-bar-layout-normalize (layouts bars &optional default-output)
  "Normalize LAYOUTS against flat bar definitions BARS into groups.
LAYOUTS is a list of layout plists with optional `:output', `:start',
`:center', and `:end' directives.  BARS is a list of flat bar definition
plists.  DEFAULT-OUTPUT is the output selector for layouts and standalone
bars that omit `:output'.  Bars not referenced by any layout become
standalone groups using DEFAULT-OUTPUT."
  (let* ((default-output (slothbar-bar-layout--normalize-output default-output))
         (bar-data (slothbar-bar-layout--bar-definitions bars))
         (configs (car bar-data))
         (id-map (cdr bar-data))
         (referenced (make-hash-table :test 'equal))
         (layout-groups nil)
         (standalone-groups nil))
    (dolist (layout layouts)
      (unless (and (listp layout)
                   (or (null layout) (keywordp (car layout))))
        (error "Bar layout must be a plist: %S" layout))
      (let* ((parsed (slothbar-bar-layout--layout-items
                      layout id-map referenced))
             (output (if (nth 1 parsed) (nth 0 parsed) default-output))
             (items (nth 2 parsed)))
        (push (slothbar-bar-layout--finish-group output items)
              layout-groups)))
    (dolist (entry configs)
      (let* ((config (car entry))
             (index (cdr entry))
             (id (plist-get config :id)))
        (unless (and id (gethash id referenced))
          (push (slothbar-bar-layout--finish-group
                 default-output
                 (list (slothbar-bar-layout--bar-item
                        config index nil nil)))
                standalone-groups))))
    (append (nreverse layout-groups)
            (nreverse standalone-groups))))

(defun slothbar-bar-layout--distribute (total weights)
  "Distribute TOTAL integer pixels across positive WEIGHTS."
  (let* ((total (max 0 total))
         (sum (float (cl-reduce #'+ weights :initial-value 0.0)))
         (shares (cl-loop for weight in weights
                          collect (if (> sum 0)
                                      (floor (* total (/ weight sum)))
                                    0)))
         (remainder (- total
                       (cl-reduce #'+ shares :initial-value 0))))
    (cl-loop for share in shares
             for index from 0
             collect (if (< index remainder) (1+ share) share))))

(defun slothbar-bar-layout--align-offset (slot-width width align)
  "Return the offset for WIDTH within SLOT-WIDTH using ALIGN."
  (cl-case align
    (:start 0)
    (:center (floor (- slot-width width) 2))
    (:end (- slot-width width))))

(defun slothbar-bar-layout--placements
    (items slots actual-widths available)
  "Place ITEMS using SLOTS and ACTUAL-WIDTHS within AVAILABLE."
  (let ((by-directive (make-hash-table :test 'eq))
        (positions (make-hash-table :test 'eq)))
    (cl-loop for item in items
             for slot in slots
             for width in actual-widths
             do (let ((directive (or (slothbar-bar-layout-item-directive item)
                                     :start)))
                  (puthash directive
                           (append (gethash directive by-directive)
                                   (list (list item slot width)))
                           by-directive)))
    (cl-loop for directive in '(:start :center :end)
             do (let* ((entries (gethash directive by-directive))
                       (total (cl-loop for (_item slot _width) in entries
                                       sum slot))
                       (origin (pcase directive
                                 (:start 0)
                                 (:center (floor (- available total) 2))
                                 (:end (- available total)))))
                  (let ((slot-x origin))
                    (dolist (entry entries)
                      (pcase-let ((`(,item ,slot ,width) entry))
                        (puthash item
                                 (list slot-x slot width)
                                 positions)
                        (setq slot-x (+ slot-x slot)))))))
    (mapcar
     (lambda (item)
       (pcase-let* ((`(,slot-x ,slot-width ,width)
                     (gethash item positions))
                    (align (slothbar-bar-layout-item-align item))
                    (offset (slothbar-bar-layout--align-offset
                             slot-width width align)))
         (slothbar-bar-layout-placement-create
          :item item
          :x (+ slot-x offset)
          :width width
          :slot-width slot-width)))
     items)))

(defun slothbar-bar-layout--check (placements available)
  "Validate PLACEMENTS against AVAILABLE length."
  (dolist (placement placements)
    (let ((x (slothbar-bar-layout-placement-x placement))
          (width (slothbar-bar-layout-placement-width placement)))
      (when (or (< x 0) (> (+ x width) available))
        (error "Bar layout exceeds available length %S: %S"
               available placement))))
  (let ((sorted (sort (copy-sequence placements)
                      (lambda (a b)
                        (< (slothbar-bar-layout-placement-x a)
                           (slothbar-bar-layout-placement-x b))))))
    (cl-loop for previous in sorted
             for current in (cdr sorted)
             when (let ((prev-end (+ (slothbar-bar-layout-placement-x previous)
                                     (slothbar-bar-layout-placement-width
                                      previous))))
                    (and (> (slothbar-bar-layout-placement-width previous) 0)
                         (> (slothbar-bar-layout-placement-width current) 0)
                         (< (slothbar-bar-layout-placement-x current)
                            prev-end)))
             do (error "Bar layout overlaps: %S and %S"
                       previous current)))
  placements)

(defun slothbar-bar-layout (group available-length)
  "Lay out GROUP along AVAILABLE-LENGTH pixels.
Return a list of `slothbar-bar-layout-placement' in item order,
including placements for gap items."
  (let ((items (slothbar-bar-layout-group-items group)))
    (cond
     ((null items) nil)
     ((and (= 1 (length items))
           (eq :bar (slothbar-bar-layout-item-kind (car items)))
           (null (slothbar-bar-layout-item-directive (car items))))
      ;; A flat bar is an independent group: its slot is the whole edge.
      (let* ((item (car items))
             (width (or (slothbar-bar-layout-item-width item)
                        available-length))
             (placement
              (slothbar-bar-layout-placement-create
               :item item
               :x (slothbar-bar-layout--align-offset
                   available-length width
                   (slothbar-bar-layout-item-align item))
               :width width
               :slot-width available-length)))
        (slothbar-bar-layout--check (list placement) available-length)))
     (t
      (when (cl-some (lambda (item)
                       (null (slothbar-bar-layout-item-directive item)))
                     items)
        (error "Items without a directive must be the only bar in their group"))
      (let* ((fixed-width
              (cl-loop for item in items
                       when (null (slothbar-bar-layout-item-weight item))
                       sum (or (slothbar-bar-layout-item-width item) 0)))
             (leftover (max 0 (- available-length fixed-width)))
             (flex-items (cl-remove-if-not
                          (lambda (item)
                            (slothbar-bar-layout-item-weight item))
                          items))
             (flex-shares
              (slothbar-bar-layout--distribute
               leftover
               (mapcar #'slothbar-bar-layout-item-weight flex-items)))
             (flex-index 0)
             (slots nil)
             (widths nil))
        (dolist (item items)
          (if (slothbar-bar-layout-item-weight item)
              (let ((share (nth flex-index flex-shares)))
                (push share slots)
                (push share widths)
                (setq flex-index (1+ flex-index)))
            (let ((width (or (slothbar-bar-layout-item-width item) 0)))
              (push width slots)
              (push width widths))))
        (slothbar-bar-layout--check
         (slothbar-bar-layout--placements
          items (nreverse slots) (nreverse widths) available-length)
         available-length))))))

(provide 'slothbar-bar-layout)
;;; slothbar-bar-layout.el ends here
