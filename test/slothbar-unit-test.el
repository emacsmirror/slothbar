;;; slothbar-unit-test.el --- Pure unit tests for slothbar  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.3
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Keywords: frames, hardware

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see <https://www.gnu.org/licenses/>.

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Unit tests for the pure parts of slothbar: layout, damage, and text draw
;; operations.  These need no X server or Wayland compositor.

;;; Code:

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory load-file-name))))

(require 'ert)
(require 'fontsloth-layout)

(require 'slothbar)
(require 'slothbar-backend)
(require 'slothbar-format)
(require 'slothbar-sysinfo)
(require 'slothbar-layout)
(require 'slothbar-bar-layout)
(require 'slothbar-module)
(require 'slothbar-date)
(require 'slothbar-draw-op)
(require 'slothbar-focus)
(require 'slothbar-volume)
(require 'slothbar-backlight)
(require 'slothbar-menu)
(require 'slothbar-dbusmenu)
(require 'slothbar-tray-sni)

(require 'slothbar-test-utils)

;; `slothbar-layout' only declares this variable; `slothbar.el' gives it a
;; defcustom value.  Define it here so tests can bind it dynamically.
(defvar slothbar-width 0)

(defun slothbar-unit--module (name width)
  "Create a module called NAME with WIDTH."
  (slothbar-module-create :name name :width width))

(defun slothbar-unit--group-names (layout)
  "Return LAYOUT's module names grouped by alignment."
  (mapcar (lambda (group)
            (mapcar #'slothbar-module-name group))
          layout))

(defun slothbar-unit--bar-placement (placements id)
  "Find the bar placement with configuration :id ID."
  (cl-find id placements
           :key (lambda (placement)
                  (plist-get
                   (slothbar-bar-layout-item-config
                    (slothbar-bar-layout-placement-item placement))
                   :id))
           :test #'equal))

(ert-deftest slothbar-unit-bar-layout-normalize-standalone ()
  "Unreferenced flat bars normalize into standalone groups."
  (let* ((bars (list (list :id "flat" :modules '((m)))
                     (list :id "wide" :width 100 :align :end)))
         (groups (slothbar-bar-layout-normalize nil bars "OUT"))
         (flat (car groups))
         (wide (cadr groups)))
    (should (= 2 (length groups)))
    (should (equal "OUT" (slothbar-bar-layout-group-output flat)))
    (should (= 1 (length (slothbar-bar-layout-group-items flat))))
    (let ((item (car (slothbar-bar-layout-group-items flat))))
      (should (equal (list :id "flat" :modules '((m)))
                     (slothbar-bar-layout-item-config item)))
      (should (eq :bar (slothbar-bar-layout-item-kind item)))
      (should (null (slothbar-bar-layout-item-directive item)))
      (should (= 1.0 (slothbar-bar-layout-item-weight item)))
      (should (= 0 (slothbar-bar-layout-item-index item)))
      (should (eq :center (slothbar-bar-layout-item-align item))))
    (let ((item (car (slothbar-bar-layout-group-items wide))))
      (should (= 100 (slothbar-bar-layout-item-width item)))
      (should (null (slothbar-bar-layout-item-weight item)))
      (should (eq :end (slothbar-bar-layout-item-align item)))
      (should (= 1 (slothbar-bar-layout-item-index item))))))

(ert-deftest slothbar-unit-bar-layout-normalize-layout ()
  "Layouts resolve :bar references, directives, gaps, and outputs."
  (let* ((bars (list (list :id "a") (list :id "b")
                     (list :id "c") (list :id "d")))
         (layout (list :output :each
                       :left (list (list :gap-px 4)
                                   (list :bar "a" :weight 1)
                                   (list :bar "b" :width 20 :align :end))
                       :center (list :bar "c")
                       :right (list (list :bar "d"))))
         (group (car (slothbar-bar-layout-normalize
                      (list layout) bars nil)))
         (items (slothbar-bar-layout-group-items group)))
    (should (eq :each (slothbar-bar-layout-group-output group)))
    (should (= 5 (length items)))
    (should (eq :gap (slothbar-bar-layout-item-kind (nth 0 items))))
    (should (= 4 (slothbar-bar-layout-item-width (nth 0 items))))
    (should (equal
             (mapcar (lambda (item)
                       (cons (plist-get (slothbar-bar-layout-item-config item)
                                        :id)
                             (slothbar-bar-layout-item-directive item)))
                     (cl-remove-if-not
                      (lambda (item)
                        (eq :bar (slothbar-bar-layout-item-kind item)))
                      items))
             '(("a" . :start) ("b" . :start)
               ("c" . :center) ("d" . :end))))
    (should (= 20 (slothbar-bar-layout-item-width (nth 2 items))))
    (should (eq :end (slothbar-bar-layout-item-align (nth 2 items))))))

(ert-deftest slothbar-unit-bar-layout-output-default ()
  "Layouts default output from the default and allow explicit overrides."
  (let* ((bars (list (list :id "a") (list :id "b")))
         (default-group
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :bar "a"))))
                bars "DEFAULT")))
         (explicit-group
          (car (slothbar-bar-layout-normalize
                (list (list :output "A"
                            :start (list (list :bar "b"))))
                bars "DEFAULT"))))
    (should (equal "DEFAULT" (slothbar-bar-layout-group-output default-group)))
    (should (equal "A" (slothbar-bar-layout-group-output explicit-group)))
    (should-error
     (slothbar-bar-layout-normalize
      (list (list :output 42 :start (list (list :bar "a"))))
      bars nil))))

(ert-deftest slothbar-unit-bar-layout-unreferenced-bars ()
  "Unreferenced bars remain standalone while referenced bars use layouts."
  (let* ((bars (list (list :id "used") (list :id "free")
                     (list :modules '((m)))))
         (layouts (list (list :output "A"
                              :start (list (list :bar "used")))))
         (groups (slothbar-bar-layout-normalize layouts bars "DEF")))
    (should (= 3 (length groups)))
    (should (equal "A" (slothbar-bar-layout-group-output (nth 0 groups))))
    (should (equal "used"
                   (plist-get (slothbar-bar-layout-item-config
                               (car (slothbar-bar-layout-group-items
                                     (nth 0 groups))))
                              :id)))
    (should (equal '("DEF" "DEF")
                   (mapcar #'slothbar-bar-layout-group-output
                           (cdr groups))))
    (should (equal '(("free") (nil))
                   (mapcar (lambda (group)
                             (mapcar (lambda (item)
                                       (plist-get
                                        (slothbar-bar-layout-item-config item)
                                        :id))
                                     (slothbar-bar-layout-group-items group)))
                           (cdr groups))))))

(ert-deftest slothbar-unit-bar-layout-validation ()
  "Invalid bar definitions and layout items signal errors."
  (should-error
   (slothbar-bar-layout-normalize
    nil (list (list :id "a" :output "A")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    nil (list (list :id "a" :group nil)) nil))
  (should-error
   (slothbar-bar-layout-normalize
    nil (list (list :id "a" :start nil)) nil))
  (should-error
   (slothbar-bar-layout-normalize
    nil (list (list :id "a" :weight 1)) nil))
  (should-error
   (slothbar-bar-layout-normalize
    nil (list (list :id "a") (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :bar "missing"))))
    (list (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :bar "a") (list :bar "a"))))
    (list (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :gap-px 4)))) nil nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :bogus 1)) (list (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :bar "a" :modules '((m))))))
    (list (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :bar "a" :gap-px 2))))
    (list (list :id "a")) nil))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :gap-px 4 :gap-weight 0.5))))
    nil nil)))

(ert-deftest slothbar-unit-bar-layout-weights ()
  "Weighted bars split available space by weight."
  (let* ((bars (list (list :id "a") (list :id "b")))
         (group
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :bar "a" :weight 1)
                                         (list :bar "b" :weight 3))))
                bars nil)))
         (placements (slothbar-bar-layout group 500))
         (a (slothbar-unit--bar-placement placements "a"))
         (b (slothbar-unit--bar-placement placements "b")))
    (should (= 0 (slothbar-bar-layout-placement-x a)))
    (should (= 125 (slothbar-bar-layout-placement-width a)))
    (should (= 125 (slothbar-bar-layout-placement-x b)))
    (should (= 375 (slothbar-bar-layout-placement-width b)))))

(ert-deftest slothbar-unit-bar-layout-fixed-and-flex ()
  "Fixed bars keep width while weighted bars share the remainder."
  (let* ((bars (list (list :id "fixed") (list :id "flex")))
         (group
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :bar "fixed" :width 100)
                                         (list :bar "flex"))))
                bars nil)))
         (placements (slothbar-bar-layout group 500))
         (fixed (slothbar-unit--bar-placement placements "fixed"))
         (flex (slothbar-unit--bar-placement placements "flex")))
    (should (= 0 (slothbar-bar-layout-placement-x fixed)))
    (should (= 100 (slothbar-bar-layout-placement-width fixed)))
    (should (= 100 (slothbar-bar-layout-placement-x flex)))
    (should (= 400 (slothbar-bar-layout-placement-width flex)))))

(ert-deftest slothbar-unit-bar-layout-directives ()
  "Start, center, and end blocks align to their edges."
  (let* ((bars (list (list :id "s") (list :id "c") (list :id "e")))
         (group
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :bar "s" :width 50))
                            :center (list (list :bar "c" :width 100))
                            :end (list (list :bar "e" :width 60))))
                bars nil)))
         (placements (slothbar-bar-layout group 500))
         (s (slothbar-unit--bar-placement placements "s"))
         (c (slothbar-unit--bar-placement placements "c"))
         (e (slothbar-unit--bar-placement placements "e")))
    (should (= 0 (slothbar-bar-layout-placement-x s)))
    (should (= 200 (slothbar-bar-layout-placement-x c)))
    (should (= 440 (slothbar-bar-layout-placement-x e)))))

(ert-deftest slothbar-unit-bar-layout-align ()
  "Fixed-width independent bars align within their available space."
  (dolist (case '((:start 0) (:center 200) (:end 400)))
    (let* ((bars (list (list :id "flat" :width 100 :align (car case))))
           (group
            (car (slothbar-bar-layout-normalize nil bars nil)))
           (placement (car (slothbar-bar-layout group 500))))
      (should (= (cadr case)
                 (slothbar-bar-layout-placement-x placement)))
      (should (= 100 (slothbar-bar-layout-placement-width placement))))))

(ert-deftest slothbar-unit-bar-layout-weighted-gaps ()
  "Fixed and weighted gaps share layout space with weighted bars."
  (let* ((bars (list (list :id "a") (list :id "b")))
         (group
          (car (slothbar-bar-layout-normalize
                (list (list :start
                            (list (list :gap-px 4)
                                  (list :bar "a" :weight 0.8)
                                  (list :gap-weight 0.2)
                                  (list :bar "b" :weight 1.0))))
                bars nil)))
         (placements (slothbar-bar-layout group 1004))
         (a (slothbar-unit--bar-placement placements "a"))
         (b (slothbar-unit--bar-placement placements "b")))
    (should (= 4 (slothbar-bar-layout-placement-x a)))
    (should (= 400 (slothbar-bar-layout-placement-width a)))
    (should (= 504 (slothbar-bar-layout-placement-x b)))
    (should (= 500 (slothbar-bar-layout-placement-width b)))))

(ert-deftest slothbar-unit-bar-layout-overlap-and-overflow ()
  "Overlapping and overlong layouts signal errors."
  (let* ((bars (list (list :id "a") (list :id "b")))
         (overlap
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :bar "a" :width 300))
                            :end (list (list :bar "b" :width 300))))
                bars nil))))
    (should-error (slothbar-bar-layout overlap 500)))
  (let ((overrun
         (car (slothbar-bar-layout-normalize
               nil (list (list :id "wide" :width 600)) nil))))
    (should-error (slothbar-bar-layout overrun 500))))

(ert-deftest slothbar-unit-layout-alignment ()
  "Modules are grouped by :left, :center, :right."
  (let* ((left (slothbar-unit--module "left" 10))
         (center (slothbar-unit--module "center" 10))
         (right (slothbar-unit--module "right" 10))
         (grouped (slothbar-layout
                   (list :left left :center center :right right))))
    (should (equal (slothbar-unit--group-names grouped)
                   '(("left") ("center") ("right")))))
  (let* ((first (slothbar-unit--module "first" 10))
         (second (slothbar-unit--module "second" 10)))
    ;; Without an instruction modules go to the right.
    (should (equal (slothbar-unit--group-names
                    (slothbar-layout (list first second)))
                   '(nil nil ("first" "second"))))))

(ert-deftest slothbar-unit-layout-coordinate ()
  "Coordinates respect left, centered, and right alignment."
  (let* ((m1 (slothbar-unit--module "a" 10))
         (m2 (slothbar-unit--module "b" 10))
         (m3 (slothbar-unit--module "c" 10))
         (layout (list (list m1) (list m2) (list m3)))
         (coords (slothbar-layout-coordinate layout 0 0 100)))
    (should (equal (mapcar #'car coords)
                   '((0 0) (45 0) (90 0)))))
  ;; The width argument is required for correctness; the defcustom is only a
  ;; compatibility default.
  (let* ((m1 (slothbar-unit--module "a" 10))
         (layout (list (list m1) nil nil))
         (slothbar-width 200))
    (should (equal (mapcar #'car
                           (slothbar-layout-coordinate layout 0 0))
                   '((0 0))))
    (should (equal (mapcar #'car
                           (slothbar-layout-coordinate layout 0 0 50))
                   '((0 0))))))

(ert-deftest slothbar-unit-layout-extents ()
  "Contiguous modules merge into one extent."
  (let* ((m1 (slothbar-unit--module "a" 30))
         (m2 (slothbar-unit--module "b" 25))
         (m3 (slothbar-unit--module "c" 100))
         (layout (list (list '(795 0) m1)
                       (list '(825 0) m2)
                       (list '(1400 0) m3))))
    (should (equal (slothbar-layout-extents layout)
                   '((795 850) (1400 1500))))))

(ert-deftest slothbar-unit-layout-subtract-extents ()
  "Damage is the part of the old extents not covered by the new ones."
  (should (equal (slothbar-layout-subtract-extents
                  '((0 180) (500 600))
                  '((0 168) (168 816)))
                 '((180 500) (600 816)))))

(defun slothbar-unit--glyph (char x)
  "Create a glyph position for CHAR at X."
  (fontsloth-layout-glyph-position-create
   :parent char :x x :y -10 :width 5 :height 10))

(ert-deftest slothbar-unit-text-draw-ops ()
  "Color commands split glyph runs and switch their colors."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (c (slothbar-unit--glyph ?c 12))
         (d (slothbar-unit--glyph ?d 18))
         (ops (slothbar-text-draw-ops
               (list a '(:push) '(:fg 1) b '(:pop) c))))
    (should (= (length ops) 3))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 0 ops)))
                   '(?a)))
    (should (eq (slothbar-draw-op-color (nth 0 ops))
                (slothbar-color-find 0 t)))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 1 ops)))
                   '(?b)))
    (should (eq (slothbar-draw-op-color (nth 1 ops))
                (slothbar-color-find 1 t)))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 2 ops)))
                   '(?c)))
    (should (eq (slothbar-draw-op-color (nth 2 ops))
                (slothbar-color-find 0 t)))))

(ert-deftest slothbar-unit-text-draw-ops-empty-runs ()
  "A color change before any glyph does not produce an empty run."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (ops (slothbar-text-draw-ops (list '(:fg 2) a))))
    (should (= (length ops) 1))
    (should (eq (slothbar-draw-op-color (car ops))
                (slothbar-color-find 2 t)))))

(cl-defstruct (slothbar-unit-backend (:include slothbar-backend))
  "A test backend."
  features)

(cl-defmethod slothbar-backend-add-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Accept module resources for the test backend."
  nil)

(cl-defmethod slothbar-backend-remove-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Release module resources for the test backend."
  nil)

(cl-defmethod slothbar-backend-draw-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Draw nothing for the test backend."
  nil)

(cl-defstruct (slothbar-unit-unsupported
               (:include slothbar-module)
               (:constructor slothbar-unit-unsupported-create))
  "A module that is unsupported on the test backend.")

(cl-defstruct (slothbar-unit-clickable
               (:include slothbar-module)
               (:constructor slothbar-unit-clickable-create))
  "A module that records pointer events."
  clicks
  hovers)

(cl-defmethod slothbar-module-click
  ((m slothbar-unit-clickable) x y button)
  "Record a click on M."
  (push (list x y button) (slothbar-unit-clickable-clicks m))
  t)

(cl-defmethod slothbar-module-hover
  ((m slothbar-unit-clickable) x y)
  "Record pointer motion over M."
  (push (list x y) (slothbar-unit-clickable-hovers m))
  t)

(cl-defmethod slothbar-module-supported-p
  ((_m slothbar-unit-unsupported) (_backend slothbar-unit-backend))
  "Pretend this module needs X-only facilities."
  nil)

(defvar slothbar-unit-action-capture nil
  "Capture data from the module action test command.")

(defun slothbar-unit-action-command ()
  "Record the current module action context for tests."
  (interactive)
  (setq slothbar-unit-action-capture
        (list slothbar-current-module
              slothbar-current-action
              slothbar-current-action-x
              slothbar-current-action-y))
  t)

(ert-deftest slothbar-unit-module-actions ()
  "Module keymaps and :actions sugar dispatch pointer actions."
  (let ((slothbar-unit-action-capture nil)
        (m (slothbar-module-create
            :name "actions"
            :actions
            '(:left slothbar-unit-action-command
              :scroll-up slothbar-unit-action-command))))
    (should (keymapp (slothbar-module--ensure-keymap m)))
    (should (slothbar-module-action m :left 7 8))
    (should (eq (nth 0 slothbar-unit-action-capture) m))
    (should (eq (nth 1 slothbar-unit-action-capture) :left))
    (should (= (nth 2 slothbar-unit-action-capture) 7))
    (should (= (nth 3 slothbar-unit-action-capture) 8))
    (should (slothbar-module-action m :scroll-up 0 0))
    (should (eq (nth 1 slothbar-unit-action-capture) :scroll-up))
    (should-not (slothbar-module-action m :scroll-down 0 0)))
  (let ((m (slothbar-unit-clickable-create :name "fallback" :width 10)))
    (should (slothbar-module-action m :left 2 3))
    (should (equal (slothbar-unit-clickable-clicks m)
                   '((2 3 :left))))
    (should-not (slothbar-module-action m :scroll-up 0 0)))
  (let* ((map (make-sparse-keymap))
         (m (slothbar-module-create :name "keymap" :keymap map)))
    (define-key map [mouse-1] (lambda () (interactive) t))
    (should (eq (slothbar-module--ensure-keymap m) map))))

(ert-deftest slothbar-unit-desired-group-specs ()
  "Layouts expand into placed bar specs."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar-bars
          (list (list :id "a") (list :id "b") (list :id "c")))
         (slothbar-layouts
          (list
           (list
            :output "A"
            :start (list (list :bar "a" :width 100)
                         (list :bar "b" :width 200))
            :end (list (list :bar "c" :width 50)))))
         (slothbar-default-output nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 3 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)
                                 (plist-get spec :layout)))
                         specs)
                 '(("a" "A" 0 100 t)
                   ("b" "A" 100 200 t)
                   ("c" "A" 950 50 t))))))))

(ert-deftest slothbar-unit-desired-gap-weight-specs ()
  "Weighted gaps affect bar geometry but do not create bar specs."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar-bars
          (list (list :id "a") (list :id "b")))
         (slothbar-layouts
          (list
           (list
            :output "A"
            :start (list (list :gap-px 4)
                         (list :bar "a" :weight 0.8)
                         (list :gap-weight 0.2)
                         (list :bar "b" :weight 1.0)))))
         (slothbar-default-output nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1004) (height . 700)))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 2 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)
                                 (plist-get spec :layout)))
                         specs)
                 '(("a" "A" 4 400 t)
                   ("b" "A" 504 500 t))))))))

(ert-deftest slothbar-unit-desired-group-each-output ()
  "Layout output :each expands per output with gaps."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A" "B")))
         (slothbar-bars
          (list (list :id "a") (list :id "b")))
         (slothbar-layouts
          (list
           (list
            :output :each
            :start (list (list :gap-px 10)
                         (list :bar "a" :weight 1)
                         (list :bar "b" :weight 1)))))
         (slothbar-default-output nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (display)
                 (pcase display
                   ("A" '((x-offset . 0) (y-offset . 0)
                          (width . 410) (height . 700)))
                   (_ '((x-offset . 0) (y-offset . 0)
                        (width . 210) (height . 700)))))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 4 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)))
                         specs)
                 '(("a" "A" 10 200) ("b" "A" 210 200)
                   ("a" "B" 10 100) ("b" "B" 110 100))))))))

(ert-deftest slothbar-unit-desired-default-output-specs ()
  "Layouts and standalone bars use slothbar-default-output when set."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A" "B")))
         (slothbar-bars
          (list (list :id "in-layout") (list :id "standalone")))
         (slothbar-layouts
          (list (list :start (list (list :bar "in-layout")))))
         (slothbar-default-output "A"))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 400) (height . 200)))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 2 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)))
                         specs)
                 '(("in-layout" "A") ("standalone" "A")))))))
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A" "B")))
         (slothbar-bars (list (list :id "standalone")))
         (slothbar-layouts nil)
         (slothbar-default-output :each))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 400) (height . 200)))))
      (should (equal
               (mapcar (lambda (spec)
                         (list (plist-get (plist-get spec :config) :id)
                               (plist-get spec :output)))
                       (slothbar--desired-bar-specs backend))
               '(("standalone" "A") ("standalone" "B")))))))

(ert-deftest slothbar-unit-reconcile-group-geometry ()
  "Reconciliation creates grouped bars with output-local and root geometry."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (slothbar-default-output nil)
         (slothbar-bars
          (list (list :id "a") (list :id "b") (list :id "c")))
         (slothbar-layouts
          (list
           (list
            :output "A"
            :start (list (list :bar "a" :width 100)
                         (list :bar "b" :width 200))
            :end (list (list :bar "c" :width 50))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars)
      (should (= 3 (length slothbar--bars)))
      (should
       (equal
        (mapcar (lambda (bar)
                  (list (slothbar-id bar)
                        (slothbar-local-x-offset bar)
                        (slothbar-x-offset bar)
                        (slothbar-pixel-width bar)))
                slothbar--bars)
        '((("a" "A") 0 10 100)
          (("b" "A") 100 110 200)
          (("c" "A") 950 960 50)))))))

(ert-deftest slothbar-unit-make-bar-geometry ()
  "Bar construction honors per-bar geometry overrides and fallbacks."
  (let* ((slothbar-height 20)
         (geometry '((x-offset . 10) (y-offset . 20)
                     (width . 800) (height . 600)))
         (bar (slothbar--make-bar
               nil '(:id "main" :width 400 :height 30
                     :offset-x 5 :offset-y 60 :bottom t)
               0 geometry "HDMI-1"))
         (fallback (slothbar--make-bar
                    nil '(:id "other") 1 geometry "HDMI-2")))
    (should (equal (slothbar-id bar) '("main" "HDMI-1")))
    (should (equal (slothbar-output bar) "HDMI-1"))
    (should (= 400 (slothbar-pixel-width bar)))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (= 5 (slothbar-x-offset bar)))
    (should (= 60 (slothbar-y-offset bar)))
    (should (slothbar-bottom bar))
    (should (equal (slothbar-id fallback) '("other" "HDMI-2")))
    (should (= 800 (slothbar-pixel-width fallback)))
    (should (= 20 (slothbar-pixel-height fallback)))
    (should (= 10 (slothbar-x-offset fallback)))
    (should (= 20 (slothbar-y-offset fallback)))
    (should-not (slothbar-bottom fallback))))

(ert-deftest slothbar-unit-reconcile-updates-id-bar ()
  "Reconciliation keeps an :id bar and updates its output and geometry."
  (let* ((backend (make-slothbar-unit-output-backend
                  :kind 'test :outputs '("A" "B")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (slothbar-default-output nil)
         (slothbar-bars
          (list (list :id "main" :modules nil :width 100)))
         (slothbar-layouts
          (list (list :output "A"
                      :start (list (list :bar "main"))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars)
      (should (= 1 (length slothbar--bars)))
      (let ((bar (car slothbar--bars)))
        (setq slothbar-layouts
              (list (list :output "B"
                          :start (list (list :bar "main")))))
        (setq slothbar-bars
              (list (list :id "main" :modules nil :width 400)))
        (slothbar--reconcile-bars)
        (should (= 1 (length slothbar--bars)))
        (should (eq bar (car slothbar--bars)))
        (should (equal (slothbar-output bar) "B"))
        (should (= 400 (slothbar-pixel-width bar)))
        (should (equal (slothbar-id bar) '("main" "B")))))))

(ert-deftest slothbar-unit-update-bar-by-id ()
  "An :id-tagged bar is updated in place, even when its output changes."
  (let* ((slothbar-modules nil)
         (backend (make-slothbar-unit-backend :kind 'test))
         (bar (slothbar-create
               :id '("main" "A")
               :config '(:id "main" :width 100 :height 20)
               :output "A" :pixel-width 100 :pixel-height 20
               :x-offset 1 :y-offset 2 :bottom nil))
         (spec (list
                :config '(:id "main" :width 400 :height 30
                          :offset-x 5 :offset-y 6)
                :index 0 :output "B")))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (should (slothbar--update-bar backend bar spec)))
    (should (equal (slothbar-id bar) '("main" "B")))
    (should (equal (slothbar-output bar) "B"))
    (should (= 400 (slothbar-pixel-width bar)))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (= 5 (slothbar-x-offset bar)))
    (should (= 6 (slothbar-y-offset bar)))
    (should (equal (slothbar--bar-key bar) '("main")))
    (should (equal (slothbar--spec-key spec) '("main")))))

(ert-deftest slothbar-unit-refresh-bottom-offset ()
  "Refresh computes the bottom offset from the bar height."
  (let* ((bar (slothbar-create
               :config '(:output :each :bottom t)
               :bottom t
               :output "A" :pixel-height 20 :pixel-width 100))
         (slothbar--bars (list bar))
         (slothbar--geometry-changed? nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 100)
                   (width . 800) (height . 200))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (= 280 (slothbar-y-offset bar)))))

(ert-deftest slothbar-unit-refresh-uses-bar-output ()
  "Refresh uses each bar's resolved output and honors :width."
  (let* ((bar-a (slothbar-create
                 :id 'a :config '(:output :each :width 300 :height 25
                                  :offset-x 10 :offset-y 5)
                 :output "A" :pixel-height 20))
         (bar-b (slothbar-create
                 :id 'b :config '(:output :each
                                  :offset-x 20 :offset-y 30)
                 :output "B" :pixel-height 20))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--geometry-changed? nil)
         (seen nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (display)
                 (push display seen)
                 (pcase display
                   ("A" '((x-offset . 0) (y-offset . 0)
                          (width . 1000) (height . 100)))
                   ("B" '((x-offset . 1000) (y-offset . 0)
                          (width . 1000) (height . 100)))
                   (_ (error "Unexpected output %S" display)))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (equal (nreverse seen) '("A" "B")))
    (should (= 300 (slothbar-pixel-width bar-a)))
    (should (= 25 (slothbar-pixel-height bar-a)))
    (should (= 20 (slothbar-pixel-height bar-b)))
    (should (= 1000 (slothbar-pixel-width bar-b)))
    (should (= 10 (slothbar-x-offset bar-a)))
    (should (= 5 (slothbar-y-offset bar-a)))
    (should (= 20 (slothbar-x-offset bar-b)))
    (should (= 30 (slothbar-y-offset bar-b)))))

(ert-deftest slothbar-unit-per-bar-font-px-sizes ()
  "Each bar binds its own precomputed font pixel sizes."
  (let* ((bar-a (slothbar-create :font-px-sizes [20]))
         (bar-b (slothbar-create :font-px-sizes [30]))
         (seen nil))
    (slothbar--with-bar bar-a
      (push slothbar-font-px-size seen))
    (slothbar--with-bar bar-b
      (push slothbar-font-px-size seen))
    (should (equal seen '([30] [20])))))

(ert-deftest slothbar-unit-volume-icon-click-mute ()
  "Volume clicks on the leading icon toggle mute."
  (let ((m (slothbar-volume-create)))
    (setf (slothbar-module-text-layout m)
          (list (fontsloth-layout-glyph-position-create :x 2 :width 8)))
    (should (equal (slothbar-volume--icon-region m) '(2 . 10)))
    (let (toggles)
      (cl-letf (((symbol-function 'slothbar-volume--toggle-mute)
                 (lambda (_m) (push t toggles))))
        (should-not (slothbar-module-click m 1 0 :left))
        (should-not toggles)
        (should (slothbar-module-click m 3 0 :left))
        (should (equal toggles '(t)))))))

(ert-deftest slothbar-unit-volume-mute-toggle ()
  "The amixer path sends a toggle command and refreshes the module."
  (let ((m (slothbar-volume-create))
        (volume-backend 'volume-amixer-backend)
        (calls nil)
        (refreshed nil))
    (cl-letf (((symbol-function 'volume-default-channel)
               (lambda () "Master"))
              ((symbol-function 'volume-amixer-call)
               (lambda (&rest args) (push args calls) "[0%] [off]"))
              ((symbol-function 'slothbar-module-update-status)
               (lambda (_m) nil))
              ((symbol-function 'slothbar-module--refresh-all-by-name)
               (lambda (name) (setq refreshed name))))
      (should (slothbar-volume--toggle-mute m))
      (should (cl-some (lambda (call) (member "toggle" call)) calls))
      (should (equal refreshed "volume")))))

(ert-deftest slothbar-unit-volume-channel-binding ()
  "Volume mutations bind the module channel for amixer."
  (let ((m (slothbar-volume-create :channel "Capture"))
        (volume-backend nil)
        (volume-amixer-current-channel "Master")
        (seen nil))
    (cl-letf (((symbol-function 'volume-set)
               (lambda (n) (push (list 'set n volume-amixer-current-channel)
                                 seen)))
              ((symbol-function 'volume-nudge)
               (lambda (n) (push (list 'nudge n volume-amixer-current-channel)
                                 seen)))
              ((symbol-function 'volume-default-channel)
               (lambda () "Master"))
              ((symbol-function 'slothbar-module-update-status)
               (lambda (_m) nil))
              ((symbol-function 'slothbar-module--refresh-all-by-name)
               (lambda (_name) nil)))
      (slothbar-volume--set-volume m 40)
      (slothbar-volume--nudge m 5)
      (should (equal (nreverse seen)
                     '((set 40 "Capture") (nudge 5 "Capture")))))))

(ert-deftest slothbar-unit-volume-hover-format ()
  "Volume hover state brightens only the hovered region."
  (let ((m (slothbar-volume-create))
        (status '(:percent 50 :muted nil)))
    (setf (slothbar-volume-hover-region m) 'progress)
    (should (string-match-p (regexp-quote "^B")
                            (alist-get ?p
                                       (slothbar-volume--format-fn-spec m status))))
    (setf (slothbar-volume-hover-region m) 'icon)
    (should (string-match-p (regexp-quote "^B")
                            (alist-get ?i
                                       (slothbar-volume--format-spec m status))))
    (setf (slothbar-volume-hover-region m) nil)
    (should-not (string-match-p
                 (regexp-quote "^B") (alist-get ?p (slothbar-volume--format-fn-spec m status))))))

(ert-deftest slothbar-unit-volume-hover-format-expands-icon ()
  "Hover color codes are part of the pre-layout format string."
  (let ((m (slothbar-volume-create)))
    (setf (slothbar-volume-hover-region m) 'icon)
    (cl-letf (((symbol-function 'slothbar-volume--get-status)
               (lambda (_m) '(:percent 50 :muted nil))))
      (should (string-match-p
               (regexp-quote "^B")
               (slothbar-volume-format-format m))))))

(ert-deftest slothbar-unit-backlight-hover-format ()
  "Backlight hover state brightens its progress bar."
  (let ((m (slothbar-backlight-create)))
    (cl-letf (((symbol-function 'slothbar-backlight-current-progress)
               (lambda () "bar")))
      (setf (slothbar-backlight-hover m) t)
      (should (string-match-p
               (regexp-quote "^B") (alist-get ?p (slothbar-backlight--format-fn-spec m)))))))

(ert-deftest slothbar-unit-date-hover-whole-module ()
  "Date hover covers the whole module area."
  (let ((m (slothbar-date-create)))
    (slothbar-module-hover m 1 0)
    (should (slothbar-date-hover m))
    (slothbar-module-hover m nil nil)
    (should-not (slothbar-date-hover m))))

(ert-deftest slothbar-unit-volume-progress-hit-region ()
  "The marked progress bar maps click positions to percentages."
  (let ((m (slothbar-volume-create))
        (slothbar-volume-progress-increment 50)
        (set-percent nil))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?v)
                (fontsloth-layout-glyph-position-create :x 10 :width 5)
                (fontsloth-layout-glyph-position-create :x 15 :width 5)
                (fontsloth-layout-glyph-position-create :x 20 :width 5)
                (fontsloth-layout-glyph-position-create :x 25 :width 5)
                '(:end-extent)))
    (should (equal (slothbar-volume--progress-region m) '(15 . 25)))
    (should (= 0 (slothbar-volume--percent-at-x m 15)))
    (should (= 50 (slothbar-volume--percent-at-x m 20)))
    (should (= 90 (slothbar-volume--percent-at-x m 24)))
    (should-not (slothbar-volume--percent-at-x m 25))
    (cl-letf (((symbol-function 'slothbar-volume--set-volume)
               (lambda (_m percent) (setq set-percent percent) t)))
      (should (slothbar-module-click m 20 0 :left))
      (should (= set-percent 50)))))

(ert-deftest slothbar-unit-volume-scroll-action ()
  "Scrolling nudges volume by the configured step."
  (let ((m (slothbar-volume-create))
        (slothbar-volume-scroll-step 7)
        (nudges nil))
    (cl-letf (((symbol-function 'slothbar-volume--nudge)
               (lambda (_m delta) (push delta nudges) t)))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (equal nudges '(-7 7))))))

(ert-deftest slothbar-unit-volume-status-plist ()
  "Volume status includes percentage and mute state."
  (let ((m (slothbar-volume-create))
        (volume-backend 'volume-amixer-backend))
    (cl-letf (((symbol-function 'volume-get) (lambda () 42))
              ((symbol-function 'volume-default-channel) (lambda () "Master"))
              ((symbol-function 'volume-amixer-call) (lambda (&rest _) "[42%] [off]")))
      (let ((status (slothbar-volume--get-status m)))
        (should (= 42 (plist-get status :percent)))
        (should (plist-get status :muted))
        (should (equal (alist-get ?i (slothbar-volume--format-spec m status))
                       (string (cdr (assoc -1 (slothbar-module-icon m))))))))))

(ert-deftest slothbar-unit-volume-backend-error ()
  "A volume backend failure retains the last good reading."
  (let ((module (slothbar-volume-create :name "volume")))
    (setf (slothbar-volume-last-status module) 42)
    (cl-letf (((symbol-function 'volume-get)
               (lambda ()
                 (error "Process `amixer get Capture' exited abnormally"))))
      (should (= 42 (plist-get (slothbar-volume--get-status module) :percent)))
      (should-not
       (condition-case nil
           (progn (slothbar-module-update-status module) nil)
         (error t)))
      (should (= 42 (slothbar-volume-last-status module))))))

(ert-deftest slothbar-unit-backlight-progress-hit-region ()
  "The marked backlight progress bar maps clicks to percentages."
  (let ((m (slothbar-backlight-create))
        (slothbar-backlight-progress-increment 50)
        (set-percent nil))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?b)
                (fontsloth-layout-glyph-position-create :x 10 :width 5)
                (fontsloth-layout-glyph-position-create :x 15 :width 5)
                (fontsloth-layout-glyph-position-create :x 20 :width 5)
                (fontsloth-layout-glyph-position-create :x 25 :width 5)
                '(:end-extent)))
    (should (equal (slothbar-backlight--progress-region m) '(15 . 25)))
    (should (= 0 (slothbar-backlight--percent-at-x m 15)))
    (should (= 50 (slothbar-backlight--percent-at-x m 20)))
    (should (= 90 (slothbar-backlight--percent-at-x m 24)))
    (should-not (slothbar-backlight--percent-at-x m 25))
    (cl-letf (((symbol-function 'slothbar-backlight--set-percent)
               (lambda (_m percent) (setq set-percent percent) t)))
      (should (slothbar-module-click m 20 0 :left))
      (should (= set-percent 50)))))

(ert-deftest slothbar-unit-backlight-scroll-action ()
  "Scrolling nudges the backlight in the expected direction."
  (let ((m (slothbar-backlight-create))
        (nudges nil))
    (cl-letf (((symbol-function 'slothbar-backlight--nudge)
               (lambda (_m up) (push up nudges) t)))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (equal nudges '(nil t))))))

(ert-deftest slothbar-unit-explicit-empty-bar-modules ()
  "A bar can explicitly opt out of the global module list."
  (let ((slothbar-modules (list (slothbar-module-create :name "global"))))
    (let ((bar (slothbar-create :config '(:modules nil))))
      (slothbar--construct-modules bar)
      (should-not (slothbar-module-list bar)))
    (let ((bar (slothbar-create :config '(:id "inherits"))))
      (slothbar--construct-modules bar)
      (should (= 1 (length (slothbar-module-list bar)))))))

(cl-defstruct (slothbar-unit-present-backend
               (:include slothbar-unit-backend))
  "A test backend that records presentations."
  presents)

(cl-defmethod slothbar-backend-present
  ((backend slothbar-unit-present-backend) bar _layout damage)
  "Record BAR and DAMAGE for BACKEND."
  (push (list bar damage)
        (slothbar-unit-present-backend-presents backend)))

(ert-deftest slothbar-unit-multi-bar-damage ()
  "A damaged bar is presented independently of the other bars."
  (let* ((backend (make-slothbar-unit-present-backend :kind 'test))
         (bar-a (slothbar-create :display-backend backend
                                 :pixel-width 100 :pixel-height 20))
         (bar-b (slothbar-create :display-backend backend
                                 :pixel-width 100 :pixel-height 20))
         (module-a (slothbar-module-create :name "a" :format "" :width 10))
         (module-b (slothbar-module-create :name "b" :format "" :width 10))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (slothbar--enabled t)
         (slothbar--geometry-changed? nil)
         (slothbar-modules nil))
    (setf (slothbar-module-list bar-a) (list module-a)
          (slothbar-module-list bar-b) (list module-b))
    (slothbar-refresh-modules)
    (should (= 2 (length (slothbar-unit-present-backend-presents backend))))
    (setf (slothbar-unit-present-backend-presents backend) nil
          (slothbar-module-needs-refresh? module-a) t)
    (slothbar-refresh-modules)
    (let ((presents (slothbar-unit-present-backend-presents backend)))
      (should (= 1 (length presents)))
      (should (eq (caar presents) bar-a))
      (should (cadar presents))
      (should-not (assq bar-b presents)))))

(ert-deftest slothbar-unit-click-dispatch ()
  "Clicks are routed to the module under the pointer."
  (let* ((left (slothbar-unit-clickable-create :name "left" :width 10))
         (right (slothbar-unit-clickable-create :name "right" :width 10))
         (slothbar--last-layout
          (list (list (list 0 0) left)
                (list (list 20 0) right)))
         (slothbar-height 30))
    (should (slothbar--click 5 10 :left))
    (should (equal (slothbar-unit-clickable-clicks left)
                   '((5 10 :left))))
    (should (null (slothbar-unit-clickable-clicks right)))
    (should (slothbar--click 25 3 :right))
    (should (equal (slothbar-unit-clickable-clicks right)
                   '((5 3 :right))))
    (should-not (slothbar--click 100 3 :left))))

(cl-defstruct (slothbar-unit-output-backend
               (:include slothbar-unit-backend))
  "A test backend with named outputs."
  outputs)

(cl-defmethod slothbar-backend-output-names
  ((backend slothbar-unit-output-backend))
  "Return the fake output names for BACKEND."
  (slothbar-unit-output-backend-outputs backend))

(cl-defstruct (slothbar-unit-singleton
               (:include slothbar-module))
  "A module that may only appear once across all bars.")

(cl-defmethod slothbar-module-singleton-id
  ((_m slothbar-unit-singleton))
  "A test singleton identifier."
  'unit-singleton)

(ert-deftest slothbar-unit-exit-cancels-orphan-module-timers ()
  "Exit reaches modules not currently reachable through a bar."
  (let* ((module (slothbar-module-create :name "orphan"))
         (slothbar--bars nil)
         (slothbar--bar nil)
         (slothbar--modules (list module))
         (exited nil))
    (cl-letf (((symbol-function 'slothbar-module-exit)
               (lambda (m)
                 (when (eq m module) (setq exited t))))
              ((symbol-function 'slothbar-focus--reset) #'ignore)
              ((symbol-function 'slothbar-sysinfo--reset) #'ignore))
      (slothbar-exit))
    (should exited)))

(ert-deftest slothbar-unit-module-refresh-timer-idempotent ()
  "Starting the module refresh timer cancels any existing timer first."
  (let ((slothbar--module-refresh-timer 'existing-timer)
        (cancelled nil)
        (scheduled nil))
    (cl-letf (((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer)))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) (setq scheduled 'new-timer) 'new-timer)))
      (slothbar--start-module-refresh-timer))
    (should (eq cancelled 'existing-timer))
    (should (eq scheduled 'new-timer))
    (should (eq slothbar--module-refresh-timer 'new-timer))))

(ert-deftest slothbar-unit-watch-slothbar-modules-fallback ()
  "The modules watcher reloads only bars inheriting slothbar-modules."
  (let ((inherited (slothbar-create :config '(:width 100)))
        (explicit (slothbar-create :config '(:modules nil)))
        (slothbar--bars nil)
        (slothbar-modules nil)
        (seen nil))
    (setq slothbar--bars (list inherited explicit))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar--reload-bar-modules)
               (lambda (bar) (push bar seen))))
      (slothbar--watch-slothbar-modules nil '(new-modules) 'set nil))
    (should (equal seen (list inherited)))))

(cl-defstruct (slothbar-unit-lifecycle
               (:include slothbar-module)
               (:constructor slothbar-unit-lifecycle-create))
  "A module that records its init and exit events."
  events)

(cl-defmethod slothbar-module-init ((m slothbar-unit-lifecycle))
  "Record initialization of M."
  (push 'init (slothbar-unit-lifecycle-events m))
  (setf (slothbar-module-initialized m) t))

(cl-defmethod slothbar-module-exit ((m slothbar-unit-lifecycle))
  "Record exit of M."
  (push 'exit (slothbar-unit-lifecycle-events m))
  (setf (slothbar-module-initialized m) nil))

(ert-deftest slothbar-unit-reconcile-invalid-layout-warns ()
  "Invalid bar layouts warn and leave existing bars intact."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (slothbar-default-output nil)
         (warnings nil)
         (slothbar-bars
          (list (list :id "keep" :width 100)))
         (slothbar-layouts
          (list (list :output "A"
                      :start (list (list :bar "keep" :width 100))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 500) (height . 500))))
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _)
                 (push message warnings)))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar--reconcile-bars)
      (should (= 1 (length slothbar--bars)))
      (let ((bar (car slothbar--bars)))
        (setq slothbar-bars
              (list (list :id "a") (list :id "b")))
        (setq slothbar-layouts
              (list
               (list
                :output "A"
                :start (list (list :bar "a" :width 300))
                :end (list (list :bar "b" :width 300)))))
        (slothbar--reconcile-bars)
        (should (= 1 (length slothbar--bars)))
        (should (eq bar (car slothbar--bars)))
        (should (= 1 (length warnings)))
        (should (string-match-p
                 "Invalid slothbar layout" (car warnings)))))))

(ert-deftest slothbar-unit-reconcile-replaces-bar-modules ()
  "Changing a running bar's :modules replaces those modules in place."
  (let* ((slothbar-modules nil)
         (backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (old-module (slothbar-unit-lifecycle-create :name "old"))
         (new-module (slothbar-unit-lifecycle-create :name "new"))
         (bar (slothbar-create
               :id '("main" "A")
               :config '(:id "main" :modules nil
                         :width 100 :height 20
                         :offset-x 0 :offset-y 0)
               :output "A" :pixel-width 100 :pixel-height 20
               :x-offset 0 :y-offset 0))
         (slothbar--backend backend)
         (slothbar--bars (list bar))
         (slothbar--enabled nil)
         (slothbar-default-output nil)
         (slothbar-bars
          (list (list :id "main"
                      :modules (list new-module)
                      :width 100 :height 20
                      :offset-x 0 :offset-y 0)))
         (slothbar-layouts
          (list (list :output "A"
                      :start (list (list :bar "main"))))))
    (setf (slothbar-module-list bar) (list old-module))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars))
    (should (eq bar (car slothbar--bars)))
    (should (equal (slothbar-module-list bar) (list new-module)))
    (should (equal (slothbar-unit-lifecycle-events old-module) '(exit)))
    (should (equal (slothbar-unit-lifecycle-events new-module) '(init)))))

(ert-deftest slothbar-unit-watch-slothbar-bars ()
  "Changing slothbar-bars while running schedules reconciliation."
  (let ((slothbar-bars '((:id old)))
        (slothbar--enabled t)
        (called nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar--reconcile-bars)
               (lambda () (setq called t))))
      (slothbar--watch-slothbar-bars nil '((:id new)) 'set nil))
    (should called)))

(ert-deftest slothbar-unit-watch-slothbar-layouts ()
  "Changing layouts or the default output schedules reconciliation."
  (let ((slothbar-layouts nil)
        (slothbar-default-output nil)
        (slothbar--enabled t)
        (called 0))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar--reconcile-bars)
               (lambda () (cl-incf called))))
      (slothbar--watch-slothbar-layouts nil '((:start)) 'set nil)
      (should (= 1 called))
      (slothbar--watch-slothbar-default-output nil :each 'set nil)
      (should (= 2 called))
      (slothbar--watch-slothbar-layouts nil '((:start)) 'let nil)
      (should (= 2 called))
      (slothbar--watch-slothbar-default-output nil :each 'let nil)
      (should (= 2 called)))))

(cl-defstruct (slothbar-unit-failing-init (:include slothbar-module))
  "A module whose initialization fails.")

(cl-defmethod slothbar-module-init ((_m slothbar-unit-failing-init))
  "Simulate a module that cannot start, e.g. missing /sys."
  (error "missing /sys"))

(cl-defstruct (slothbar-unit-failing-refresh (:include slothbar-module))
  "A module whose refresh fails.")

(cl-defmethod slothbar-module-refresh ((_m slothbar-unit-failing-refresh))
  "Simulate a module refresh failure."
  (error "refresh failed"))

(ert-deftest slothbar-unit-module-init-failure-contained ()
  "A failing module is disabled without aborting bar startup."
  (let* ((bad (make-slothbar-unit-failing-init :name "bad"))
         (good (slothbar-module-create :name "good"))
         (bar (slothbar-create :module-list (list bad good))))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (slothbar--init-modules bar)
      (should (equal (slothbar-module-list bar) (list good)))
      (should-not (slothbar-module-initialized bad)))))

(ert-deftest slothbar-unit-module-refresh-failure-contained ()
  "A failing refresh removes the module instead of signaling."
  (let* ((bad (make-slothbar-unit-failing-refresh :name "bad"))
         (bar (slothbar-create :module-list (list bad)))
         (slothbar--modules (list bad)))
    (setf (slothbar-module-bar bad) bar)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (should-not (slothbar--module-refresh-safe bad))
      (should (null (slothbar-module-list bar))))))

(ert-deftest slothbar-unit-startup-failure-recovery ()
  "A fatal startup error cleans up and clears `slothbar-mode'."
  (let ((slothbar-mode t)
        (exited nil)
        (cleaned nil))
    (cl-letf (((symbol-function 'slothbar--start)
               (lambda () (error "missing /sys")))
              ((symbol-function 'slothbar-exit)
               (lambda () (setq exited t)))
              ((symbol-function 'slothbar--cleanup-mode-hooks)
               (lambda () (setq cleaned t)))
              ((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (slothbar--start-safe)
      (should exited)
      (should cleaned)
      (should-not slothbar-mode))))

(ert-deftest slothbar-unit-singleton-bar-modules ()
  "Singleton modules are only constructed on the first bar that claims them."
  (let* ((bar-a (slothbar-create :config '(:modules nil)))
         (bar-b (slothbar-create :config '(:modules nil)))
         (one (make-slothbar-unit-singleton :name "one"))
         (two (make-slothbar-unit-singleton :name "two")))
    (setf (slothbar-module-list bar-a) (list one)
          (slothbar-config bar-b) (list :modules (list two)))
    (let ((slothbar--bars (list bar-a bar-b)))
      (slothbar--construct-modules bar-b)
      (should-not (slothbar-module-list bar-b)))
    (let ((bar-c (slothbar-create
                  :config (list :modules (list one two))))
          (slothbar--bars nil))
      (slothbar--construct-modules bar-c)
      (should (equal (slothbar-module-list bar-c) (list one))))))

(ert-deftest slothbar-unit-default-bar-config ()
  "An explicit bar list replaces the legacy default bar."
  (let ((slothbar-bars nil)
        (slothbar-modules nil))
    (should-not (slothbar--bar-configs)))
  (let ((slothbar-bars nil)
        (slothbar-modules '(slothbar-date-create)))
    (should (equal (slothbar--bar-configs) '(nil))))
  (let ((slothbar-bars '((:id one)))
        (slothbar-modules '(slothbar-date-create)))
    (should (equal (slothbar--bar-configs) '((:id one))))))

(ert-deftest slothbar-unit-bar-output-specs ()
  "Layouts expand per output, named output, or default output."
  (let ((backend (make-slothbar-unit-output-backend
                  :kind 'test :outputs '("A" "B")))
        (slothbar-bars
         (list (list :id 'each) (list :id 'listed)
               (list :id 'named) (list :id 'default)))
        (slothbar-layouts
         (list
          (list :output :each :start (list (list :bar 'each)))
          (list :output '("B" "C") :start (list (list :bar 'listed)))
          (list :output "A" :start (list (list :bar 'named)))))
        (slothbar-default-output nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 400) (height . 200)))))
      (should
       (equal
        (mapcar (lambda (spec)
                  (list (plist-get (plist-get spec :config) :id)
                        (plist-get spec :output)))
                (slothbar--desired-bar-specs backend))
        '((each "A") (each "B")
          (listed "B")
          (named "A")
          (default nil)))))))

(ert-deftest slothbar-unit-content-damage ()
  "Content damage covers old and new module rectangles."
  (let* ((module (slothbar-module-create :name "damage" :width 10))
         (old-layout (list (list (list 0 0) module)))
         (new-layout (list (list (list 5 0) module))))
    (should (equal (slothbar--content-damage
                    old-layout (list (cons module 10))
                    new-layout (list module))
                   '((0 15))))
    (should (equal (slothbar--merge-damage
                    '((0 10) (5 15) (20 30)))
                   '((0 15) (20 30))))))

(ert-deftest slothbar-unit-shifted-module-damage ()
  "A width change damages modules shifted by right alignment."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (module-a (slothbar-module-create :name "a" :width 10))
         (module-b (slothbar-module-create :name "b" :width 10))
         (bar (slothbar-create :display-backend backend
                               :pixel-width 100 :pixel-height 20
                               :module-list (list :right module-a module-b)))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--enabled t)
         (slothbar-modules (list :right module-a module-b))
         (presents nil))
    (setf (slothbar-placements bar)
          (slothbar-layout-coordinate
           (slothbar-layout (list :right module-a module-b)) 0 0 100))
    (setf (slothbar-module-needs-refresh? module-b) t)
    (cl-letf (((symbol-function 'slothbar-module-refresh)
               (lambda (module)
                 (when (eq module module-b)
                   (setf (slothbar-module-width module-b) 20))
                 nil))
              ((symbol-function 'slothbar-backend-present)
               (lambda (_backend _bar _layout damage)
                 (setq presents damage))))
      (slothbar-refresh-modules nil bar))
    (should (equal presents '((70 100))))))

(ert-deftest slothbar-unit-bar-local-refresh ()
  "Refreshing with a bar refreshes only that bar."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (module-a (slothbar-module-create :name "a" :width 10))
         (module-b (slothbar-module-create :name "b" :width 10))
         (bar-a (slothbar-create :id "a" :display-backend backend
                                 :module-list (list module-a)
                                 :pixel-width 100 :pixel-height 20))
         (bar-b (slothbar-create :id "b" :display-backend backend
                                 :module-list (list module-b)
                                 :pixel-width 100 :pixel-height 20))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (presented nil))
    (setf (slothbar-module-needs-refresh? module-a) t
          (slothbar-module-needs-refresh? module-b) t)
    (cl-letf (((symbol-function 'slothbar-backend-present)
               (lambda (_backend bar &rest _)
                 (push (slothbar-id bar) presented)))
              ((symbol-function 'slothbar-module-refresh)
               (lambda (_module) nil)))
      (slothbar-refresh-modules nil bar-a))
    (should (equal presented '("a")))))

(ert-deftest slothbar-unit-theme-change-updates-every-bar ()
  "Theme changes invalidate palettes and refresh every bar."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (m-a (slothbar-module-create :name "a"))
         (m-b (slothbar-module-create :name "b"))
         (bar-a (slothbar-create :display-backend backend
                                 :module-list (list m-a)))
         (bar-b (slothbar-create :display-backend backend
                                 :module-list (list m-b)))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--enabled t)
         (refreshed nil)
         (hidden nil)
         (shown nil)
         (modules-refreshed nil)
         (stored-bg (slothbar-module-rgb-background-color
                     (slothbar-module-colors m-a))))
    (setf (slothbar-placements bar-a) :a
          (slothbar-placements bar-b) :b
          (slothbar-palette-cache bar-a) :cache
          (slothbar-palette-cache bar-b) :cache
          (slothbar-module-palette-cache m-a) :cache
          (slothbar-module-palette-cache m-b) :cache)
    (cl-letf (((symbol-function 'slothbar--background-color)
               (lambda () 'background))
              ((symbol-function 'run-with-idle-timer)
               (lambda (_seconds _repeat function) (funcall function)))
              ((symbol-function 'slothbar--refresh)
               (lambda (&optional _) (setq refreshed t)))
              ((symbol-function 'slothbar-hide)
               (lambda () (setq hidden t)))
              ((symbol-function 'slothbar-show)
               (lambda () (setq shown t)))
              ((symbol-function 'slothbar-refresh-modules)
               (lambda (&optional _) (setq modules-refreshed t))))
      (slothbar--on-theme-change nil))
    (dolist (module (list m-a m-b))
      (should (slothbar-module-needs-refresh? module))
      (should-not (slothbar-module-palette-cache module)))
    (dolist (bar (list bar-a bar-b))
      (should-not (slothbar-palette-cache bar)))
    ;; Theme changes resolve through faces instead of rewriting stored colors.
    (should (eq stored-bg
                (slothbar-module-rgb-background-color
                 (slothbar-module-colors m-a))))
    (should-not refreshed)
    (should-not hidden)
    (should-not shown)
    (should modules-refreshed)
    (should-not (slothbar-placements bar-a))
    (should-not (slothbar-placements bar-b))))

(ert-deftest slothbar-unit-multi-bar-pointer-routing ()
  "Pointer motion and clicks are routed to the bar that received them."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (other-backend (make-slothbar-unit-backend :kind 'other))
         (bar-a (slothbar-create :id "a" :display-backend backend
                                 :pixel-width 100 :pixel-height 30))
         (bar-b (slothbar-create :id "b" :display-backend backend
                                 :pixel-width 100 :pixel-height 30))
         (module-a (slothbar-unit-clickable-create :name "a" :width 10))
         (module-b (slothbar-unit-clickable-create :name "b" :width 10))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (slothbar--enabled t))
    (setf (slothbar-placements bar-a)
          (list (list (list 10 0) module-a))
          (slothbar-placements bar-b)
          (list (list (list 0 0) module-b)))
    ;; Motion is dispatched to the receiving bar and uses bar-local coordinates.
    (should (slothbar--on-pointer-motion backend bar-b 4 5))
    (should (eq (slothbar-hovered-module bar-b) module-b))
    (should-not (slothbar-hovered-module bar-a))
    (should (equal (slothbar-unit-clickable-hovers module-b) '((4 5))))
    (should (slothbar--on-pointer-motion backend bar-a 12 5))
    (should (eq (slothbar-hovered-module bar-a) module-a))
    (should (eq (slothbar-hovered-module bar-b) module-b))
    (should (equal (slothbar-unit-clickable-hovers module-a) '((2 5))))
    ;; Leaving one bar clears only that bar's hover state.
    (slothbar--on-pointer-motion backend bar-b nil nil)
    (should-not (slothbar-hovered-module bar-b))
    (should (eq (slothbar-hovered-module bar-a) module-a))
    (should (equal (slothbar-unit-clickable-hovers module-b)
                   '((nil nil) (4 5))))
    ;; Clicks are dispatched to the correct bar and module.
    (should (slothbar--on-pointer-button backend bar-a 12 5 :left))
    (should (equal (slothbar-unit-clickable-clicks module-a)
                   '((2 5 :left))))
    (should-not (slothbar-unit-clickable-clicks module-b))
    (should (slothbar--on-pointer-button backend bar-b 4 5 :right))
    (should (equal (slothbar-unit-clickable-clicks module-b)
                   '((4 5 :right))))
    ;; Events from a different backend are ignored.
    (should-not (slothbar--on-pointer-button
                 other-backend bar-a 12 5 :left))))

(ert-deftest slothbar-unit-module-gating ()
  "Unsupported modules are dropped during module construction."
  (let ((slothbar--backend (make-slothbar-unit-backend :kind 'test))
        (slothbar-modules
         (list (slothbar-module-create :name "plain")
               (slothbar-unit-unsupported-create :name "x-only"))))
    (slothbar--construct-modules)
    (should (equal (mapcar #'slothbar-module-name slothbar--modules)
                   '("plain")))))

(require 'slothbar-workspaces)

(ert-deftest slothbar-unit-ext-workspace-status ()
  "Ext-workspace state flags map to the documented status lists."
  (should (equal (slothbar-workspaces--ext-workspace-status nil nil)
                 '(:inactive)))
  (should (equal (slothbar-workspaces--ext-workspace-status t nil)
                 '(:current)))
  (should (equal (slothbar-workspaces--ext-workspace-status nil t)
                 '(:urgent)))
  (should (equal (slothbar-workspaces--ext-workspace-status t t)
                 '(:current :urgent))))

(ert-deftest slothbar-unit-ext-workspace-coordinate-order ()
  "Ext-workspace coordinates sort lexicographically."
  (should (slothbar-workspaces--ext-workspace-coordinate-lessp
           '(1) '(2)))
  (should (slothbar-workspaces--ext-workspace-coordinate-lessp
           '(1) '(1 0)))
  (should-not (slothbar-workspaces--ext-workspace-coordinate-lessp
               '(1 0) '(1)))
  (should-not (slothbar-workspaces--ext-workspace-coordinate-lessp
               '(1) '(1)))
  (cl-letf (((symbol-function 'slothbar-workspaces--workspace-coordinates)
             (lambda (workspace) (plist-get workspace :coordinates))))
    (should
     (equal (mapcar (lambda (workspace)
                      (plist-get workspace :name))
                    (slothbar-workspaces--ext-workspace-sort
                     (list '(:name "unset" :coordinates nil)
                           '(:name "second" :coordinates (2))
                           '(:name "first" :coordinates (1))
                           '(:name "first-b" :coordinates (1 0)))))
            '("first" "first-b" "second" "unset")))))

(ert-deftest slothbar-unit-color-parse-embedded-codes ()
  "Color codes parse correctly after literal text."
  (should (equal (slothbar-color-parse-string "a^1b")
                 '("a" (:bg :reset) (:fg 1) "b")))
  (should (equal (slothbar-color-parse-string "a^f1b")
                 '("a" (:font 1) "b")))
  (should (equal (slothbar-color-parse-string "a^1b^0c")
                 '("a" (:bg :reset) (:fg 1)
                   "b" (:bg :reset) (:fg 0) "c")))
  (should (equal (slothbar-color-parse-string "^R^12a^rb")
                 '((:reverse t) (:bg 2) (:fg 1) "a" (:reverse nil) "b")))
  (should (equal (slothbar-color-parse-string "a^1~b")
                 '("a" (:push) (:bg :reset) (:fg 1) "b")))
  (should (equal (slothbar-color-parse-string "^n")
                 '((:bg :reset) (:fg :reset) (:reverse nil)))))

(ert-deftest slothbar-unit-color-parse-state ()
  "Parser preserves reverse across color changes and resets with ^n."
  (should (equal (slothbar-color-parse-string "^R^1a^0b^rc")
                 '((:reverse t) (:bg :reset) (:fg 1) "a"
                   (:bg :reset) (:fg 0) "b" (:reverse nil) "c")))
  (should (equal (slothbar-color-parse-string "^12a^34b")
                 '((:bg 2) (:fg 1) "a" (:bg 4) (:fg 3) "b")))
  (should (equal (slothbar-color-parse-string "^R^n")
                 '((:reverse t) (:bg :reset) (:fg :reset) (:reverse nil)))))

(ert-deftest slothbar-unit-color-parse-balanced-forms ()
  "Parenthesized color forms may contain nested data."
  (should (equal (slothbar-color-parse-string
                  "^(:progress %p 10 (20 50 80))")
                 '((:progress %p 10 (20 50 80)))))
  (should (equal (slothbar-color-parse-string
                  "^(:zone %p -40 -64 -70 t)")
                 '((:zone %p -40 -64 -70 t))))
  (should (equal (slothbar-color-parse-string
                  "a^(:label \"a)\")b")
                 '("a" (:label "a)") "b")))
  (should (equal (slothbar-color-parse-string
                  "^(:outer (1 (2 3)))")
                 '((:outer (1 (2 3)))))))

(ert-deftest slothbar-unit-color-parse-extent-markers ()
  "Extent markers survive parsing as layout-only forms."
  (should (equal (slothbar-color-parse-string "^M0a^M;b")
                 '((:mark-extent ?0) "a" (:end-extent) "b")))
  (should (equal (slothbar-color-parse-string "^MZ")
                 '((:mark-extent ?Z))))
  (should (equal (slothbar-color-parse-string "^M;")
                 '((:end-extent))))
  (should (equal (slothbar-color-parse-string "^M abc")
                 '("^M abc")))
  (should (equal (slothbar-color-parse-string "")
                 '(""))))

(ert-deftest slothbar-unit-text-draw-ops-ignores-extent-markers ()
  "Extent markers do not create draw operations."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (ops (slothbar-text-draw-ops
               (list '(:mark-extent ?0) a '(:end-extent)))))
    (should (= (length ops) 1))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (car ops)))
                   '(?a)))))

(ert-deftest slothbar-unit-tray-sni-attention-overlay-layout ()
  "NeedsAttention uses the attention icon and renders overlays."
  (require 'slothbar-tray-sni)
  (require 'slothbar-tray)
  (let* ((normal (list 8 8 (make-string (* 8 8 4) 1)))
         (attention (list 8 8 (make-string (* 8 8 4) 2)))
         (overlay (list 4 4 (make-string (* 4 4 4) 3)))
         (item (slothbar-tray-sni--item-create
                :status "NeedsAttention"
                :image normal :attention-image attention
                :overlay-image overlay))
         (module (slothbar-tray-create))
         (slothbar-tray-sni--items (list item)))
    (slothbar-tray-sni--layout module)
    (let ((images (slothbar-module-images module)))
      (should (= 2 (length images)))
      (should (= 2 (aref (nth 4 (car images)) 0)))
      (should (= 3 (aref (nth 4 (cadr images)) 0))))))

(ert-deftest slothbar-unit-icon-preferred-subdirs ()
  "Preferred themes are returned in configured order and missing ones skipped."
  (let* ((root (make-temp-file "slothbar-preferred-" t))
         (alpha (expand-file-name "alpha" root))
         (beta (expand-file-name "beta" root)))
    (unwind-protect
        (progn
          (make-directory alpha)
          (make-directory beta)
          (should
           (equal
            (mapcar #'file-name-base
                    (slothbar-icon--preferred-subdirs
                     (list root) '("beta" "missing" "alpha")))
            '("beta" "alpha"))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-preferred-background ()
  "Preferred themes are selected from the frame background mode."
  (let* ((root (make-temp-file "slothbar-background-" t))
         (dark (expand-file-name "dark-theme" root))
         (light (expand-file-name "light-theme" root))
         (slothbar-icon-preferred-themes
          '((dark "dark-theme") (light "light-theme"))))
    (unwind-protect
        (progn
          (make-directory dark)
          (make-directory light)
          (cl-letf (((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'light)))
            (should
             (equal (mapcar #'file-name-base
                            (slothbar-icon--preferred-subdirs (list root)))
                    '("light-theme")))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-background-cache ()
  "Changing background mode does not reuse the previous directory cache."
  (let* ((root (make-temp-file "slothbar-bg-cache-" t))
         (dark (expand-file-name "dark-theme" root))
         (light (expand-file-name "light-theme" root))
         (slothbar-icon-preferred-themes
          '((dark "dark-theme") (light "light-theme"))))
    (unwind-protect
        (progn
          (make-directory dark)
          (make-directory light)
          (slothbar-icon-clear-cache)
          (cl-letf (((symbol-function 'slothbar-icon-roots)
                     (lambda () (list root)))
                    ((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'dark)))
            (should (member dark (slothbar-icon-dirs nil))))
          (cl-letf (((symbol-function 'slothbar-icon-roots)
                     (lambda () (list root)))
                    ((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'light)))
            (should (member light (slothbar-icon-dirs nil)))))
      (slothbar-icon-clear-cache)
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-preferred-cache-invalidation ()
  "Changing preferred themes clears the icon caches."
  (let ((slothbar-icon-preferred-themes '((dark "old-theme")))
        (cleared nil))
    (cl-letf (((symbol-function 'slothbar-icon-clear-cache)
               (lambda () (setq cleared t)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function))))
      (slothbar-icon--watch-preferred-themes
       nil '((dark "new-theme")) 'set nil)
      (should cleared))))

(ert-deftest slothbar-unit-icon-theme-inheritance-chain ()
  "Transitive Inherits entries resolve and stop on cycles."
  (let* ((root (make-temp-file "slothbar-inherit-" t))
         (child (expand-file-name "child" root))
         (parent (expand-file-name "parent" root))
         (grand (expand-file-name "grand" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (make-directory parent)
          (make-directory grand)
          (with-temp-file (expand-file-name "index.theme" child)
            (insert "[Icon Theme]\nInherits=parent\n"))
          (with-temp-file (expand-file-name "index.theme" parent)
            (insert "[Icon Theme]\nInherits=grand,child\n"))
          (should
           (equal (slothbar-icon--theme-inherited-dirs child (list root))
                  (list parent grand))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-height-selection ()
  "The resolver chooses the nearest available fixed-size icon."
  (let* ((root (make-temp-file "slothbar-height-" t))
         (small (expand-file-name "24x24/apps" root))
         (large (expand-file-name "48x48/apps" root))
         (small-icon (expand-file-name "height-icon.png" small))
         (large-icon (expand-file-name "height-icon.png" large)))
    (unwind-protect
        (progn
          (make-directory small t)
          (make-directory large t)
          (write-region "" nil small-icon)
          (write-region "" nil large-icon)
          (slothbar-test-write-icon-theme-cache root)
          (should (equal small-icon
                         (slothbar-icon-find "height-icon" (list root) 20)))
          (should (equal large-icon
                         (slothbar-icon-find "height-icon" (list root) 40))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-direct-theme-file ()
  "Icons directly in an explicit theme path are found."
  (let* ((root (make-temp-file "slothbar-direct-icon-" t))
         (icon (expand-file-name "steam.png" root)))
    (unwind-protect
        (progn
          (write-region "" nil icon)
          (should (equal icon
                         (slothbar-icon-find "steam" (list root)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-no-cache-fallback ()
  "A theme without icon-theme.cache is scanned directly."
  (let* ((root (make-temp-file "slothbar-no-cache-" t))
         (dir (expand-file-name "48x48/apps" root))
         (icon (expand-file-name "no-cache-icon.png" dir)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (write-region "" nil icon)
          (should (equal icon
                         (slothbar-icon-find "no-cache-icon" (list root)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-scalable-svg ()
  "Scalable SVG directories are valid fallback matches."
  (let* ((root (make-temp-file "slothbar-scalable-" t))
         (dir (expand-file-name "scalable/apps" root))
         (icon (expand-file-name "scalable-icon.svg" dir)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (write-region "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\"/>" nil icon)
          (slothbar-test-write-icon-theme-cache root)
          (should (equal icon
                         (slothbar-icon-find "scalable-icon" (list root) 24))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-sni-takeover ()
  "A secondary host promotes itself and retains items."
  (let ((slothbar-tray-sni--secondary-host t)
        (slothbar-tray-sni--service-owned nil)
        (slothbar-tray-sni--watcher-signal-objects '(watch-signal))
        (slothbar-tray-sni--host-service-owned t)
        (slothbar-tray-sni--items '(retained-item))
        (installed nil)
        (unregistered nil))
    (cl-letf (((symbol-function 'dbus-register-service)
               (lambda (&rest _) :primary-owner))
              ((symbol-function 'dbus-unregister-object)
               (lambda (object) (push object unregistered)))
              ((symbol-function 'dbus-unregister-service)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-tray-sni--install-primary-watcher)
               (lambda () (setq installed t))))
      (slothbar-tray-sni--take-over-watcher))
    (should installed)
    (should-not slothbar-tray-sni--secondary-host)
    (should-not slothbar-tray-sni--host-service-owned)
    (should (equal unregistered '(watch-signal)))
    (should (equal slothbar-tray-sni--items '(retained-item)))))

(ert-deftest slothbar-unit-sni-restore-legacy-service ()
  "Legacy string service entries restore at the default item path."
  (let ((slothbar-tray-sni--known-services '(":1.99"))
        (restored nil))
    (cl-letf (((symbol-function 'dbus-get-name-owner)
               (lambda (&rest _) ":1.99"))
              ((symbol-function 'slothbar-tray-sni--add-item)
               (lambda (service path) (setq restored (cons service path)))))
      (slothbar-tray-sni--restore-known-items))
    (should (equal restored '(":1.99" . "/StatusNotifierItem")))))

(ert-deftest slothbar-unit-sni-watcher-entry ()
  "Watcher entries accept service/path and service:path forms."
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  ":1.23/org/ayatana/NotificationItem/steam")
                 '(":1.23" . "/org/ayatana/NotificationItem/steam")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  ":1.23:/org/ayatana/NotificationItem/steam")
                 '(":1.23" . "/org/ayatana/NotificationItem/steam")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  "org.kde.StatusNotifierItem-1")
                 '("org.kde.StatusNotifierItem-1"
                   . "/StatusNotifierItem")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  "org.example.Item/given/path")
                 '("org.example.Item" . "/given/path"))))

(ert-deftest slothbar-unit-tray-sni-icon-name-lookup ()
  "IconName resolves a PNG under a supplied theme path."
  (require 'slothbar-tray-sni)
  (let ((dir (make-temp-file "slothbar-icons-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "hicolor/48x48/apps" dir) t)
          (let ((path (expand-file-name "hicolor/48x48/apps/test-icon.png" dir)))
            (write-region "" nil path)
            (slothbar-test-write-icon-theme-cache dir)
            (should (equal path
                           (slothbar-tray-sni--find-icon
                            "test-icon" (list dir))))))
      (delete-directory dir t))))

(ert-deftest slothbar-unit-tray-sni-image-decode ()
  "ARGB32 icon data converts and scales to RGBA."
  (require 'slothbar-tray-sni)
  (let ((image (slothbar-tray-sni--scale-image
                1 1 (unibyte-string #x80 #xff #x00 #x00) 2)))
    (should (= 2 (nth 0 image)))
    (should (= 2 (nth 1 image)))
    (should (equal (list (aref (nth 2 image) 0)
                         (aref (nth 2 image) 1)
                         (aref (nth 2 image) 2)
                         (aref (nth 2 image) 3))
                   '(255 0 0 128)))))

(ert-deftest slothbar-unit-workspaces-source-subscription ()
  "Each workspace source is set up and torn down once."
  (let ((slothbar-workspaces--source-subscribers (make-hash-table :test 'eq))
        (setups 0)
        (teardowns 0))
    (cl-letf (((symbol-function 'slothbar-workspaces--setup-source)
               (lambda (_source) (cl-incf setups)))
              ((symbol-function 'slothbar-workspaces--teardown-source)
               (lambda (_source) (cl-incf teardowns))))
      (slothbar-workspaces--subscribe-source 'ewmh)
      (slothbar-workspaces--subscribe-source 'ewmh)
      (should (= setups 1))
      (should (= 2 (gethash 'ewmh slothbar-workspaces--source-subscribers)))
      (slothbar-workspaces--unsubscribe-source 'ewmh)
      (should (= teardowns 0))
      (slothbar-workspaces--unsubscribe-source 'ewmh)
      (should (= teardowns 1))
      (should (= 0 (gethash 'ewmh slothbar-workspaces--source-subscribers))))))

(ert-deftest slothbar-unit-workspaces-scroll-actions ()
  "Workspace scroll actions move through the visible workspace list."
  (let* ((m (slothbar-workspaces-create))
         (cache (make-hash-table :test 'equal))
         (activated nil))
    (setf (slothbar-module-cache m) cache)
    (map-put! cache 'ws-list
              '(("1" (:current))
                ("2" (:inactive))
                ("3" (:inactive))))
    (cl-letf (((symbol-function 'slothbar-workspaces--activate)
               (lambda (index)
                 (push index activated)
                 t)))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (equal activated '(2 1)))))
  (let* ((m (slothbar-workspaces-create))
         (cache (make-hash-table :test 'equal)))
    (setf (slothbar-module-cache m) cache)
    (map-put! cache 'ws-list '(("only" (:current))))
    (should-not (slothbar-module-action m :scroll-down 0 0))))

(ert-deftest slothbar-unit-workspaces-click-regions ()
  "Workspace extent markers produce clickable x ranges."
  (let* ((m (slothbar-workspaces-create))
         (a (slothbar-unit--glyph ?1 10))
         (b (slothbar-unit--glyph ?\] 15))
         (c (slothbar-unit--glyph ?2 30)))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?0) a b '(:end-extent)
                '(:mark-extent ?1) c '(:end-extent)))
    (should (equal (slothbar-workspaces--click-regions m)
                   '((?0 10 20) (?1 30 35)))))
  (let ((spec (slothbar-workspaces--format-fn-spec
               '(("1" (:current)) ("2" (:inactive))))))
    (should (string-match-p "\\^M0" (alist-get ?w spec)))
    (should (string-match-p "\\^M;" (alist-get ?w spec)))))

(ert-deftest slothbar-unit-format-compile ()
  "Format tokens compile to the expected `format-spec' forms."
  (let ((fields '((:cpu . ?c) (:name . ?n) (:string . "s"))))
    (should (equal (slothbar-format-compile '("CPU " :cpu) fields)
                   "CPU %c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :width 4 :pad :zero :suffix "%"))
                    fields)
                   "%04c%%"))
    (should (equal (slothbar-format-compile
                    (list (cons :cpu 4))
                    fields)
                   "%4c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :pad :left :width 4))
                    fields)
                   "%-4c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :truncate :left :width 5))
                    fields)
                   "%<5c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :truncate :right :width 5))
                    fields)
                   "%>5c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :case :upper))
                    fields)
                   "%^c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :case :lower))
                    fields)
                   "%_c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :width 5 :precision 2))
                    fields)
                   "%5.2c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :prefix "[" :suffix "%]"))
                    fields)
                   "[%c%%]"))
    (should (equal (slothbar-format-compile
                    (list (list :anything :char ?z))
                    nil)
                   "%z"))
    (should (equal (slothbar-format-compile '(:string) fields)
                   "%s"))
    (should (equal (slothbar-format-compile '("100%" :cpu) fields)
                   "100%%%c"))
    (should (equal (slothbar-format-compile '("^1CPU^0 " :cpu) fields)
                   "^1CPU^0 %c"))))

(ert-deftest slothbar-unit-format-directives ()
  "Progress and zone directives compile to value-aware slots."
  (let* ((fields '((:cpu-usage . ?c) (:quality . ?q)))
         (progress (slothbar-format-compile-plan
                    '((:progress :cpu-usage 10 (20 50 80)))
                    fields))
         (progress-slot (car (slothbar-format-plan-slots progress)))
         (zone (slothbar-format-compile-plan
                '((:zone :quality 20 50 90 t))
                fields))
         (zone-slot (car (slothbar-format-plan-slots zone))))
    (should (eq :progress (slothbar-format-slot-kind progress-slot)))
    (should (eq :cpu-usage (slothbar-format-slot-source progress-slot)))
    (should (string-match-p "\\["
                            (slothbar-format-slot-value progress-slot 55)))
    (should (eq :zone (slothbar-format-slot-kind zone-slot)))
    (should (eq :quality (slothbar-format-slot-source zone-slot)))
    (should (stringp (slothbar-format-slot-value zone-slot 10)))
    (let ((zone-slot
           (car (slothbar-format-plan-slots
                 (slothbar-format-compile-plan
                  '((:zone :quality 20 50 90))
                  fields)))))
      (should (equal (slothbar-format-slot-value zone-slot 95)
                     "^4^;"))
      (should (equal (slothbar-format-slot-value zone-slot nil) ""))))
  (let* ((fields '((:cpu-usage . ?c) (:quality . ?q)))
         (styled (slothbar-format-compile-plan
                  '((:progress :cpu-usage 10 (20 50 80)
                    :fill ?# :blank ?. :right ?\] :left ?\[))
                  fields))
         (styled-slot (car (slothbar-format-plan-slots styled))))
    (should (equal (slothbar-format-slot-args styled-slot)
                   '(10 (20 50 80) :fill ?# :blank ?. :right ?\] :left ?\[)))
    (should (string-match-p "#" (slothbar-format-slot-value styled-slot 55))))
  (let* ((plan (slothbar-format-compile-plan
                '((:progress :cpu-usage 10 (20 50 80)))
                (slothbar-sysinfo-field-characters)))
         (slot (car (slothbar-format-plan-slots plan)))
         (spec (slothbar-sysinfo--format-values
                '((:cpu-usage . 55)) plan)))
    (should (string-match-p "\\[" (alist-get (slothbar-format-slot-char slot)
                                               spec)))))

(ert-deftest slothbar-unit-format-compile-format-spec ()
  "Compiled format strings work with `format-spec'."
  (let ((format
         (slothbar-format-compile
          (list (list :cpu :width 4 :pad :zero)
                " "
                (list :name :width 5 :truncate :right))
          '((:cpu . ?c) (:name . ?n)))))
    (should (equal format "%04c %>5n"))
    (should (equal (format-spec format '((?c . "12") (?n . "abcdef")))
                   "0012 abcde"))))

(ert-deftest slothbar-unit-format-compile-errors ()
  "The compiler rejects unknown fields and malformed options."
  (should-error (slothbar-format-compile '(:missing) '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :bogus 1))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :pad :middle))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :width -1))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile '(:cpu) '((:cpu . ?%)))))

(ert-deftest slothbar-unit-sysinfo-registry ()
  "Sysinfo fields have unique keys and resolve through the compiler."
  (let ((characters (mapcar #'slothbar-sysinfo-field-char
                            slothbar-sysinfo-fields))
        (keywords (mapcar #'slothbar-sysinfo-field-keyword
                          slothbar-sysinfo-fields)))
    (should (= (length characters)
               (length (delete-dups (copy-sequence characters)))))
    (should (= (length keywords)
               (length (delete-dups (copy-sequence keywords))))))
  (let ((field (slothbar-sysinfo-find-field :cpu-usage)))
    (should field)
    (should (= (slothbar-sysinfo-field-char field) ?c))
    (should (eq (slothbar-sysinfo-field-formatter field) 'percent))
    (should (eq (slothbar-sysinfo-find-field-by-char ?c) field)))
  (dolist (field slothbar-sysinfo-fields)
    (should (assq (slothbar-sysinfo-field-formatter field)
                  slothbar-sysinfo--formatters)))
  (should (equal (slothbar-sysinfo-compile-format
                  (list (list :cpu-usage :width 4 :suffix "%")))
                 "%4c%%")))

(ert-deftest slothbar-unit-sysinfo-formatters ()
  "Sysinfo formatters render values in their display units."
  (should (equal (slothbar-sysinfo-format-percent 42.4 0) "42"))
  (should (equal (slothbar-sysinfo-format-percent 42.4 1) "42.4"))
  (should (equal (slothbar-sysinfo-format-byte-count 0) "0B"))
  (should (equal (slothbar-sysinfo-format-byte-count 1024) "1.0KiB"))
  (should (equal (slothbar-sysinfo-format-byte-count 1536 0) "2KiB"))
  (should (equal (slothbar-sysinfo-format-rate 1024) "1.0KiB/s"))
  (should (equal (slothbar-sysinfo-format-duration 59) "59s"))
  (should (equal (slothbar-sysinfo-format-duration 3661) "1h 1m"))
  (should (equal (slothbar-sysinfo-format-duration 90061) "1d 1h"))
  (should (equal (slothbar-sysinfo-format-load 1.234) "1.23"))
  (should (equal (slothbar-sysinfo-format-frequency 3200000000) "3.2GHz"))
  (should (equal (slothbar-sysinfo-format-frequency 800000000) "800MHz"))
  (should (equal (slothbar-sysinfo-format-temperature 42.24 1) "42.2°C"))
  (let ((field (slothbar-sysinfo-find-field :cpu-usage)))
    (should (equal (slothbar-sysinfo-format-value field 42) "42"))
    (should (equal (slothbar-sysinfo-format-value field nil)
                   slothbar-sysinfo-missing))))

(ert-deftest slothbar-unit-sysinfo-parsers ()
  "Pure sysinfo parsers handle representative Linux data."
  (let ((meminfo
         (slothbar-sysinfo-parse-meminfo
          (concat "MemTotal:       16384000 kB\n"
                  "MemFree:         8000000 kB\n"
                  "MemAvailable:   12000000 kB\n"
                  "Buffers:          100000 kB\n"
                  "Cached:          4000000 kB\n"
                  "SwapTotal:       2000000 kB\n"
                  "SwapFree:        1500000 kB\n"))))
    (should (= (alist-get :memory-total meminfo)
               (* 16384000 1024)))
    (should (= (alist-get :memory-free meminfo)
               (* 8000000 1024)))
    (should (= (alist-get :memory-available meminfo)
               (* 12000000 1024)))
    (should (= (alist-get :swap-total meminfo)
               (* 2000000 1024))))
  (let* ((previous
          (slothbar-sysinfo-parse-cpu-stat
           "cpu  100 0 100 800 0 0 0 0 0 0\n"))
         (current
          (slothbar-sysinfo-parse-cpu-stat
           "cpu  200 0 150 900 0 0 0 0 0 0\n")))
    (should (= (alist-get :total previous) 1000))
    (should (= (alist-get :idle previous) 800))
    (should (= (slothbar-sysinfo-cpu-usage previous current) 60.0)))
  (let ((load (slothbar-sysinfo-parse-loadavg
               "0.50 0.25 0.10 3/123 4567\n")))
    (should (= (alist-get :load-1 load) 0.5))
    (should (= (alist-get :load-5 load) 0.25))
    (should (= (alist-get :running load) 3))
    (should (= (alist-get :total load) 123)))
  (should (= (slothbar-sysinfo-parse-uptime "12345.67 999.0\n")
             12345.67))
  (let* ((net (slothbar-sysinfo-parse-net-dev
               (concat "Inter-|   Receive                          |  Transmit\n"
                       " face |bytes    packets errs drop fifo frame compressed multicast|bytes    packets errs drop fifo colls carrier compressed\n"
                       "  eth0: 1000 10 0 0 0 0 0 0 2000 20 0 0 0 0 0 0\n")))
         (stats (cdr (assoc "eth0" net))))
    (should (= (alist-get :rx-bytes stats) 1000))
    (should (= (alist-get :rx-packets stats) 10))
    (should (= (alist-get :tx-bytes stats) 2000))
    (should (= (alist-get :tx-packets stats) 20)))
  (let ((os (slothbar-sysinfo-parse-os-release
             "NAME=\"Guix System\"\nID=guix\n")))
    (should (equal (cdr (assoc "NAME" os)) "Guix System"))
    (should (equal (cdr (assoc "ID" os)) "guix")))
  (let ((cpu (slothbar-sysinfo-parse-cpuinfo
              "model name\t: Example CPU\ncpu MHz\t\t: 3200.000\n")))
    (should (equal (alist-get :cpu-brand cpu) "Example CPU"))
    (should (= (alist-get :cpu-frequency cpu) 3200000000.0))))


(ert-deftest slothbar-unit-sysinfo-update-intervals ()
  "Sysinfo providers run only when their interval has elapsed."
  (let* ((state (slothbar-sysinfo-state-create))
         (calls nil)
         (slothbar-sysinfo--providers
          (list (cons 'once (lambda (_state _now)
                              (push 'once calls) '((:a . 1))))
                (cons 'fast (lambda (_state _now)
                              (push 'fast calls) '((:b . 2))))
                (cons 'slow (lambda (_state _now)
                              (push 'slow calls) '((:c . 3))))))
         (slothbar-sysinfo-intervals
          '((once . nil) (fast . 1) (slow . 10))))
    (slothbar-sysinfo-update state 100)
    (should (equal (reverse calls) '(once fast slow)))
    (should (= (alist-get :a (slothbar-sysinfo-state-values state)) 1))
    (should (= (alist-get :b (slothbar-sysinfo-state-values state)) 2))
    (should (= (alist-get :c (slothbar-sysinfo-state-values state)) 3))
    (setq calls nil)
    (slothbar-sysinfo-update state 100.5)
    (should (null calls))
    (slothbar-sysinfo-update state 101.1)
    (should (equal calls '(fast)))
    (setq calls nil)
    (slothbar-sysinfo-update state 111.1)
    (should (equal (reverse calls) '(fast slow)))
    (setq calls nil)
    (slothbar-sysinfo-update state 120 t)
    (should (equal (reverse calls) '(once fast slow)))))

(ert-deftest slothbar-unit-sysinfo-provider-cpu ()
  "The CPU provider tracks counters and exposes cpuinfo fields."
  (let ((stat "cpu  100 0 100 800 0 0 0 0 0 0\n")
        (cpuinfo (concat "processor\t: 0\n"
                         "model name\t: Example CPU\n"
                         "cpu MHz\t\t: 1000.000\n"
                         "processor\t: 1\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (cond ((equal path "/proc/stat") stat)
                       ((equal path "/proc/cpuinfo") cpuinfo)))))
      (let* ((state (slothbar-sysinfo-state-create))
             (first (slothbar-sysinfo--read-cpu state 0)))
        (should-not (alist-get :cpu-usage first))
        (should (equal (alist-get :cpu-brand first) "Example CPU"))
        (should (= (alist-get :cpu-frequency first) 1000000000.0))
        (should (= (alist-get :cpu-count first) 2))
        (setq stat "cpu  200 0 150 900 0 0 0 0 0 0\n")
        (let ((second (slothbar-sysinfo--read-cpu state 1)))
          (should (= (alist-get :cpu-usage second) 60.0)))))))

(ert-deftest slothbar-unit-sysinfo-provider-memory-network-disk ()
  "Memory, network, and disk providers derive their values from samples."
  (let ((meminfo (concat "MemTotal:       1000 kB\n"
                         "MemFree:         500 kB\n"
                         "MemAvailable:    750 kB\n"
                         "SwapTotal:       200 kB\n"
                         "SwapFree:         50 kB\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (when (equal path "/proc/meminfo") meminfo))))
      (let ((values (slothbar-sysinfo--read-memory
                     (slothbar-sysinfo-state-create) 0)))
        (should (= (alist-get :memory-total values) (* 1000 1024)))
        (should (= (alist-get :memory-used values) (* 250 1024)))
        (should (= (alist-get :memory-usage values) 25.0))
        (should (= (alist-get :swap-usage values) 75.0)))))
  (let ((netdev (concat "  eth0: 100 1 0 0 0 0 0 0 200 2 0 0 0 0 0 0\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (when (equal path "/proc/net/dev") netdev))))
      (let ((state (slothbar-sysinfo-state-create)))
        (let ((first (slothbar-sysinfo--read-network state 100)))
          (should (equal (alist-get :net-interface first) "eth0"))
          (should (= (alist-get :net-down first) 0.0))
          (should (= (alist-get :net-up first) 0.0)))
        (setq netdev "  eth0: 1100 1 0 0 0 0 0 0 2200 2 0 0 0 0 0 0\n")
        (let ((second (slothbar-sysinfo--read-network state 110)))
          (should (= (alist-get :net-down second) 100.0))
          (should (= (alist-get :net-up second) 200.0))))))
  (cl-letf (((symbol-function 'file-system-info)
             (lambda (_path) '(1000 250 0))))
    (let ((values (slothbar-sysinfo--read-disk
                   (slothbar-sysinfo-state-create) 0)))
      (should (= (alist-get :disk-total values) 1000))
      (should (= (alist-get :disk-used values) 750))
      (should (= (alist-get :disk-usage values) 75.0)))))

(ert-deftest slothbar-unit-sysinfo-module-render ()
  "Sysinfo module rendering applies field formatting and missing values."
  (let* ((values '((:cpu-usage . 42) (:memory-usage . 17)))
         (format (slothbar-sysinfo-compile-format
                  '((:cpu-usage :width 3 :suffix "%")
                    " "
                    (:memory-usage :width 3 :suffix "%")))))
    (should (equal (slothbar-sysinfo--render format values)
                   " 42%  17%"))
    (should (equal (slothbar-sysinfo--render "%c" nil) "--"))))

(ert-deftest slothbar-unit-sysinfo-directives-before-layout ()
  "Sysinfo directives become trusted markup before field substitution."
  (let* ((plan (slothbar-format-compile-plan
                '((:zone :cpu-usage 20 50 90)
                  (:cpu-usage :width 3 :pad zero))
                (slothbar-sysinfo-field-characters)))
         (values '((:cpu-usage . 95)))
         (format (slothbar-sysinfo--expand-directives plan values)))
    (should (string-match-p "\\^4\\^;" format))
    (should (string-match-p "%" format))
    (should (equal (slothbar-sysinfo--render-plan plan values)
                   "^4^;095"))))

(ert-deftest slothbar-unit-sysinfo-module-update ()
  "The sysinfo module updates its format spec and text."
  (let ((m (slothbar-sysinfo-create))
        (slothbar-sysinfo-format
         '((:cpu-usage :width 3 :suffix "%")
           " "
           (:memory-usage :width 3 :suffix "%"))))
    (setf (slothbar-sysinfo-state m) (slothbar-sysinfo-state-create))
    (cl-letf (((symbol-function 'slothbar-sysinfo-collect)
               (lambda (&optional _state _now _force)
                 '((:cpu-usage . 5) (:memory-usage . 10)))))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "  5%  10%"))
    (should (equal (alist-get ?c (slothbar-module-format-spec m)) "5"))
    (should (slothbar-module-needs-refresh? m))))

(ert-deftest slothbar-unit-sysinfo-shared-provider ()
  "One provider tick updates all subscribed sysinfo modules."
  (let* ((m-a (slothbar-sysinfo-create))
         (m-b (slothbar-sysinfo-create))
         (slothbar-sysinfo--subscribers (list m-a m-b))
         (slothbar-sysinfo--shared-state (slothbar-sysinfo-state-create))
         (slothbar-sysinfo-format '((:cpu-usage :width 3)))
         (updates 0))
    (cl-letf (((symbol-function 'slothbar-sysinfo-update)
               (lambda (state &optional _now _force)
                 (cl-incf updates)
                 (setf (slothbar-sysinfo-state-values state)
                       '((:cpu-usage . 5)))
                 state)))
      (slothbar-sysinfo--provider-tick))
    (should (= updates 1))
    (should (equal (slothbar-module-text m-a) "  5"))
    (should (equal (slothbar-module-text m-b) "  5"))))

(ert-deftest slothbar-unit-sysinfo-percent-suffix ()
  "A literal percent in a colored suffix renders once."
  (let ((format (slothbar-sysinfo-compile-format
                 '((:cpu-usage :width 3 :suffix "^[^6%^]")))))
    (should (equal (slothbar-sysinfo--render format '((:cpu-usage . 3)))
                   "  3^[^6%^]"))))

(ert-deftest slothbar-unit-format-compile-plan-decimals ()
  "Format plans keep repeated fields separate for per-token decimals."
  (let* ((fields '((:cpu . ?c)))
         (plan (slothbar-format-compile-plan
                '((:cpu :decimals 0)
                  " "
                  (:cpu :decimals 1))
                fields))
         (slots (slothbar-format-plan-slots plan)))
    (should (= (length slots) 2))
    (should (equal (mapcar #'slothbar-format-slot-keyword slots)
                   '(:cpu :cpu)))
    (should (equal (mapcar (lambda (slot)
                             (plist-get (slothbar-format-slot-options slot)
                                        :decimals))
                           slots)
                   '(0 1)))
    (should-not (equal (slothbar-format-slot-char (nth 0 slots))
                       (slothbar-format-slot-char (nth 1 slots))))
    (should (equal (slothbar-format-compile
                    '((:cpu :decimals 1))
                    fields)
                   "%c"))
    (should-error (slothbar-format-compile-plan
                   '((:cpu :decimals -1))
                   fields))))

(ert-deftest slothbar-unit-sysinfo-token-decimals ()
  "Sysinfo honors per-token decimal overrides."
  (let* ((plan (slothbar-format-compile-plan
                '((:cpu-usage :decimals 1)
                  " "
                  (:cpu-usage :decimals 0))
                (slothbar-sysinfo-field-characters))))
    (should (equal (slothbar-sysinfo--render-plan
                    plan '((:cpu-usage . 12.34)))
                   "12.3 12")))
  (let ((m (slothbar-sysinfo-create))
        (slothbar-sysinfo-format
         '((:cpu-usage :decimals 1)
           " "
           (:cpu-usage :decimals 0))))
    (setf (slothbar-sysinfo-state m) (slothbar-sysinfo-state-create))
    (cl-letf (((symbol-function 'slothbar-sysinfo-collect)
               (lambda (&optional _state _now _force)
                 '((:cpu-usage . 12.34)))))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "12.3 12"))))

(ert-deftest slothbar-unit-font-fallback-chain ()
  "Fallback paths follow the primary and are not promoted."
  (let ((slothbar-font--color-code-map (vector "/primary" nil))
        (slothbar-font--fallback-code-map
         (vector '("/fallback-1" "/fallback-2") '("/fallback"))))
    (should (equal (slothbar-font--chain 0)
                   '("/primary" "/fallback-1" "/fallback-2")))
    (should-not (slothbar-font--chain 1))))

(ert-deftest slothbar-unit-font-fallback-resolution ()
  "Fallback candidate names resolve to available font paths."
  (let ((slothbar-font-candidate-fallbacks
         '(("Available" "Missing") ("Second"))))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("Available" "/available")
                   ("Second" "/second")
                   (_ nil)))))
      (let ((map (slothbar-font-map-candidate-fallbacks)))
        (should (equal (aref map 0) '("/available")))
        (should (equal (aref map 1) '("/second")))))))

(ert-deftest slothbar-unit-font-style-overrides ()
  "Font style overrides ignore attributes matching the default face."
  (let* ((base (slothbar-color-face-style 'default))
         (same (slothbar-text-style-create
                :family (slothbar-text-style-family base)
                :foundry (slothbar-text-style-foundry base)
                :weight (slothbar-text-style-weight base)
                :slant (slothbar-text-style-slant base)
                :width (slothbar-text-style-width base)
                :height (slothbar-text-style-height base)))
         (custom (slothbar-text-style-create
                  :family "Unit Test Family"
                  :foundry "Unit Test Foundry"
                  :weight 'bold
                  :slant 'italic
                  :width 'condensed
                  :height 1.25)))
    (dolist (key '(:family :foundry :weight :slant :width :height))
      (should-not (plist-get (slothbar-font--style-overrides same) key)))
    (let ((overrides (slothbar-font--style-overrides custom)))
      (should (equal "Unit Test Family" (plist-get overrides :family)))
      (should (equal "Unit Test Foundry" (plist-get overrides :foundry)))
      (should (eq 'bold (plist-get overrides :weight)))
      (should (eq 'italic (plist-get overrides :slant)))
      (should (eq 'condensed (plist-get overrides :width)))
      (should (= 1.25 (plist-get overrides :height))))))

(ert-deftest slothbar-unit-font-height-px ()
  "Face heights scale slot pixel sizes without changing font settings."
  (should (= 1.25 (slothbar-font--height-multiplier 1.25)))
  (should (= 1.2 (slothbar-font--height-multiplier 120 100)))
  (should (= 1.0 (slothbar-font--height-multiplier nil)))
  (should (= 1.0 (slothbar-font--height-multiplier 0)))
  (let ((slothbar-font-px-size (vector 10))
        (slothbar-font-px-delta (vector 2)))
    (should (= 12 (slothbar-font--style-px
                   0 (slothbar-color-face-style 'default))))
    (should (= 18.0 (slothbar-font--style-px
                     0 (slothbar-text-style-create :height 1.5))))
    (should (< (abs (- 14.4 (slothbar-font--style-px
                             0 (slothbar-text-style-create :height 120))))
               1e-9))))

(ert-deftest slothbar-unit-font-style-chain ()
  "Font style overrides resolve through Emacs font matching and cache."
  (slothbar-font--clear-style-chain-cache)
  (let* ((base '("/base-primary" "/base-fallback"))
         (seen-specs nil)
         (style (slothbar-text-style-create :weight 'bold :slant 'italic))
         (normal (slothbar-text-style-create :weight 'normal))
         (family-style (slothbar-text-style-create
                        :family "Custom Family" :weight 'bold)))
    (cl-letf (((symbol-function 'slothbar-font--chain)
               (lambda (_fidx) base))
              ((symbol-function 'font-info)
               (lambda (spec &rest _)
                 (push spec seen-specs)
                 (let ((vec (make-vector 14 nil)))
                   (aset vec 12
                         (format "/matched/%s/%s/%s"
                                 (font-get spec :family)
                                 (font-get spec :weight)
                                 (font-get spec :slant)))
                   vec))))
      (let ((slothbar-font-candidates '(("Test Sans")))
            (slothbar-font-candidate-fallbacks '(("Test Fallback"))))
        (should (equal (slothbar-font--style-chain 0 style)
                       '("/matched/Test Sans/bold/italic"
                         "/matched/Test Fallback/bold/italic")))
        (let ((count (length seen-specs)))
          (should (equal (slothbar-font--style-chain 0 style)
                         '("/matched/Test Sans/bold/italic"
                           "/matched/Test Fallback/bold/italic")))
          (should (= count (length seen-specs))))
        (should (equal (slothbar-font--style-chain 0 family-style)
                       '("/matched/Custom Family/bold/nil"
                         "/matched/Test Fallback/bold/nil")))
        (setq seen-specs nil)
        (should (equal (slothbar-font--style-chain 0 normal) base))
        (should-not seen-specs)
        (cl-letf (((symbol-function 'font-info)
                   (lambda (&rest _) nil)))
          (slothbar-font--clear-style-chain-cache)
          (should (equal (slothbar-font--style-chain 0 style) base)))
        (setq seen-specs nil)
        (let ((full-style (slothbar-text-style-create
                           :family "Custom Family" :foundry "Foundry"
                           :weight 'bold :slant 'italic :width 'condensed)))
          (slothbar-font--clear-style-chain-cache)
          (slothbar-font--style-chain 0 full-style)
          (should (cl-some (lambda (spec)
                             (and (string-equal "Foundry"
                                                (font-get spec :foundry))
                                  (eq 'condensed
                                      (font-get spec :width))
                                  (eq 'bold (font-get spec :weight))
                                  (eq 'italic (font-get spec :slant))))
                           seen-specs)))))))

(ert-deftest slothbar-unit-font-style-chain-cache-clear ()
  "Font configuration updates clear cached style font chains."
  (slothbar-font--clear-style-chain-cache)
  (puthash '(fake-key) '("/cached")
           slothbar-font--style-chain-cache)
  (let ((slothbar-height nil)
        (slothbar--enabled nil))
    (cl-letf (((symbol-function 'slothbar-font-map-candidate-fallbacks)
               (lambda (&optional _fallbacks) (make-vector 10 nil))))
      (slothbar-font--apply-color-code-map (make-vector 10 nil))))
  (should (= 0 (hash-table-count slothbar-font--style-chain-cache))))

(ert-deftest slothbar-unit-font-vertical-offset ()
  "Vertical offset centers a line box in the bar."
  (cl-letf (((symbol-function 'fontsloth-scale-horizontal-line-metrics)
             (lambda (_font _px)
               (fontsloth-line-metrics-create 10 2 0))))
    (let ((slothbar-height 30))
      (should (= (slothbar-font--vertical-offset 'font 12) -11.0)))
    (let ((slothbar-height 8))
      (should (= (slothbar-font--vertical-offset 'font 12) 0.0)))))

(ert-deftest slothbar-unit-font-height-watcher ()
  "The font-size watcher refreshes geometry when the bar height changes."
  (let ((slothbar-height 20)
        (slothbar--enabled t)
        (slothbar--geometry-changed? nil)
        (slothbar-font-px-size nil)
        (refreshed nil))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (&rest _) :resized))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat fn) (funcall fn)))
              ((symbol-function 'slothbar-refresh)
               (lambda () (setq refreshed t))))
      (slothbar-font--watch-px-size 'slothbar-height 24 'set nil)
      (should (eq slothbar-font-px-size :resized))
      (should slothbar--geometry-changed?)
      (should refreshed))))

(ert-deftest slothbar-unit-refresh-uses-global-height ()
  "Refresh updates bar height from the global `slothbar-height'."
  (let* ((bar (slothbar-create
               :config '(:output :each :bottom nil)
               :output "A" :pixel-height 20 :pixel-width 100))
         (slothbar--bars (list bar))
         (slothbar-height 30)
         (slothbar--geometry-changed? nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 10)
                   (width . 800) (height . 200))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (vectorp (slothbar-font-px-sizes bar)))
    (should slothbar--geometry-changed?)))

(ert-deftest slothbar-unit-font-px-scale-watcher ()
  "Changing the font scale recomputes pixel sizes."
  (let ((slothbar-height 30)
        (slothbar-font-px-scale 1.0)
        (slothbar-font-px-size nil)
        (heights nil))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (height)
                 (push height heights)
                 :scaled))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-font--watch-px-scale
       'slothbar-font-px-scale 0.5 'set nil)
      (should (equal heights '(30)))
      (should (eq slothbar-font-px-size :scaled)))))

(ert-deftest slothbar-unit-font-candidates-live-refresh ()
  "Installing a new candidate map recomputes sizes and redraws bars."
  (let ((slothbar-height 30)
        (slothbar--enabled t)
        (slothbar-font-px-size nil)
        (slothbar-font--color-code-map (make-vector 10 nil))
        (slothbar--geometry-changed? nil)
        (refreshed nil)
        (candidates (vector "font")))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (&optional _height _map) :resized))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat fn) (funcall fn)))
              ((symbol-function 'slothbar-refresh-modules)
               (lambda () (setq refreshed t))))
      (slothbar-font--apply-color-code-map candidates)
      (should (eq slothbar-font--color-code-map candidates))
      (should (eq slothbar-font-px-size :resized))
      (should slothbar--geometry-changed?)
      (should refreshed))))

(ert-deftest slothbar-unit-debug-info-string ()
  "Debug output works with no state and with a live bar."
  (let ((slothbar--backend nil)
        (slothbar--bars nil)
        (slothbar--bar nil)
        (slothbar--visible nil))
    (let ((text (slothbar-debug-info-string)))
      (should (string-match-p "backend: none" text))
      (should (string-match-p "bars: none" text))))
  (let* ((backend (slothbar-backend--make :kind 'test))
         (module (slothbar-module-create :name "debug-module" :width 12))
         (bar (slothbar-create
               :id '(0 "test")
               :output "test"
               :display-backend backend
               :pixel-width 100
               :pixel-height 20
               :module-list (list module)))
         (slothbar--backend backend)
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--visible t))
    (let ((text (slothbar-debug-info-string)))
      (should (string-match-p "backend: test" text))
      (should (string-match-p "bar id=(0 \"test\")" text))
      (should (string-match-p "debug-module" text)))))

(ert-deftest slothbar-unit-layout-substituted-values-literal ()
  "Substituted format values are never interpreted as color codes."
  (dolist (value '("*slothbar-eshell*"
                   "123title"
                   "^1title"
                   "a^1b^2c"))
    (let ((text nil))
      (cl-letf (((symbol-function 'slothbar-font--chain)
                 (lambda (_fidx) '("font")))
                ((symbol-function 'fontsloth-load-font)
                 (lambda (_path) 'font))
                ((symbol-function 'slothbar-module--create-layout-from-fonts)
                 (lambda (txt &rest _args)
                   (setq text txt)
                   nil)))
        (let ((slothbar-font-px-size (vector 10))
              (slothbar-font-px-delta (vector 0)))
          (slothbar-module--layout-format "^8%z" `((?z . ,value)) 0)))
      (should (equal text value)))))

(ert-deftest slothbar-unit-layout-segment-metadata ()
  "Layout construction records each segment's font metrics and row box."
  (let* ((font 'fake-font)
         (glyph (fontsloth-layout-glyph-position-create
                 :parent ?a :x 0 :y -10 :width 5 :height 10))
         (layout (fontsloth-layout-create
                  :current-pos 12
                  :output (list glyph))))
    (cl-letf (((symbol-function 'slothbar-font--chain)
               (lambda (_fidx) '("/fake/font")))
              ((symbol-function 'fontsloth-load-font)
               (lambda (_path) font))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (f px)
                 (should (eq f font))
                 (should (= px 12))
                 (fontsloth-line-metrics-create 10 -2 4)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (f px)
                 (should (eq f font))
                 (should (= px 12))
                 -2.0)))
      (let* ((slothbar-font-px-size (vector 10))
             (slothbar-font-px-delta (vector 2))
             (slothbar-font-y-delta (vector 1))
             (layouts (slothbar-module--layout-format "abc" nil 0))
             (metadata (car layouts)))
        (should (slothbar-layout-segment-p metadata))
        (should (eq font (slothbar-layout-segment-font metadata)))
        (should (= 12 (slothbar-layout-segment-px metadata)))
        (let ((metrics (slothbar-layout-segment-line-metrics metadata)))
          (should (= 10 (fontsloth-line-metrics-ascent metrics)))
          (should (= -2 (fontsloth-line-metrics-descent metrics)))
          (should (= 4 (fontsloth-line-metrics-line-gap metrics)))
          (should (= 16 (fontsloth-line-metrics-new-line-size metrics))))
        ;; layout-y = y-offset 1 + vertical-offset -2 = -1; row-top = 1.
        (should (= 1 (slothbar-layout-segment-row-top metadata)))
        (should (= 16 (slothbar-layout-segment-row-height metadata)))
        (should (eq layout (cadr layouts)))
        (let* ((result (slothbar-module--collect-layout-output layouts))
               (output (car result))
               (current-pos (cadr result)))
          (should (= 12 current-pos))
          (should (eq metadata (car output)))
          (should (eq glyph (cadr output))))))))

(ert-deftest slothbar-unit-layout-format-style-segmentation ()
  "Layout construction tracks foreground style and font slot changes."
  (let* ((style0 (slothbar-text-style-create :weight 'normal))
         (style1 (slothbar-text-style-create :weight 'bold))
         (style2 (slothbar-text-style-create :slant 'italic))
         (palette (vector style0 style1 style2 nil nil nil nil nil nil nil))
         (layout (fontsloth-layout-create :current-pos 4))
         (style-chain-calls nil)
         (layout-calls nil))
    (cl-letf (((symbol-function 'slothbar-color-style-palette)
               (lambda (&optional _remapping _frame) palette))
              ((symbol-function 'slothbar-font--style-chain)
               (lambda (fidx style)
                 (push (list fidx style) style-chain-calls)
                 (list (format "/font-%s-%s-%s"
                               fidx
                               (slothbar-text-style-weight style)
                               (slothbar-text-style-slant style)))))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (_fidx style)
                 (if (eq style style1) 14 10)))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (text primary font-paths px x
                             &optional user-data y-offset)
                 (push (list text primary font-paths px x
                             user-data y-offset)
                       layout-calls)
                 layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let* ((slothbar-font-px-size (vector 10 10 10 10 10 10 10 10 10 10))
             (slothbar-font-px-delta (vector 0 0 0 0 0 0 0 0 0 0))
             (slothbar-font-y-delta (vector 0 0 0 0 0 0 0 0 0 0))
             (layouts (slothbar-module--layout-format
                       "a^[^1b^]c^f1^2d" nil 0)))
        (should (= 4 (cl-count-if #'slothbar-layout-segment-p layouts)))
        (should (= 4 (cl-count-if #'fontsloth-layout-p layouts)))
        (let ((calls (reverse style-chain-calls)))
          (should (equal (mapcar #'car calls) '(0 0 0 1)))
          (should (eq style0 (cadr (nth 0 calls))))
          (should (eq style1 (cadr (nth 1 calls))))
          (should (eq style0 (cadr (nth 2 calls))))
          (should (eq style2 (cadr (nth 3 calls)))))
        (let ((calls (reverse layout-calls)))
          (should (equal (mapcar #'car calls) '("a" "b" "c" "d")))
          (should (equal (mapcar (lambda (call) (nth 3 call)) calls)
                         '(10 14 10 10)))
          (should (equal (nth 1 (car calls))
                         '(font "/font-0-normal-nil")))
          (should (equal (nth 2 (car calls))
                         '("/font-0-normal-nil")))
          (should (equal (nth 1 (nth 1 calls))
                         '(font "/font-0-bold-nil")))
          (should (equal (nth 1 (nth 3 calls))
                         '(font "/font-1-nil-italic")))
          (should (equal (mapcar (lambda (call) (nth 2 call)) calls)
                         '(("/font-0-normal-nil")
                           ("/font-0-bold-nil")
                           ("/font-0-normal-nil")
                           ("/font-1-nil-italic"))))
          (should (equal (mapcar (lambda (call) (nth 5 call)) calls)
                         '(("/font-0-normal-nil")
                           ("/font-0-bold-nil")
                           ("/font-0-normal-nil")
                           ("/font-1-nil-italic"))))
          (should (equal (mapcar (lambda (call) (nth 6 call)) calls)
                         '(0 0 0 0))))))))

(ert-deftest slothbar-unit-layout-format-single-line ()
  "Module layout flattens control characters into spaces."
  (let ((seen nil)
        (layout (fontsloth-layout-create :current-pos 1)))
    (cl-letf (((symbol-function 'slothbar-font--style-chain)
               (lambda (&rest _) '("/fake")))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (&rest _) 10))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (txt &rest _)
                 (push txt seen)
                 layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let ((slothbar-font-px-size (make-vector 10 10))
            (slothbar-font-px-delta (make-vector 10 0))
            (slothbar-font-y-delta (make-vector 10 0)))
        (slothbar-module--layout-format "%z" '((?z . "one\n\ttwo")) 0))
      (should (equal (car seen) "one two")))))

(ert-deftest slothbar-unit-layout-format-lazy-fallback-fonts ()
  "Layout construction loads only the primary font eagerly."
  (let* ((style0 (slothbar-text-style-create :weight 'normal))
         (palette (vector style0 nil nil nil nil nil nil nil nil nil))
         (loaded nil)
         (layout-calls nil)
         (layout (fontsloth-layout-create :current-pos 4)))
    (cl-letf (((symbol-function 'slothbar-color-style-palette)
               (lambda (&optional _remapping _frame) palette))
              ((symbol-function 'slothbar-font--style-chain)
               (lambda (_fidx _style)
                 '("/primary" "/fallback-1" "/fallback-2")))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (&rest _) 10))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path)
                 (push path loaded)
                 (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (text primary font-paths px x
                             &optional user-data y-offset)
                 (push (list text primary font-paths px x
                             user-data y-offset)
                       layout-calls)
                 layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let* ((slothbar-font-px-size (make-vector 10 10))
             (slothbar-font-px-delta (make-vector 10 0))
             (slothbar-font-y-delta (make-vector 10 0))
             (layouts (slothbar-module--layout-format "abc" nil 0))
             (call (car layout-calls)))
        (should (= 1 (cl-count-if #'slothbar-layout-segment-p layouts)))
        (should (equal (nreverse loaded) '("/primary")))
        (should (equal (nth 1 call) '(font "/primary")))
        (should (equal (nth 2 call)
                       '("/primary" "/fallback-1" "/fallback-2")))
        (should (equal (nth 3 call) 10))
        (should (equal (nth 4 call) 0))
        (should (equal (nth 5 call)
                       '("/primary" "/fallback-1" "/fallback-2")))
        (should (cl-every #'stringp (nth 5 call)))
        (should (equal (nth 6 call) 0))))))

(ert-deftest slothbar-unit-create-layout-from-fonts-lazy-fallback-indices ()
  "Layout helpers pass lazy fallback specs and indices to fontsloth."
  (let ((append-calls nil))
    (cl-letf (((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0))
              ((symbol-function 'fontsloth-layout-append)
               (lambda (layout fonts style)
                 (push (list layout fonts style) append-calls)
                 layout)))
      (let* ((primary 'primary-font)
             (layout (slothbar-module--create-layout-from-fonts
                      "abc" primary '("/primary" "/fallback-1" "/fallback-2")
                      12 3)))
        (should (fontsloth-layout-p layout))
        (should (= 1 (length append-calls)))
        (let* ((call (car append-calls))
               (fonts (nth 1 call))
               (style (nth 2 call)))
          (should (eq layout (nth 0 call)))
          (should (eq primary (car fonts)))
          (should (equal (cdr fonts) '("/fallback-1" "/fallback-2")))
          (should (equal (fontsloth-layout-text-style-text style) "abc"))
          (should (= 12 (fontsloth-layout-text-style-px style)))
          (should (= 0 (fontsloth-layout-text-style-font-index style)))
          (should (equal '(1 2)
                         (fontsloth-layout-text-style-fallback-font-indices
                          style)))
          (should (eq t (fontsloth-layout-text-style-user-data style))))))))

(ert-deftest slothbar-unit-layout-format-module-style-palette ()
  "Layout construction uses the module style palette when supplied."
  (let* ((style0 (slothbar-text-style-create :weight 'normal))
         (style1 (slothbar-text-style-create :weight 'bold))
         (palette (vector style0 style1 nil nil nil nil nil nil nil nil))
         (module (slothbar-module-create :name "module-style" :width 10))
         (layout (fontsloth-layout-create :current-pos 4))
         (seen-module nil))
    (cl-letf (((symbol-function 'slothbar-module-style-palette)
               (lambda (m)
                 (setq seen-module m)
                 palette))
              ((symbol-function 'slothbar-font--style-chain)
               (lambda (_fidx _style) '("/style-font")))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (&rest _) 10))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let ((slothbar-font-px-size (vector 10 10 10 10 10 10 10 10 10 10))
            (slothbar-font-px-delta (vector 0 0 0 0 0 0 0 0 0 0))
            (slothbar-font-y-delta (vector 0 0 0 0 0 0 0 0 0 0)))
        (slothbar-module--layout-format "^1x" nil 0 module)
        (should (eq seen-module module))))))

(ert-deftest slothbar-unit-layout-segment-per-text-run ()
  "Each text run gets its own segment metadata record."
  (let* ((font 'fake-font)
         (layout (fontsloth-layout-create :current-pos 5)))
    (cl-letf (((symbol-function 'slothbar-font--chain)
               (lambda (_fidx) '("/fake/font")))
              ((symbol-function 'fontsloth-load-font)
               (lambda (_path) font))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (_f _px)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (_f _px) 0)))
      (let* ((slothbar-font-px-size (vector 10))
             (slothbar-font-px-delta (vector 0))
             (slothbar-font-y-delta (vector 0))
             (layouts (slothbar-module--layout-format "a^1b" nil 0)))
        (should (= 2 (cl-count-if #'slothbar-layout-segment-p layouts)))
        (should (= 2 (cl-count-if #'fontsloth-layout-p layouts)))
        (should (member '(:fg 1) layouts))))))

(ert-deftest slothbar-unit-line-padding-pixels ()
  "Line padding accepts numbers, cons cells, and invalid values."
  (let ((slothbar-line-padding 0))
    (should (equal (cons 0 0) (slothbar-font--line-padding-pixels))))
  (let ((slothbar-line-padding 3))
    (should (equal (cons 3 3) (slothbar-font--line-padding-pixels))))
  (let ((slothbar-line-padding '(2 . 4)))
    (should (equal (cons 2 4) (slothbar-font--line-padding-pixels))))
  (let ((slothbar-line-padding -2))
    (should (equal (cons -2 -2) (slothbar-font--line-padding-pixels))))
  (let ((slothbar-line-padding nil))
    (should (equal (cons 0 0) (slothbar-font--line-padding-pixels)))))

(ert-deftest slothbar-unit-layout-segment-line-padding ()
  "Line padding adjusts segment row top and height."
  (cl-letf (((symbol-function 'fontsloth-scale-horizontal-line-metrics)
             (lambda (_font _px)
               (fontsloth-line-metrics-create 10 -2 0)))
            ((symbol-function 'slothbar-font--vertical-offset)
             (lambda (_font _px) 0)))
    (let* ((font 'fake-font)
           (base (let ((slothbar-line-padding 0))
                   (slothbar-module--layout-segment font 12 0)))
           (symmetric (let ((slothbar-line-padding 2))
                        (slothbar-module--layout-segment font 12 0)))
           (asymmetric (let ((slothbar-line-padding '(3 . 1)))
                         (slothbar-module--layout-segment font 12 0)))
           (shrunk (let ((slothbar-line-padding -1))
                     (slothbar-module--layout-segment font 12 0)))
           (clamped (let ((slothbar-line-padding -100))
                      (slothbar-module--layout-segment font 12 0))))
      (should (= 0 (slothbar-layout-segment-row-top base)))
      (should (= 12 (slothbar-layout-segment-row-height base)))
      (should (= -2 (slothbar-layout-segment-row-top symmetric)))
      (should (= 16 (slothbar-layout-segment-row-height symmetric)))
      (should (= -3 (slothbar-layout-segment-row-top asymmetric)))
      (should (= 16 (slothbar-layout-segment-row-height asymmetric)))
      (should (= 1 (slothbar-layout-segment-row-top shrunk)))
      (should (= 10 (slothbar-layout-segment-row-height shrunk)))
      (should (= 1 (slothbar-layout-segment-row-height clamped)))
      ;; Padding changes only the row box, not the scaled line metrics.
      (should (= 12 (fontsloth-line-metrics-new-line-size
                     (slothbar-layout-segment-line-metrics symmetric)))))))

(ert-deftest slothbar-unit-line-padding-watcher ()
  "Changing line padding marks geometry changed and refreshes modules."
  (let ((slothbar-line-padding 0)
        (slothbar--enabled t)
        (slothbar--geometry-changed? nil)
        (refreshed nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_time _repeat function) (funcall function)))
              ((symbol-function 'slothbar-refresh-modules)
               (lambda (&rest _) (setq refreshed t))))
      (slothbar-font--watch-line-padding
       'slothbar-line-padding 2 'set nil)
      (should slothbar--geometry-changed?)
      (should refreshed))))

(ert-deftest slothbar-unit-text-draw-ops-ignores-layout-segments ()
  "Draw ops ignore layout segment metadata records for glyph content."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (segment (slothbar-layout-segment-create
                   :font 'font :px 10
                   :line-metrics (fontsloth-line-metrics-create 10 -2 0)
                   :row-top 0 :row-height 12))
         (ops (slothbar-text-draw-ops (list segment a))))
    (should (= 1 (length ops)))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (car ops)))
                   '(?a)))))

(ert-deftest slothbar-unit-text-draw-ops-row-geometry ()
  "Draw ops use segment row metrics for geometry when available."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (segment (slothbar-layout-segment-create
                   :font 'font :px 10
                   :line-metrics (fontsloth-line-metrics-create 10 -2 0)
                   :row-top 2.5 :row-height 18))
         (op (car (slothbar-text-draw-ops (list segment a b))))
         (geometry (slothbar-draw-op-geometry op)))
    (should (= 0 (slothbar-draw-rect-x geometry)))
    (should (= 2.5 (slothbar-draw-rect-y geometry)))
    (should (= 11 (slothbar-draw-rect-width geometry)))
    (should (= 18 (slothbar-draw-rect-height geometry)))
    ;; Decorations follow the row box rather than the glyph ink box.
    (let* ((style (slothbar-text-style-create
                   :foreground (slothbar-color-from-name "#ffffff")
                   :underline t))
           (palette (vector style nil nil nil nil nil nil nil nil nil))
           (op (car (slothbar-text-draw-ops
                     (list segment a '(:fg 0)) palette)))
           (decorations (slothbar-draw-op-decorations op))
           (underline (car decorations)))
      (should (slothbar-draw-decoration-p underline))
      (should (= 2.5 (slothbar-draw-rect-y (slothbar-draw-op-geometry op))))
      (should (= 18.5 (slothbar-draw-rect-y
                       (slothbar-draw-decoration-rect underline))))
      (should (= 2 (slothbar-draw-rect-height
                    (slothbar-draw-decoration-rect underline)))))))

(ert-deftest slothbar-unit-text-draw-ops-row-geometry-fallback ()
  "Draw ops fall back to ink geometry when segment metrics are absent."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (segment (slothbar-layout-segment-create :font 'font :px 10))
         (op (car (slothbar-text-draw-ops (list segment a b))))
         (geometry (slothbar-draw-op-geometry op)))
    (should (= 0 (slothbar-draw-rect-x geometry)))
    (should (= 0 (slothbar-draw-rect-y geometry)))
    (should (= 11 (slothbar-draw-rect-width geometry)))
    (should (= 10 (slothbar-draw-rect-height geometry)))))

(ert-deftest slothbar-unit-text-draw-ops-segment-splits-runs ()
  "Segment records split runs and give each its own row geometry."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (segment-a (slothbar-layout-segment-create
                     :font 'font :px 10
                     :line-metrics (fontsloth-line-metrics-create 10 -2 0)
                     :row-top 1 :row-height 14))
         (segment-b (slothbar-layout-segment-create
                     :font 'font :px 10
                     :line-metrics (fontsloth-line-metrics-create 10 -2 0)
                     :row-top 3 :row-height 20))
         (ops (slothbar-text-draw-ops (list segment-a a segment-b b))))
    (should (= 2 (length ops)))
    (should (= 1 (slothbar-draw-rect-y
                  (slothbar-draw-op-geometry (nth 0 ops)))))
    (should (= 14 (slothbar-draw-rect-height
                   (slothbar-draw-op-geometry (nth 0 ops)))))
    (should (= 3 (slothbar-draw-rect-y
                  (slothbar-draw-op-geometry (nth 1 ops)))))
    (should (= 20 (slothbar-draw-rect-height
                   (slothbar-draw-op-geometry (nth 1 ops)))))))

(ert-deftest slothbar-unit-layout-format-parse-before-spec ()
  "Colors are parsed in the format before literal values are substituted."
  (let ((parsed nil))
    (cl-letf (((symbol-function 'slothbar-color-parse-string)
               (lambda (string)
                 (setq parsed string)
                 nil)))
      (slothbar-module--layout-format "%z" '((?z . "^1red")) 0))
    (should (equal parsed "%z"))))

(ert-deftest slothbar-unit-cl-print-objects ()
  "Custom printers keep live slothbar objects compact."
  (require 'cl-print)
  (let* ((module (slothbar-module-create :name "printer" :width 12))
         (bar (slothbar-create
               :id '("test" "output")
               :pixel-width 100
               :pixel-height 20
               :module-list (list module)))
         (backend (slothbar-backend--make :kind 'test))
         (color (slothbar-color-rgb-create
                 :red 1 :green 2 :blue 3 :alpha 4)))
    (should (string-prefix-p "#<slothbar"
                             (cl-prin1-to-string bar)))
    (should (string-prefix-p "#<slothbar-module"
                             (cl-prin1-to-string module)))
    (should (string-prefix-p "#<slothbar-backend"
                             (cl-prin1-to-string backend)))
    (should (string-prefix-p "#<slothbar-color "
                             (cl-prin1-to-string color)))
    (let ((slothbar-print-multiline nil))
      (should (string-prefix-p "#<slothbar "
                               (cl-prin1-to-string bar)))
      (should-not (string-match-p "\n" (cl-prin1-to-string bar))))))

(ert-deftest slothbar-unit-helpful-pp-advice ()
  "The Helpful advice uses compact printing only for slothbar values."
  (let* ((module (slothbar-module-create :name "helpful" :width 12))
         (bar (slothbar-create :id '("helpful" "output")
                               :pixel-width 100
                               :pixel-height 20
                               :module-list (list module)))
         (fallback (lambda (value) value)))
    (should (slothbar--helpful-printable-value-p bar))
    (should (slothbar--helpful-printable-value-p (list module)))
    (should (string-prefix-p
             "#<slothbar"
             (slothbar--helpful-pretty-print-advice fallback bar)))
    (should (equal "plain"
                   (slothbar--helpful-pretty-print-advice
                    fallback "plain")))))

(ert-deftest slothbar-unit-color-brighten ()
  "Brightening clamps channels and preserves alpha."
  (let* ((color (slothbar-color-rgb-create
                 :red 100 :green 200 :blue 300 :alpha 5000))
         (bright (slothbar-color-brighten color 2)))
    (should (= (slothbar-color-rgb-red bright) 200))
    (should (= (slothbar-color-rgb-green bright) 400))
    (should (= (slothbar-color-rgb-blue bright) 600))
    (should (= (slothbar-color-rgb-alpha bright) 5000)))
  (let ((bright (slothbar-color-brighten
                 (slothbar-color-rgb-create
                  :red #xff00 :green #xffff :blue 1)
                 10)))
    (should (= (slothbar-color-rgb-red bright) #xffff))
    (should (= (slothbar-color-rgb-green bright) #xffff))
    (should (= (slothbar-color-rgb-blue bright) 10))))

(defface slothbar-unit-color-parent-face
  '((t :foreground "#112233" :background "#445566"))
  "Parent test face for slothbar color resolution."
  :group 'slothbar)

(defface slothbar-unit-color-child-face
  '((t :inherit slothbar-unit-color-parent-face))
  "Child test face for slothbar color resolution."
  :group 'slothbar)

(defface slothbar-unit-color-alt-face
  '((t :foreground "#abcdef" :background "#654321"))
  "Alternative test face for slothbar color resolution."
  :group 'slothbar)

(defface slothbar-unit-style-parent-face
  '((t :foreground "#123456" :background "#654321"
       :family "DejaVu Sans" :foundry "unknown"
       :weight bold :slant italic :width condensed :height 1.25
       :underline t :overline "#ff0000"
       :strike-through (:color "#00ff00" :style wave)
       :box (:line-width 1 :color "#0000ff")
       :inverse-video t))
  "Parent test face for slothbar style resolution."
  :group 'slothbar)

(defface slothbar-unit-style-child-face
  '((t :inherit slothbar-unit-style-parent-face))
  "Child test face for slothbar style resolution."
  :group 'slothbar)

(defface slothbar-unit-style-override-face
  '((t :inherit slothbar-unit-style-parent-face
       :family "Other Family"
       :weight normal
       :underline nil
       :inverse-video nil))
  "Style overriding test face for slothbar style resolution."
  :group 'slothbar)

(defface slothbar-unit-style-alt-face
  '((t :foreground "#abcdef" :weight bold :slant oblique
       :underline "#00ff00" :inverse-video t))
  "Alternative test face for slothbar style resolution."
  :group 'slothbar)

(ert-deftest slothbar-unit-color-face-resolver ()
  "Face colors resolve through inheritance and explicit color specs."
  (let ((fg (slothbar-color-from-name "#112233"))
        (bg (slothbar-color-from-name "#445566"))
        (direct (slothbar-color-from-plist
                 '(:red #x1111 :green #x2222 :blue #x3333))))
    (should (equal fg (slothbar-color-face-attribute
                       'slothbar-unit-color-parent-face :foreground)))
    (should (equal fg (slothbar-color-face-attribute
                       'slothbar-unit-color-child-face :foreground)))
    (should (equal bg (slothbar-color-face-attribute
                       'slothbar-unit-color-child-face :background)))
    (should (equal fg (slothbar-color-resolve
                       'slothbar-unit-color-child-face)))
    (should (equal bg (slothbar-color-resolve
                       '(:face slothbar-unit-color-child-face
                               :attribute :background))))
    (should (equal direct (slothbar-color-resolve direct)))
    (should (equal fg (slothbar-color-resolve "#112233")))
    (should (equal direct (slothbar-color-resolve
                           '(:red #x1111 :green #x2222 :blue #x3333))))
    (should (equal fg (slothbar-color-resolve
                       '(:face slothbar-unit-missing-face
                               :fallback "#112233"))))
    (should-not (slothbar-color-face-attribute
                 'slothbar-unit-missing-face :foreground))))

(ert-deftest slothbar-unit-color-face-palette ()
  "Palette defaults use faces and fall back to legacy colors."
  (dolist (face '(slothbar-default slothbar-bar slothbar-module slothbar-fg
                  slothbar-notice slothbar-diminish slothbar-warning
                  slothbar-critical slothbar-blueish slothbar-amaranthish
                  slothbar-pinkish slothbar-orangeish))
    (should (facep face)))
  (let* ((slothbar-color-map-faces
          (vector 'slothbar-unit-color-parent-face
                  'slothbar-unit-color-child-face))
         (map (slothbar-color--gen-color-map)))
    (should (equal (slothbar-color-from-name "#112233") (aref map 0)))
    (should (equal (slothbar-color-from-name "#112233") (aref map 1)))
    (should (aref map 2))))

(ert-deftest slothbar-unit-face-background-foreground ()
  "Bar background and foreground resolve through faces then fallback."
  (let ((bg (slothbar-color-from-name "#112233"))
        (fg (slothbar-color-from-name "#445566")))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (face attribute &optional _frame)
                 (cond
                  ((and (eq face 'slothbar-bar)
                        (eq attribute :background))
                   bg)
                  ((and (eq face 'slothbar-bar)
                        (eq attribute :foreground))
                   fg)))))
      (should (eq bg (slothbar--background-color)))
      (should (eq fg (slothbar--foreground-color)))
      (should (eq bg (slothbar-color-find 0 nil))))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-util--find-background-color)
               (lambda () "#abcdef"))
              ((symbol-function 'slothbar-util--find-foreground-color)
               (lambda () "#fedcba")))
      (should (equal (slothbar-color-from-name "#abcdef")
                     (slothbar--background-color)))
      (should (equal (slothbar-color-from-name "#fedcba")
                     (slothbar--foreground-color)))
      (should (equal (slothbar-color-from-name "#abcdef")
                     (slothbar-color-find 0 nil))))))

(ert-deftest slothbar-unit-module-face-defaults ()
  "Module color defaults resolve from the slothbar-module face."
  (let ((bg (slothbar-color-from-name "#112233"))
        (fg (slothbar-color-from-name "#445566")))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (face attribute &optional _frame)
                 (and (eq face 'slothbar-module)
                      (if (eq attribute :background) bg fg)))))
      (let ((colors (slothbar-module-rgb-create)))
        (should (eq bg (slothbar-module-rgb-background-color colors)))
        (should (eq fg (slothbar-module-rgb-foreground-color colors)))))))

(ert-deftest slothbar-unit-face-remapping-palette ()
  "Bar and module face remappings resolve and cache palettes."
  (let* ((bar (slothbar-create
               :config '(:face-remapping
                         ((slothbar-warning . slothbar-unit-color-alt-face)
                          (slothbar-critical
                           . slothbar-unit-color-parent-face)))))
         (module (slothbar-module-create
                  :name "remapped" :width 10
                  :face 'slothbar-unit-color-parent-face
                  :face-remapping
                  '((slothbar-warning
                     . slothbar-unit-color-parent-face)
                    (slothbar-notice
                     . slothbar-unit-color-alt-face)))))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module))
    (let ((alt-fg (slothbar-color-from-name "#abcdef"))
          (parent-fg (slothbar-color-from-name "#112233")))
      (let ((bar-palette (slothbar-bar-palette bar)))
        (should (eq bar-palette (slothbar-bar-palette bar)))
        (should (eq bar-palette (slothbar-palette-cache bar)))
        (should (equal alt-fg (aref bar-palette 3)))
        (should (equal parent-fg (aref bar-palette 4))))
      (let ((module-palette (slothbar-module-palette module)))
        (should (eq module-palette (slothbar-module-palette module)))
        (should (eq module-palette
                    (slothbar-module-palette-cache module)))
        ;; Module remapping overrides the bar; bar remapping applies otherwise.
        (should (equal parent-fg (aref module-palette 3)))
        (should (equal alt-fg (aref module-palette 1)))
        (should (equal parent-fg (aref module-palette 4))))
      (slothbar--invalidate-bar-palette bar)
      (should-not (slothbar-palette-cache bar))
      (should-not (slothbar-module-palette-cache module))
      ;; Changing a module remapping invalidates its cached palette by key.
      (setf (slothbar-module-face-remapping module)
            '((slothbar-warning . slothbar-unit-color-alt-face)))
      (should (equal alt-fg (aref (slothbar-module-palette module) 3))))))

(ert-deftest slothbar-unit-bar-face-config ()
  "Bar :face and :face-remapping config update slots and palette."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (geometry '((x-offset . 0) (y-offset . 0)
                     (width . 400) (height . 200)))
         (config (list :id "face-bar"
                       :face 'slothbar-unit-color-parent-face
                       :face-remapping
                       '((slothbar-critical
                          . slothbar-unit-color-alt-face))))
         (bar (slothbar--make-bar backend config 0 geometry "A")))
    (should (eq 'slothbar-unit-color-parent-face (slothbar-face bar)))
    (should (equal '((slothbar-critical
                      . slothbar-unit-color-alt-face))
                   (slothbar-face-remapping bar)))
    (let ((palette (slothbar-bar-palette bar)))
      (should (equal (slothbar-color-from-name "#abcdef")
                     (aref palette 4))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display) geometry)))
      (should (slothbar--update-bar
               backend bar
               (list :config
                     (list :id "face-bar"
                           :face 'slothbar-unit-color-alt-face
                           :face-remapping
                           '((slothbar-warning
                              . slothbar-unit-color-parent-face)))
                     :index 0 :output "A"))))
    (should (eq 'slothbar-unit-color-alt-face (slothbar-face bar)))
    (should (equal '((slothbar-warning . slothbar-unit-color-parent-face))
                   (slothbar-face-remapping bar)))
    (should (equal (slothbar-color-from-name "#112233")
                   (aref (slothbar-bar-palette bar) 3)))))

(ert-deftest slothbar-unit-module-face-color-resolution ()
  "Module background and foreground resolve module and bar faces."
  (let* ((bar (slothbar-create
               :config '(:face-remapping
                         ((slothbar-module
                           . slothbar-unit-color-parent-face)))))
         (default-module (slothbar-module-create :name "default" :width 10))
         (explicit-module (slothbar-module-create
                           :name "explicit" :width 10
                           :face 'slothbar-unit-color-alt-face)))
    (setf (slothbar-module-bar default-module) bar
          (slothbar-module-bar explicit-module) bar)
    (should (equal (slothbar-color-from-name "#445566")
                   (slothbar--module-background-color-for
                    default-module bar)))
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar--module-foreground-color-for default-module)))
    (should (equal (slothbar-color-from-name "#654321")
                   (slothbar--module-background-color-for
                    explicit-module bar)))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar--module-foreground-color-for explicit-module)))))

(ert-deftest slothbar-unit-style-face-resolution ()
  "Face styles resolve all attributes through inheritance and remapping."
  (let* ((parent (slothbar-color-face-style
                  'slothbar-unit-style-parent-face))
         (child (slothbar-color-face-style
                 'slothbar-unit-style-child-face))
         (override (slothbar-color-face-style
                    'slothbar-unit-style-override-face))
         (alt (slothbar-color-face-style
               'slothbar-unit-style-alt-face))
         (remapped (slothbar-color-face-style
                    'slothbar-unit-style-child-face nil
                    '((slothbar-unit-style-parent-face
                       . slothbar-unit-style-alt-face)))))
    (dolist (style (list parent child))
      (should (equal (slothbar-color-from-name "#123456")
                     (slothbar-text-style-foreground style)))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-text-style-background style)))
      (should (equal "DejaVu Sans" (slothbar-text-style-family style)))
      (should (equal "unknown" (slothbar-text-style-foundry style)))
      (should (eq 'bold (slothbar-text-style-weight style)))
      (should (eq 'italic (slothbar-text-style-slant style)))
      (should (eq 'condensed (slothbar-text-style-width style)))
      (should (= 1.25 (slothbar-text-style-height style)))
      (should (eq t (slothbar-text-style-underline style)))
      (should (equal "#ff0000" (slothbar-text-style-overline style)))
      (should (equal '(:color "#00ff00" :style wave)
                     (slothbar-text-style-strike-through style)))
      (should (equal '(:line-width 1 :color "#0000ff")
                     (slothbar-text-style-box style)))
      (should (eq t (slothbar-text-style-inverse-video style))))
    ;; Explicit nil overrides inherited decoration and boolean attributes.
    (should (equal "Other Family"
                   (slothbar-text-style-family override)))
    (should (eq 'normal (slothbar-text-style-weight override)))
    (should (eq 'italic (slothbar-text-style-slant override)))
    (should-not (slothbar-text-style-underline override))
    (should-not (slothbar-text-style-inverse-video override))
    (should (eq t (slothbar-text-style-underline
                   (slothbar-color-face-style
                    'slothbar-unit-style-child-face))))
    (should (eq t (slothbar-color-face-attribute-value
                   'slothbar-unit-style-parent-face :underline)))
    (should-not (slothbar-color-face-attribute-value
                 'slothbar-unit-style-override-face :underline))
    (should (eq 'italic (slothbar-color-face-attribute-value
                         'slothbar-unit-style-override-face :slant)))
    ;; Remapping applies to the requested face and inherited parents.
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar-text-style-foreground alt)))
    (should (eq 'bold (slothbar-text-style-weight alt)))
    (should (eq 'oblique (slothbar-text-style-slant alt)))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar-text-style-foreground remapped)))
    (should (eq 'bold (slothbar-text-style-weight remapped)))
    (should (eq t (slothbar-text-style-inverse-video remapped)))
    ;; Style specs and fallbacks.
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar-text-style-foreground
                    (slothbar-color-resolve-style "#112233"))))
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar-text-style-foreground
                    (slothbar-color-resolve-style
                     '(:face slothbar-unit-missing-face
                             :fallback "#112233")))))
    (should-not (slothbar-color-face-style 'slothbar-unit-missing-face))))

(ert-deftest slothbar-unit-style-palette ()
  "Style palettes resolve all face attributes and legacy fallbacks."
  (let* ((slothbar-color-map-faces
          (vector 'slothbar-unit-style-parent-face
                  nil
                  'slothbar-unit-color-parent-face))
         (palette (slothbar-color-style-palette))
         (remapped (slothbar-color-style-palette
                    '((slothbar-unit-style-parent-face
                       . slothbar-unit-style-alt-face)))))
    (should (equal (slothbar-color-from-name "#123456")
                   (slothbar-text-style-foreground (aref palette 0))))
    (should (eq 'bold (slothbar-text-style-weight (aref palette 0))))
    (should (eq t (slothbar-text-style-underline (aref palette 0))))
    (should (equal (aref (slothbar-color--legacy-color-map) 1)
                   (slothbar-text-style-foreground (aref palette 1))))
    (should-not (slothbar-text-style-weight (aref palette 1)))
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar-text-style-foreground (aref palette 2))))
    ;; Remapping applies to palette entries.
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar-text-style-foreground (aref remapped 0))))
    (should (eq 'oblique (slothbar-text-style-slant (aref remapped 0))))
    (should (equal (aref (slothbar-color--gen-color-map) 0)
                   (slothbar-text-style-foreground (aref palette 0))))))

(ert-deftest slothbar-unit-style-palette-cache ()
  "Bar and module style palettes cache by face config and remapping."
  (let* ((bar (slothbar-create
               :config (list :face 'slothbar-unit-style-child-face
                             :face-remapping
                             '((slothbar-warning
                                . slothbar-unit-style-parent-face)
                               (slothbar-critical
                                . slothbar-unit-style-parent-face)))))
         (module (slothbar-module-create
                  :name "styles" :width 10
                  :face 'slothbar-unit-style-alt-face
                  :face-remapping
                  '((slothbar-warning
                     . slothbar-unit-style-alt-face)))))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module))
    (let ((bar-styles (slothbar-bar-style-palette bar))
          (module-styles (slothbar-module-style-palette module)))
      (should (eq bar-styles (slothbar-bar-style-palette bar)))
      (should (eq bar-styles (slothbar-style-palette-cache bar)))
      (should (eq module-styles
                  (slothbar-module-style-palette module)))
      (should (eq module-styles
                  (slothbar-module-style-palette-cache module)))
      ;; Bar remapping applies to index 3; module remapping overrides it.
      (should (eq 'bold (slothbar-text-style-weight (aref bar-styles 3))))
      (should (eq 'oblique
                  (slothbar-text-style-slant (aref module-styles 3))))
      (should (eq 'bold (slothbar-text-style-weight (aref module-styles 4))))
      ;; Base face style resolution uses the same remappings.
      (should (eq 'italic
                  (slothbar-text-style-slant
                   (slothbar--bar-face-style bar))))
      (should (eq 'bold (slothbar-text-style-weight
                         (slothbar--module-face-style module))))
      (slothbar--invalidate-bar-palette bar)
      (should-not (slothbar-style-palette-cache bar))
      (should-not (slothbar-module-style-palette-cache module))
      ;; Changing a module remapping updates its style palette.
      (setf (slothbar-module-face-remapping module)
            '((slothbar-warning
               . slothbar-unit-style-parent-face)))
      (should (eq 'italic
                  (slothbar-text-style-slant
                   (aref (slothbar-module-style-palette module) 3)))))))

(ert-deftest slothbar-unit-face-palette-theme-invalidation ()
  "Theme changes clear cached bar and module palettes."
  (let* ((bar (slothbar-create :config '(:id "theme-cache")))
         (module (slothbar-module-create :name "cache" :width 10))
         (slothbar--bars (list bar))
         (slothbar--bar bar))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module))
    (slothbar-bar-palette bar)
    (slothbar-module-palette module)
    (slothbar-bar-style-palette bar)
    (slothbar-module-style-palette module)
    (should (slothbar-palette-cache bar))
    (should (slothbar-module-palette-cache module))
    (should (slothbar-style-palette-cache bar))
    (should (slothbar-module-style-palette-cache module))
    (slothbar--on-theme-change nil)
    (should-not (slothbar-palette-cache bar))
    (should-not (slothbar-module-palette-cache module))
    (should-not (slothbar-style-palette-cache bar))
    (should-not (slothbar-module-style-palette-cache module))))

(ert-deftest slothbar-unit-text-draw-ops-palette ()
  "Text draw ops can use a module-specific palette vector."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (color (slothbar-color-from-name "#abcdef"))
         (palette (make-vector 10 nil)))
    (aset palette 1 color)
    (let ((ops (slothbar-text-draw-ops (list '(:fg 1) a) palette)))
      (should (= 1 (length ops)))
      (should (equal color (slothbar-draw-op-color (car ops)))))))

(ert-deftest slothbar-unit-text-draw-ops-bright ()
  "The ^B state brightens only its glyph run."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (ops (slothbar-text-draw-ops
               (list '(:bright t) a '(:bright nil) b)))
         (normal (slothbar-color-find 0 t)))
    (should (= (length ops) 2))
    (should (equal (slothbar-draw-op-color (nth 0 ops))
                   (slothbar-color-brighten normal)))
    (should (equal (slothbar-draw-op-color (nth 1 ops)) normal))))

(ert-deftest slothbar-unit-text-draw-ops-style-geometry ()
  "Draw ops carry resolved style, run geometry, and decorations."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (fg (slothbar-color-from-name "#112233"))
         (bg (slothbar-color-from-name "#445566"))
         (style (slothbar-text-style-create
                 :foreground fg :background bg
                 :family "Test Family" :weight 'bold :slant 'italic
                 :height 1.2
                 :underline t
                 :overline "#ff0000"
                 :strike-through '(:color "#00ff00" :style wave
                                         :position 1)))
         (palette (vector style nil nil nil nil nil nil nil nil nil))
         (op (car (slothbar-text-draw-ops (list '(:fg 0) a b) palette)))
         (geometry (slothbar-draw-op-geometry op))
         (decorations (slothbar-draw-op-decorations op)))
    (should (slothbar-text-style-p (slothbar-draw-op-style op)))
    (should (equal fg (slothbar-draw-op-color op)))
    (should (equal bg (slothbar-draw-op-background op)))
    (should (equal "Test Family" (slothbar-text-style-family
                                  (slothbar-draw-op-style op))))
    (should (eq 'bold (slothbar-text-style-weight
                       (slothbar-draw-op-style op))))
    (should (eq 'italic (slothbar-text-style-slant
                         (slothbar-draw-op-style op))))
    (should (= 1.2 (slothbar-text-style-height
                    (slothbar-draw-op-style op))))
    (should (= 0 (slothbar-draw-rect-x geometry)))
    (should (= 0 (slothbar-draw-rect-y geometry)))
    (should (= 11 (slothbar-draw-rect-width geometry)))
    (should (= 10 (slothbar-draw-rect-height geometry)))
    (should (equal (mapcar #'slothbar-draw-decoration-kind decorations)
                   '(underline overline strike-through)))
    (let ((underline (nth 0 decorations))
          (overline (nth 1 decorations))
          (strike (nth 2 decorations)))
      (should (equal fg (slothbar-draw-decoration-color underline)))
      (should (equal (slothbar-color-from-name "#ff0000")
                     (slothbar-draw-decoration-color overline)))
      (should (equal (slothbar-color-from-name "#00ff00")
                     (slothbar-draw-decoration-color strike)))
      (should (eq 'wave (slothbar-draw-decoration-style strike)))
      (should (= 1 (slothbar-draw-decoration-position strike)))
      (should (= 9 (slothbar-draw-rect-y
                    (slothbar-draw-decoration-rect underline))))
      (should (= 0 (slothbar-draw-rect-y
                    (slothbar-draw-decoration-rect overline))))
      (should (= 4 (slothbar-draw-rect-y
                    (slothbar-draw-decoration-rect strike))))
      (dolist (decoration decorations)
        (let ((rect (slothbar-draw-decoration-rect decoration)))
          (should (= 0 (slothbar-draw-rect-x rect)))
          (should (= 11 (slothbar-draw-rect-width rect)))
          (should (= 1 (slothbar-draw-rect-height rect))))))))

(ert-deftest slothbar-unit-text-draw-ops-bg-reset-reverse ()
  "Background codes, resets, reverse video, and push/pop update draw ops."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (c (slothbar-unit--glyph ?c 12))
         (d (slothbar-unit--glyph ?d 18))
         (fg0 (slothbar-color-from-name "#101010"))
         (fg1 (slothbar-color-from-name "#202020"))
         (style-bg (slothbar-color-from-name "#303030"))
         (bg-color (slothbar-color-from-name "#abcdef"))
         (base-bg (slothbar-color-from-name "#000000"))
         (palette (vector (slothbar-text-style-create :foreground fg0)
                          (slothbar-text-style-create
                           :foreground fg1 :background style-bg)))
         (bg-palette (vector
                      (slothbar-text-style-create)
                      (slothbar-text-style-create :background bg-color)))
         (ops (slothbar-text-draw-ops
               (list a '(:push) '(:bg 1) '(:fg 1) b '(:pop)
                     '(:bg :reset) '(:fg 0) c '(:fg :reset) d)
               palette bg-palette base-bg)))
    (should (= 4 (length ops)))
    (should (equal fg0 (slothbar-draw-op-color (nth 0 ops))))
    (should-not (slothbar-draw-op-background (nth 0 ops)))
    ;; Explicit ^bg overrides the foreground face background.
    (should (equal fg1 (slothbar-draw-op-color (nth 1 ops))))
    (should (equal bg-color (slothbar-draw-op-background (nth 1 ops))))
    ;; :pop restores foreground and clears the explicit background.
    (should (equal fg0 (slothbar-draw-op-color (nth 2 ops))))
    (should-not (slothbar-draw-op-background (nth 2 ops)))
    (should (equal fg0 (slothbar-draw-op-color (nth 3 ops))))
    ;; Reverse video swaps effective glyph and fill colors.
    (let* ((style0 (slothbar-text-style-create
                    :foreground fg0 :inverse-video t))
           (palette (vector style0 nil nil nil nil nil nil nil nil nil))
           (ops (slothbar-text-draw-ops
                 (list a '(:reverse nil) b '(:reverse t) c)
                 palette bg-palette base-bg)))
      (should (slothbar-draw-op-inverse-video (nth 0 ops)))
      (should (equal base-bg (slothbar-draw-op-color (nth 0 ops))))
      (should (equal fg0 (slothbar-draw-op-background (nth 0 ops))))
      (should-not (slothbar-draw-op-inverse-video (nth 1 ops)))
      (should (equal fg0 (slothbar-draw-op-color (nth 1 ops))))
      (should-not (slothbar-draw-op-background (nth 1 ops)))
      (should (slothbar-draw-op-inverse-video (nth 2 ops)))
      (should (equal base-bg (slothbar-draw-op-color (nth 2 ops))))
      (should (equal fg0 (slothbar-draw-op-background (nth 2 ops)))))
    ;; Face inverse-video applies only until an explicit ^r turns it off.
    (let* ((style (slothbar-text-style-create
                   :foreground fg0 :inverse-video t))
           (palette (vector style nil nil nil nil nil nil nil nil nil))
           (ops (slothbar-text-draw-ops
                 (list a '(:reverse nil) b) palette bg-palette base-bg)))
      (should (slothbar-draw-op-inverse-video (nth 0 ops)))
      (should (equal base-bg (slothbar-draw-op-color (nth 0 ops))))
      (should-not (slothbar-draw-op-inverse-video (nth 1 ops)))
      (should (equal fg0 (slothbar-draw-op-color (nth 1 ops)))))))

(ert-deftest slothbar-unit-text-draw-ops-parser-reverse-reset ()
  "Parsed ^R, ^r, and ^n commands drive draw-op inversion and resets."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (c (slothbar-unit--glyph ?c 12))
         (d (slothbar-unit--glyph ?d 18))
         (fg0 (slothbar-color-from-name "#101010"))
         (fg1 (slothbar-color-from-name "#202020"))
         (base-bg (slothbar-color-from-name "#000000"))
         (palette (vector (slothbar-text-style-create :foreground fg0)
                          (slothbar-text-style-create :foreground fg1)))
         (glyphs (list a b c d))
         (layout (cl-loop for item in
                          (slothbar-color-parse-string "^R^1a^0b^rc^nd")
                          if (stringp item) collect (pop glyphs)
                          else collect item))
         (ops (slothbar-text-draw-ops layout palette nil base-bg)))
    (should (= 4 (length ops)))
    ;; a: ^R and ^1 apply reverse video.
    (should (slothbar-draw-op-inverse-video (nth 0 ops)))
    (should (equal base-bg (slothbar-draw-op-color (nth 0 ops))))
    (should (equal fg1 (slothbar-draw-op-background (nth 0 ops))))
    ;; b: ^0 changes foreground but ^R still persists.
    (should (slothbar-draw-op-inverse-video (nth 1 ops)))
    (should (equal base-bg (slothbar-draw-op-color (nth 1 ops))))
    (should (equal fg0 (slothbar-draw-op-background (nth 1 ops))))
    ;; c: ^r turns reverse off.
    (should-not (slothbar-draw-op-inverse-video (nth 2 ops)))
    (should (equal fg0 (slothbar-draw-op-color (nth 2 ops))))
    (should-not (slothbar-draw-op-background (nth 2 ops)))
    ;; d: ^n resets foreground to slot 0 and reverse to off.
    (should-not (slothbar-draw-op-inverse-video (nth 3 ops)))
    (should (equal fg0 (slothbar-draw-op-color (nth 3 ops))))
    (should-not (slothbar-draw-op-background (nth 3 ops)))))

(ert-deftest slothbar-unit-text-draw-ops-decorations-none ()
  "Styles without decoration attributes produce no decoration ops."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (style (slothbar-text-style-create
                 :foreground (slothbar-color-from-name "#ffffff")))
         (palette (vector style nil nil nil nil nil nil nil nil nil))
         (op (car (slothbar-text-draw-ops (list a) palette))))
    (should-not (slothbar-draw-op-decorations op))))

(ert-deftest slothbar-unit-bg-style-palette-cache ()
  "Background style palettes resolve, cache, and invalidate per bar/module."
  (should (equal (slothbar-color-from-name "#654321")
                 (slothbar-text-style-background
                  (slothbar-color-resolve-bg-style
                   'slothbar-unit-style-parent-face))))
  (should (equal (slothbar-color-from-name "#abcdef")
                 (slothbar-text-style-background
                  (slothbar-color-resolve-bg-style "#abcdef"))))
  (let* ((slothbar-color-map-bg-faces
          (vector 'slothbar-unit-style-parent-face
                  (slothbar-color-from-name "#abcdef")))
         (palette (slothbar-color-bg-style-palette)))
    (should (equal (slothbar-color-from-name "#654321")
                   (slothbar-text-style-background (aref palette 0))))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar-text-style-background (aref palette 1))))
    (should-not (slothbar-text-style-background (aref palette 2))))
  (let* ((bar (slothbar-create
               :config (list :face-remapping
                             '((slothbar-bg-highlight
                                . slothbar-unit-style-parent-face)
                               (slothbar-bg-region
                                . slothbar-unit-style-parent-face)))))
         (module (slothbar-module-create
                  :name "bg-styles" :width 10
                  :face-remapping
                  '((slothbar-bg-highlight
                     . slothbar-unit-color-parent-face)))))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module))
    (let ((bar-bgs (slothbar-bar-bg-style-palette bar))
          (module-bgs (slothbar-module-bg-style-palette module)))
      (should (eq bar-bgs (slothbar-bar-bg-style-palette bar)))
      (should (eq bar-bgs (slothbar-bg-style-palette-cache bar)))
      (should (eq module-bgs (slothbar-module-bg-style-palette module)))
      (should (eq module-bgs
                  (slothbar-module-bg-style-palette-cache module)))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-text-style-background (aref bar-bgs 3))))
      (should (equal (slothbar-color-from-name "#445566")
                     (slothbar-text-style-background
                      (aref module-bgs 3))))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-text-style-background
                      (aref module-bgs 4))))
      (slothbar--invalidate-bar-palette bar)
      (should-not (slothbar-bg-style-palette-cache bar))
      (should-not (slothbar-module-bg-style-palette-cache module))
      (setf (slothbar-module-face-remapping module)
            '((slothbar-bg-highlight
               . slothbar-unit-style-parent-face)))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-text-style-background
                      (aref (slothbar-module-bg-style-palette module) 3)))))))

(ert-deftest slothbar-unit-workspaces-hover-markers ()
  "Only the hovered workspace label gets a bright range."
  (let ((hovered (alist-get
                  ?w (slothbar-workspaces--format-fn-spec
                      '(("1" (:current)) ("2" (:inactive))) 0)))
        (plain (alist-get
                ?w (slothbar-workspaces--format-fn-spec
                    '(("1" (:current)) ("2" (:inactive))) 1))))
    (should (string-match-p (regexp-quote "^B") hovered))
    (should (string-match-p "\\^b" hovered))
    (should-not (string-match-p (regexp-quote "^B")
                                (substring plain 0
                                           (string-match "\\^M1" plain))))
    (should (string-match-p (regexp-quote "^B") plain))))

(cl-defstruct (slothbar-unit-focus-backend
               (:include slothbar-unit-backend))
  "A test backend that reports a focused window."
  focused)

(cl-defmethod slothbar-backend-focused-window
  ((backend slothbar-unit-focus-backend))
  "Return the fake focused window for BACKEND."
  (slothbar-unit-focus-backend-focused backend))

(ert-deftest slothbar-unit-focus-hook-refcount ()
  "Focus hook remains installed while any focus module is active."
  (let ((slothbar-focus--subscribers 0)
        (slothbar-focus--refresh-timer nil))
    (slothbar-focus--subscribe)
    (slothbar-focus--subscribe)
    (should (= slothbar-focus--subscribers 2))
    (should (memq #'slothbar-focus--on-change
                  slothbar-backend-focused-window-change-hook))
    (slothbar-focus--unsubscribe)
    (should (= slothbar-focus--subscribers 1))
    (should (memq #'slothbar-focus--on-change
                  slothbar-backend-focused-window-change-hook))
    (slothbar-focus--unsubscribe)
    (should (= slothbar-focus--subscribers 0))
    (should-not (memq #'slothbar-focus--on-change
                      slothbar-backend-focused-window-change-hook))))

(ert-deftest slothbar-unit-focus-render ()
  "Focus formatting uses title and app-id with empty fallbacks."
  (should (equal (slothbar-focus--render
                  "%a: %t" '(:title "Hello" :app-id "app.org"))
                 "app.org: Hello"))
  (should (equal (slothbar-focus--render "%t" nil) ""))
  (let ((slothbar-focus-truncate-to-width 5))
    (should (<= (length (slothbar-focus--truncate "abcdefgh")) 5)))
  ;; Newlines from a window title must not produce multiline module text.
  (let ((slothbar-focus-truncate-to-width 30)
        (title (concat "After each war there is a little less democracy"
                       " to save.\n  --  Brooks Atkinson elwl")))
    (let ((truncated (slothbar-focus--truncate title)))
      (should-not (string-match-p "\n" truncated))
      (should (<= (string-width truncated) 30))))
  (let ((slothbar-focus-truncate-to-width nil))
    (should (equal (slothbar-focus--truncate "Hello\r\nWorld")
                   "Hello World")))
  (should (equal (slothbar-focus--render
                  "%a" '(:title "t" :app-id "app\nid"))
                 "app id"))
  (let ((m (slothbar-focus-create :format "%a: %t")))
    (setf (slothbar-module-text m) "")
    (should (equal (slothbar-focus-format-format m) ""))
    (setf (slothbar-module-text m) "Hello")
    (should (equal (slothbar-focus-format-format m) "%a: %t"))))

(ert-deftest slothbar-unit-focus-module-update ()
  "The focus module reads its backend and updates format-spec and text."
  (let* ((backend (make-slothbar-unit-focus-backend
                   :kind 'test
                   :focused '(:title "Hello" :app-id "app.org")))
         (m (slothbar-focus-create :format "%a: %t")))
    (let ((slothbar--backend backend))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "app.org: Hello"))
    (should (equal (alist-get ?t (slothbar-module-format-spec m)) "Hello"))
    (should (equal (alist-get ?a (slothbar-module-format-spec m)) "app.org"))
    (should (slothbar-module-needs-refresh? m))))

(ert-deftest slothbar-unit-tray-sni-icon-theme-string ()
  "IconThemePath may arrive as a single string."
  (require 'slothbar-tray-sni)
  (let ((dir (make-temp-file "slothbar-icon-theme-" t)))
    (unwind-protect
        (make-directory (expand-file-name "48x48/apps" dir) t)
        (let ((path (expand-file-name "48x48/apps/steam.png" dir)))
          (write-region "" nil path)
          (slothbar-test-write-icon-theme-cache dir)
          (should (equal path
                         (slothbar-tray-sni--find-icon "steam" dir))))
      (delete-directory dir t))))

(ert-deftest slothbar-unit-tray-sni-unique-owner-removal ()
  "Unique-name StatusNotifierItems are removed when their owner exits."
  (require 'slothbar-tray-sni)
  (let* ((item (slothbar-tray-sni--item-create
                :service ":1.99" :path "/org/ayatana/NotificationItem/probe"))
         (slothbar-tray-sni--items (list item))
         (removed nil))
    (cl-letf (((symbol-function 'slothbar-tray-sni--remove-item)
               (lambda (service path)
                 (setq removed (list service path)))))
      (slothbar-tray-sni--on-name-owner-changed ":1.99" ":1.99" ""))
    (should (equal removed
                   '(":1.99" "/org/ayatana/NotificationItem/probe")))))

(ert-deftest slothbar-unit-ewmh-destroyed-window ()
  "A vanished client window yields nil EWMH properties."
  (require 'slothbar-ewmh)
  (cl-letf (((symbol-function 'slothbar-xcb-connection)
             (lambda () 'fake-connection))
            ((symbol-function 'xcb:-+request-unchecked)
             (lambda (&rest _) 'request))
            ((symbol-function 'xcb:-+reply)
             (lambda (&rest _) nil)))
    (should-not (slothbar-ewmh--get-window-property
                 123 'xcb:ewmh:get-_NET_WM_STATE))
    (should-not (slothbar-ewmh--window-urgent-p 123))))

(ert-deftest slothbar-unit-menu-submenu-back ()
  "Submenus prepend a Back row and can return to the parent menu."
  (let* ((child (slothbar-dbusmenu-item--make
                 :id 2 :label "Child" :visible t :enabled t))
         (sub (slothbar-dbusmenu-item--make
               :id 1 :label "Settings" :visible t :enabled t
               :children (list child)))
         (root (slothbar-dbusmenu-item--make
                :id 0 :label "Root" :children (list sub)))
         (dbusmenu (slothbar-dbusmenu--make :root root))
         (menu (slothbar-menu-create dbusmenu))
         (shown nil)
         (hidden nil))
    (should (= 1 (length (slothbar-menu-rows menu))))
    (should (equal "Settings ▸"
                   (slothbar-menu-row-label
                    (car (slothbar-menu-rows menu)))))
    (let ((submenu (slothbar-menu-create sub menu "Settings" dbusmenu)))
      (should (equal "back"
                     (slothbar-menu-row-type
                      (car (slothbar-menu-rows submenu)))))
      (should (equal "← Settings"
                     (slothbar-menu-row-label
                      (car (slothbar-menu-rows submenu)))))
      (should (member "Child"
                      (mapcar #'slothbar-menu-row-label
                              (slothbar-menu-rows submenu))))
      (cl-letf (((symbol-function 'slothbar-menu--hide)
                 (lambda (m) (push m hidden)))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function) (funcall function)))
                ((symbol-function 'slothbar-menu-show)
                 (lambda (m _bar _x _y) (push m shown) t)))
        (slothbar-menu-click menu 5 5 :left)
        (let ((shown-sub (car shown)))
          (should (eq (slothbar-menu-parent shown-sub) menu))
          (should (equal "back"
                         (slothbar-menu-row-type
                          (car (slothbar-menu-rows shown-sub)))))
          (should (equal "← Settings"
                         (slothbar-menu-row-label
                          (car (slothbar-menu-rows shown-sub)))))
          (slothbar-menu-click shown-sub 5 5 :left)
          (should (eq (car shown) menu)))))))

(ert-deftest slothbar-unit-tray-module-offset ()
  "The SNI anchor uses the tray module's bar placement."
  (require 'slothbar-tray-sni)
  (let* ((bar (slothbar-create :id 'anchor-test))
         (module (slothbar-tray-create))
         (other (slothbar-module-create :name "other")))
    (setf (slothbar-module-bar module) bar
          (slothbar-placements bar)
          (list (list (list 100 0) other)
                (list (list 240 0) module)))
    (should (= 240 (slothbar-tray-sni--module-offset module)))))

(ert-deftest slothbar-unit-menu-font-chain ()
  "Menu font resolution preserves preference order and de-duplicates paths."
  (let ((slothbar-menu-font-candidates '("A" "B" "A"))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("A" "/fonts/a")
                   ("B" "/fonts/b")
                   (_ nil))))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path))))
      (should (equal '("/fonts/a" "/fonts/b")
                     (slothbar-menu--font-paths)))
      (should (equal '((font "/fonts/a") (font "/fonts/b"))
                     (slothbar-menu--fonts))))))

(ert-deftest slothbar-unit-menu-font-chain-group-fallback ()
  "Menu inheritance skips missing fonts within each canonical group."
  (let ((slothbar-menu-font-candidates nil)
        (slothbar-font-candidates '(("missing" "A") ("missing2" "C")))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (cl-loop for name in names
                          when (pcase name
                                 ("A" "/fonts/a")
                                 ("C" "/fonts/c")
                                 (_ nil))
                          return it))))
      (should (equal '("/fonts/a" "/fonts/c")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-font-chain-dedup ()
  "Different candidate names resolving to one path yield one menu font."
  (let ((slothbar-menu-font-candidates '("A" "B"))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (_names) "/fonts/same")))
      (should (equal '("/fonts/same")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-text-width-chain ()
  "Menu text width is measured through the resolved font chain."
  (let* ((seen nil)
         (layout (fontsloth-layout-create :current-pos 42.5)))
    (cl-letf (((symbol-function 'slothbar-menu--fonts)
               (lambda () '(primary fallback)))
              ((symbol-function 'slothbar-menu--px) (lambda () 12.0))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (text primary font-paths px x
                             &optional _user-data _y-offset)
                 (setq seen (list text primary font-paths px x))
                 layout)))
      (should (= 42 (slothbar-menu--text-width "abc")))
      (should (equal '("abc" primary (primary fallback) 12.0 0) seen)))))

(ert-deftest slothbar-unit-menu-font-chain-inherits ()
  "An unset menu chain inherits one available font per canonical group."
  (let ((slothbar-menu-font-candidates nil)
        (slothbar-font-candidates '(("A" "B") ("C" "A")))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("A" "/fonts/a")
                   ("B" "/fonts/b")
                   ("C" "/fonts/c")
                   (_ nil)))))
      (should (equal '("/fonts/a" "/fonts/c")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-render-fallback-font ()
  "Menu rendering rasterizes with the font recorded for each glyph."
  (let* ((used-font nil)
         (glyph (fontsloth-layout-glyph-position-create
                 :key (fontsloth-layout-glyph-raster-config-create
                       :glyph-id 42 :px 12.0 :font-identity "fallback")
                 :x 0 :y 0 :width 5 :height 8 :font-index 1))
         (layout (fontsloth-layout-create :output (list glyph))))
    (cl-letf (((symbol-function 'slothbar-menu--fonts)
               (lambda () '(primary fallback)))
              ((symbol-function 'slothbar-menu--px) (lambda () 12.0))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-font-rasterize)
               (lambda (font _glyph _px)
                 (setq used-font font)
                 nil)))
      (slothbar-menu--render-label
       (make-string (* 20 20 4) 0) 20 20 0 0 "x" nil))
    (should (eq 'fallback used-font))))

(ert-deftest slothbar-unit-menu-font-config-invalidation ()
  "Changing menu font configuration clears caches and requests refresh."
  (let ((slothbar-menu--font-path-cache '(names . paths))
        (slothbar-menu--font-chain-cache '(paths . fonts))
        (refreshed nil))
    (cl-letf (((symbol-function 'slothbar-menu--refresh-fonts)
               (lambda () (setq refreshed t))))
      (slothbar-menu--watch-font-config
       'slothbar-menu-font-candidates '("Font") 'set nil)
      (should refreshed)))
  (let ((slothbar-menu--font-path-cache '(names . paths))
        (slothbar-menu--font-chain-cache '(paths . fonts)))
    (slothbar-menu--invalidate-font-cache)
    (should-not slothbar-menu--font-path-cache)
    (should-not slothbar-menu--font-chain-cache)))

(ert-deftest slothbar-unit-menu-font-refresh-active ()
  "Changing menu fonts rebuilds an open menu with the new chain."
  (let* ((menu (slothbar-menu--make
                :popup 'popup :dbusmenu 'dbusmenu))
         (slothbar-menu--active menu)
         (rebuilt nil))
    (cl-letf (((symbol-function 'slothbar-menu--rebuild)
               (lambda (_menu) (setq rebuilt t)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function))))
      (slothbar-menu--refresh-fonts)
      (should rebuilt))))

(ert-deftest slothbar-unit-menu-cjk-fallback-integration ()
  "Menu chain falls back to Maple Mono NF CN for CJK/icon glyphs."
  (skip-unless (executable-find "fc-match"))
  (let* ((primary-path
          (string-trim
           (shell-command-to-string
            "fc-match -f '%{file}' 'Cantarell'")))
         (cjk-path
          (string-trim
           (shell-command-to-string
            "fc-match -f '%{file}' 'Maple Mono NF CN'"))))
    (skip-unless (and (file-readable-p primary-path)
                      (file-readable-p cjk-path)))
    (let ((primary (fontsloth-load-font primary-path :cache 'bypass))
          (fallback (fontsloth-load-font cjk-path :cache 'bypass))
          (cjk ?中)
          (icon #xf015))
      (skip-unless (and (not (fontsloth-font-has-glyph-p primary cjk))
                        (fontsloth-font-has-glyph-p fallback cjk)))
      (let* ((layout (slothbar-module--create-layout-from-fonts
                      (string cjk) primary (list primary fallback) 24 0))
             (positions (fontsloth-layout-output layout)))
        (should (= 1 (length positions)))
        (should (= 1 (fontsloth-layout-glyph-position-font-index
                      (car positions)))))
      (cl-letf (((symbol-function 'slothbar-menu--fonts)
                 (lambda () (list primary fallback)))
                ((symbol-function 'slothbar-menu--px) (lambda () 24)))
        (should (> (slothbar-menu--text-width (string cjk)) 0))
        (let ((frame (make-string (* 100 30 4) 0)))
          (slothbar-menu--render-label
           frame 100 30 0 0 (string cjk)
           (slothbar-color-from-name "#ffffff"))
          (should (cl-loop for i below (length frame) by 4
                           thereis (> (aref frame (+ i 3)) 0)))))
      (when (fontsloth-font-has-glyph-p fallback icon)
        (let* ((layout (slothbar-module--create-layout-from-fonts
                        (string icon) primary (list primary fallback) 24 0))
               (positions (fontsloth-layout-output layout)))
          (should (= 1 (length positions)))
          (should (= 1 (fontsloth-layout-glyph-position-font-index
                        (car positions)))))))))

(ert-deftest slothbar-unit-menu-columns ()
  "Menu rows reserve indicator and shortcut columns."
  (let* ((check (slothbar-dbusmenu-item--make
                 :id 1 :label "Checked" :visible t :enabled t
                 :toggle-type "checkmark" :toggle-state 1))
         (radio (slothbar-dbusmenu-item--make
                 :id 2 :label "Radio" :visible t :enabled t
                 :toggle-type "radio" :toggle-state 0))
         (save (slothbar-dbusmenu-item--make
                :id 3 :label "Save" :visible t :enabled t
                :shortcut '(("Control" "S"))))
         (root (slothbar-dbusmenu-item--make
                :id 0 :children (list check radio save)))
         (menu (slothbar-menu-create
                (slothbar-dbusmenu--make :root root))))
    (should (> (slothbar-menu-indicator-width menu) 0))
    (should (> (slothbar-menu-label-x menu) slothbar-menu-padding))
    (let ((rows (slothbar-menu-rows menu)))
      (should (equal "✓" (slothbar-menu-row-indicator (nth 0 rows))))
      (should (equal "○" (slothbar-menu-row-indicator (nth 1 rows))))
      (should (equal "Ctrl+S" (slothbar-menu-row-shortcut (nth 2 rows))))
      (should (>= (slothbar-menu-row-shortcut-x (nth 2 rows))
                  (slothbar-menu-row-label-x (nth 2 rows)))))))

(ert-deftest slothbar-unit-menu-mnemonic-labels ()
  "Single underscores are GTK mnemonics.  Doubled underscores are literal."
  (should (equal "VPN Connections"
                 (slothbar-menu--display-label "_VPN Connections")))
  (should (equal "Connection Information"
                 (slothbar-menu--display-label "Connection _Information")))
  (should (equal "a_b"
                 (slothbar-menu--display-label "a__b")))
  (let* ((item (slothbar-dbusmenu-item--make
                :id 1 :label "_VPN Connections"
                :visible t :enabled t))
         (menu (slothbar-menu-create
                (slothbar-dbusmenu--make
                 :root (slothbar-dbusmenu-item--make
                        :id 0 :children (list item)))))
         (row (car (slothbar-menu-rows menu))))
    (should (equal "VPN Connections" (slothbar-menu-row-label row)))))

(ert-deftest slothbar-unit-menu-icon-name ()
  "Menu rows resolve icon-name through the shared icon resolver."
  (skip-unless (executable-find slothbar-icon-svg-rasterizer))
  (let* ((root (make-temp-file "slothbar-menu-icon-" t))
         (icon-dir (expand-file-name "24x24" root))
         (icon (expand-file-name "menu-svg-icon.svg" icon-dir)))
    (unwind-protect
        (progn
          (make-directory icon-dir)
          (with-temp-file icon
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\">"
                    "<rect width=\"8\" height=\"8\" fill=\"#00ff00\"/></svg>"))
          (slothbar-test-write-icon-theme-cache root)
          (cl-letf (((symbol-function 'slothbar-icon-dirs)
                     (lambda (&optional _theme-paths) (list root))))
            (let* ((item (slothbar-dbusmenu-item--make
                          :id 1 :label "Icon Item" :visible t :enabled t
                          :icon-name "menu-svg-icon"))
                   (menu (slothbar-menu-create
                          (slothbar-dbusmenu--make
                           :root (slothbar-dbusmenu-item--make
                                  :id 0 :children (list item)))))
                   (row (car (slothbar-menu-rows menu)))
                   (image (slothbar-menu-row-icon row)))
              (should image)
              (should (>= (slothbar-menu-indicator-width menu)
                          (nth 0 image))))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-tray-icon-theme-inheritance ()
  "Icon lookup follows index.theme Inherits chains."
  (let* ((root (make-temp-file "slothbar-theme-" t))
         (child (expand-file-name "child" root))
         (parent (expand-file-name "parent" root))
         (icon-dir (expand-file-name "24x24" parent))
         (icon (expand-file-name "inherited.png" icon-dir)))
    (unwind-protect
        (progn
          (make-directory child)
          (make-directory parent)
          (make-directory icon-dir)
          (with-temp-file (expand-file-name "index.theme" child)
            (insert "[Icon Theme]\nInherits=parent\n"))
          (with-temp-file icon (insert "not a png"))
          (should (member parent
                          (slothbar-tray-sni--icon-dirs (list child))))
          (should (equal icon
                         (slothbar-tray-sni--find-icon
                          "inherited" (list child)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-tray-icon-svg ()
  "SVG icons are found and rasterized when rsvg-convert is available."
  (let* ((root (make-temp-file "slothbar-svg-" t))
         (icon-dir (expand-file-name "24x24" root))
         (icon (expand-file-name "svg-icon.svg" icon-dir)))
    (unwind-protect
        (make-directory icon-dir)
        (progn
          (with-temp-file icon
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\">"
                    "<rect width=\"8\" height=\"8\" fill=\"#ff0000\"/></svg>"))
          (slothbar-test-write-icon-theme-cache root)
          (should (equal icon
                         (slothbar-tray-sni--find-icon "svg-icon" (list root))))
          (skip-unless (executable-find slothbar-tray-svg-rasterizer))
          (let ((image (slothbar-tray-sni--load-icon "svg-icon" (list root) 4)))
            (should image)
            (should (= 4 (nth 1 image)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-calendar-modifiers ()
  "Calendar modifier and Roman numeral helpers behave predictably."
  (should (equal "007" (slothbar-calendar-apply-modifiers 7 ?0 3 ?\s t)))
  (should (equal " 7" (slothbar-calendar-apply-modifiers 7 ?_ 2 ?0 t)))
  (should (equal "-0044" (slothbar-calendar-apply-modifiers -44 ?0 4 ?0 t)))
  (should (equal "-00044" (slothbar-calendar-apply-modifiers -44 ?0 5 ?0 t)))
  (should (equal " -44" (slothbar-calendar-apply-modifiers -44 ?_ 4 ?0 t)))
  (should (equal "abc" (slothbar-calendar-apply-modifiers "AbC" ?# nil nil nil)))
  (should (equal "MCMXCIV" (slothbar-calendar-roman-numeral 1994))))

(ert-deftest slothbar-unit-calendar-registry ()
  "Custom calendars resolve tokens and leave unknown directives alone."
  (let ((name 'slothbar-unit-calendar)
        (time (date-to-time "2026-12-05 12:00:00")))
    (unwind-protect
        (progn
          (slothbar-register-calendar
           name
           :resolve-fn
           (lambda (_abs _decoded _time _zone)
             '((?X "AbC" nil nil) (?n 7 ?0 t))))
          (should
           (equal "AbC 007 abc"
                  (slothbar-format-calendar-time-string
                   name "%X %03n %#X" time nil)))
          (should
           (equal (format-time-string "%H:%M" time nil)
                  (slothbar-format-calendar-time-string
                   name "%H:%M" time nil)))
          (should-error
           (slothbar-format-calendar-time-string
            'slothbar-unknown-calendar "%Y" time nil)))
      (remhash name slothbar-calendar-registry))))

(ert-deftest slothbar-unit-calendar-known-dates ()
  "Stable calendar backends agree with known 2026-12-05 conversions."
  (let ((time (date-to-time "2026-12-05 12:00:00")))
    (should (equal "2026-W49-6"
                   (slothbar-format-iso-time-string "%F" time nil)))
    (should (equal "2026-11-22"
                   (slothbar-format-julian-time-string "%Y-%m-%d" time nil)))
    (should (equal "1743-03-26"
                   (slothbar-format-coptic-time-string "%Y-%m-%d" time nil)))
    (should (equal "2019-03-26"
                   (slothbar-format-ethiopic-time-string "%Y-%m-%d" time nil)))
    (should (equal "235-03-15"
                   (slothbar-format-french-time-string "%Y-%m-%d" time nil)))))

(ert-deftest slothbar-unit-calendar-french-decimal-ampm ()
  "French decimal half-day fields reflect decimal hours and AM/PM."
  (let ((midnight (encode-time (list 0 0 0 20 3 2024 nil nil 0)))
        (six (encode-time (list 0 0 6 20 3 2024 nil nil 0)))
        (noon (encode-time (list 0 0 12 20 3 2024 nil nil 0))))
    (should (equal "05| 5|AM|am|00:00:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" midnight "UTC")))
    (should (equal "02| 2|AM|am|02:50:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" six "UTC")))
    (should (equal "05| 5|PM|pm|05:00:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" noon "UTC")))))

(ert-deftest slothbar-unit-calendar-chinese-huangdi-leap ()
  "Chinese New Year years and leap-month dates format correctly."
  (let ((new-years '((2024 2 10 "4721|01|01|Month 1|正月|初一")
                     (2025 1 29 "4722|01|01|Month 1|正月|初一")
                     (2026 2 17 "4723|01|01|Month 1|正月|初一")))
        (leap-months '((2017 7 23 "4714|06|01|Leap Month 6|閏六月|初一|4714-06L-01")
                       (2020 5 23 "4717|04|01|Leap Month 4|閏四月|初一|4717-04L-01")
                       (2023 3 22 "4720|02|01|Leap Month 2|閏二月|初一|4720-02L-01")
                       (2025 7 25 "4722|06|01|Leap Month 6|閏六月|初一|4722-06L-01"))))
    (dolist (case new-years)
      (pcase-let* ((`(,year ,month ,day ,expected) case)
                   (time (date-to-time
                          (format "%04d-%02d-%02d 12:00:00" year month day))))
        (should (equal expected
                       (slothbar-format-chinese-time-string
                        "%Y|%02m|%02d|%B|%h|%D" time nil)))))
    (dolist (case leap-months)
      (pcase-let* ((`(,year ,month ,day ,expected) case)
                   (time (date-to-time
                          (format "%04d-%02d-%02d 12:00:00" year month day))))
        (should (equal expected
                       (slothbar-format-chinese-time-string
                        "%Y|%02m|%02d|%B|%h|%D|%F" time nil))))))

    (should (equal "丙午"
                   (slothbar-format-chinese-time-string
                    "%·" (date-to-time "2026-02-17 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-chinese-cycle-width ()
  "Chinese cycle %C is a two-digit field and %-C is unpadded."
  (let ((time (date-to-time "2026-02-17 12:00:00")))
    (should (equal "78|78|78"
                   (slothbar-format-chinese-time-string
                    "%C|%-C|%02C" time nil)))))

(ert-deftest slothbar-unit-calendar-bahai-dates ()
  "Bahá'í dates include Naw-Rúz and the Bahá year."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "181|01|01|Bahá|Bahá"
                   (slothbar-format-bahai-time-string
                    "%Y|%02m|%02d|%B|%E"
                    (date-to-time "2024-03-20 12:00:00") nil)))
    (should (equal "182|01|01|Bahá|Bahá"
                   (slothbar-format-bahai-time-string
                    "%Y|%02m|%02d|%B|%E"
                    (date-to-time "2025-03-20 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-hebrew-gematria ()
  "Hebrew years and days format with Gematria numerals."
  (should (equal "ט״ו" (slothbar-hebrew-gematria 15)))
  (should (equal "ט״ז" (slothbar-hebrew-gematria 16)))
  (should (equal "תשפ״ו" (slothbar-hebrew-gematria-year 5786)))
  (should (equal "תשפ״ו"
                 (slothbar-format-hebrew-time-string
                  "%·" (date-to-time "2025-09-23 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-hebrew ()
  "Hebrew views use RTL rows and select the year style consistently."
  (let* ((slothbar-hebrew-day-style 'arabic)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (equal "Tishri 5786"
                   (slothbar-calendar-view-title view)))
    (let ((days (delq nil (apply #'append
                                (slothbar-calendar-view-rows view)))))
      (should (equal (number-sequence 1 30)
                     (sort (copy-sequence days) #'<))))
    (should (equal '(5 4 3 2 1 nil nil)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((slothbar-hebrew-day-style 'gematria)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (equal "Tishri תשפ״ו"
                   (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal "Sha" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal '(5785 12) (slothbar-calendar-view-previous view)))
    (should (equal '(5786 2) (slothbar-calendar-view-next view)))
    (should (= 30 (length (delq nil (apply #'append
                                           (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-hebrew ()
  "Hebrew current-date resolution returns civil month order."
  (should (equal '(5786 1)
                 (slothbar-calendar-current-year-month
                  'hebrew (date-to-time "2025-09-23 12:00:00")))))

(ert-deftest slothbar-unit-calendar-hebrew-gematria-days ()
  "The Hebrew view can label day cells with Gematria numerals."
  (let* ((slothbar-hebrew-day-style 'gematria)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (member "א׳"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-calendar-hebrew-dates ()
  "Hebrew dates include Rosh Hashanah and a leap-month year."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "5785|07|01|Tishri|01|"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2024-10-03 12:00:00") nil)))
    (should (equal "5786|07|01|Tishri|01|"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2025-09-23 12:00:00") nil)))
    (should (equal "5784|12|01|Adar I|06|Leap"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2024-02-10 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-islamic-dates ()
  "Islamic dates include Ramadan and Eid al-Fitr."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "1445|09|01|Ramadan|Al-Ithnayn"
                   (slothbar-format-islamic-time-string
                    "%Y|%02m|%02d|%B|%A"
                    (date-to-time "2024-03-11 12:00:00") nil)))
    (should (equal "1445|10|01|Shawwal|Al-Arba'a"
                   (slothbar-format-islamic-time-string
                    "%Y|%02m|%02d|%B|%A"
                    (date-to-time "2024-04-10 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-islamic-arabic-indic ()
  "Islamic %· uses Arabic-Indic digits."
  (should (equal "١٤٤٥" (slothbar-islamic--arabic-indic 1445)))
  (should (equal "١٤٤٥"
                 (slothbar-format-islamic-time-string
                  "%·" (date-to-time "2024-03-11 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-islamic ()
  "Islamic views expose month navigation and selectable digit styles."
  (let ((view (slothbar-calendar-view 'islamic 1445 9)))
    (should (equal "Ramadan 1445"
                   (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (slothbar-calendar-view-rtl view))
    (should (equal "Aha" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal '(1445 8) (slothbar-calendar-view-previous view)))
    (should (equal '(1445 10) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (sort (copy-sequence
                          (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))
                         #'<)))
    (should (equal '(nil 1 2 3 4 5 6)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((slothbar-islamic-day-style 'arabic-indic)
         (view (slothbar-calendar-view 'islamic 1445 9)))
    (should (equal "Ramadan ١٤٤٥"
                   (slothbar-calendar-view-title view)))
    (should (member "١"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-calendar-week-start-preference ()
  "Julian and Islamic views honor a non-Sunday week start."
  (let* ((calendar-week-start-day 6)
         (view (slothbar-calendar-view 'islamic 1445 9)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (equal "Sab" (aref (slothbar-calendar-view-weekdays view) 6)))
    (should (equal '(nil nil 1 2 3 4 5)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((calendar-week-start-day 1)
         (view (slothbar-calendar-view 'julian 2026 1)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon" (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal '(nil nil 1 2 3 4 5)
                   (car (slothbar-calendar-view-rows view))))))

(ert-deftest slothbar-unit-calendar-current-islamic ()
  "Islamic current-date resolution returns the Hijri year and month."
  (should (equal '(1445 9)
                 (slothbar-calendar-current-year-month
                  'islamic (date-to-time "2024-03-11 12:00:00")))))

(ert-deftest slothbar-unit-date-mayan-render ()
  "Mayan geometry and rendering produce the hero and cycle sections."
  (let* ((abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (labels nil)
         (slothbar--bar nil)
         (slothbar-width 0))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (text) (length (or text ""))))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height _x _y text _color)
                 (push text labels)))
              ((symbol-function 'slothbar--background-color)
               (lambda () (slothbar-color-from-name "#000000")))
              ((symbol-function 'slothbar--foreground-color)
               (lambda () (slothbar-color-from-name "#ffffff"))))
      (pcase-let* ((`(,width ,height ,cell ,row-height)
                    (slothbar-date--calendar-geometry view)))
        (should (> width 0))
        (should (> height 0))
        (should (> cell 0))
        (let ((frame (slothbar-date--calendar-render
                      view width height cell row-height)))
          (should (= (length frame) (* width height 4)))))
      (should (member "Tzolk'in" labels))
      (should (member "Haab'" labels))
      (should (member "Long Count 13.0.0.0.0" labels)))))

(ert-deftest slothbar-unit-calendar-mayan-view ()
  "Mayan views expose the hero, trecena, Haab winal, and Long Count."
  (let* ((abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (data (slothbar-calendar-view-mayan view)))
    (should (equal "4 Ahau 3 Kankin"
                   (slothbar-calendar-view-title view)))
    (should (= 13 (length (plist-get data :tzolkin))))
    (should (= 3 (plist-get data :tzolkin-current)))
    (should (= 20 (length (plist-get data :haab))))
    (should (= 3 (plist-get data :haab-current)))
    (should (equal "13.0.0.0.0" (plist-get data :long-count)))
    (should (equal '(734857 0) (slothbar-calendar-view-previous view)))
    (should (equal '(734859 0) (slothbar-calendar-view-next view))))
  (should (equal "𝋭.𝋠.𝋠"
                 (slothbar-format-mayan-time-string
                  "%·" (date-to-time "2012-12-21 12:00:00") nil)))
  (let* ((slothbar-mayan-day-style 'mayan)
         (abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (data (slothbar-calendar-view-mayan view)))
    (should (string-match-p "𝋤 Ahau 𝋣 Kankin"
                            (slothbar-calendar-view-title view)))
    (should (member "𝋠" (plist-get data :haab)))))

(ert-deftest slothbar-unit-calendar-current-mayan ()
  "Mayan current-date resolution returns the absolute Mayan day."
  (let ((abs (calendar-absolute-from-gregorian '(12 21 2012))))
    (should (equal (list abs 0)
                   (slothbar-calendar-current-year-month
                    'mayan (date-to-time "2012-12-21 12:00:00"))))))

(ert-deftest slothbar-unit-calendar-mayan-long-count ()
  "The Mayan Long Count ending the 13th baktun formats correctly."
  (let ((time (date-to-time "2012-12-21 12:00:00")))
    (should (equal "13.0.0.0.0|Kankin|03|4 Ahau"
                   (slothbar-format-mayan-time-string
                    "%L|%B|%02d|%E" time nil)))
    (should (equal "13.00.00.00.00"
                   (slothbar-format-mayan-time-string
                    "%C.%K.%Y.%U.%k" time nil)))
    (should (equal "13.0.0.0.0"
                   (slothbar-format-mayan-time-string
                    "%-C.%-K.%-Y.%-U.%-k" time nil)))))

(ert-deftest slothbar-unit-calendar-persian-nowruz ()
  "Persian Nowruz starts Farvardin of the Solar Hijri year."
  (should (equal "1403|01|01|Farvardin"
                 (slothbar-format-persian-time-string
                  "%Y|%02m|%02d|%B"
                  (date-to-time "2024-03-20 12:00:00") nil)))
  (should (equal "1404|01|01|Farvardin"
                 (slothbar-format-persian-time-string
                  "%Y|%02m|%02d|%B"
                  (date-to-time "2025-03-20 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-persian-view ()
  "Persian views use Saturday week starts and the Persian year style."
  (let ((view (slothbar-calendar-view 'persian 1404 1)))
    (should (equal "Farvardin 1404"
                   (slothbar-calendar-view-title view)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (slothbar-calendar-view-rtl view))
    (should (equal "Sha" (aref (slothbar-calendar-view-weekdays view) 6)))
    (should (equal '(1403 12) (slothbar-calendar-view-previous view)))
    (should (equal '(1404 2) (slothbar-calendar-view-next view)))
    (should (= 31 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view)))))))
  (let ((slothbar-persian-day-style 'ext-arabic-indic))
    (let ((view (slothbar-calendar-view 'persian 1404 1)))
      (should (equal "Farvardin ۱۴۰۴"
                     (slothbar-calendar-view-title view)))
      (should (member "۱" (delq nil (apply #'append
                                        (slothbar-calendar-view-rows view)))))))
  (should (equal "۱۴۰۵" (slothbar-persian--ext-arabic-indic 1405)))
  (should (equal "۱۴۰۴"
                 (slothbar-format-persian-time-string
                  "%·" (date-to-time "2025-03-20 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-persian-leap ()
  "Persian Esfand has 29 or 30 days according to the solar year."
  (should (= 30 (slothbar-persian--month-days 1404 12)))
  (should (= 29 (slothbar-persian--month-days 1403 12))))

(ert-deftest slothbar-unit-calendar-current-persian ()
  "Persian current-date resolution returns the Solar Hijri year and month."
  (should (equal '(1404 1)
                 (slothbar-calendar-current-year-month
                  'persian (date-to-time "2025-03-20 12:00:00")))))

(ert-deftest slothbar-unit-calendar-julian-roman ()
  "Julian Roman style applies to the header year and day cells."
  (let ((slothbar-julian-day-style 'roman))
    (should (equal "XXIX" (slothbar-julian--number-label 29)))
    (should (equal "MMXXVI" (slothbar-julian--number-label 2026)))
    (should (equal "-1" (slothbar-julian--number-label -1))))
  (let ((view (slothbar-calendar-view 'julian 2026 1)))
    (should (equal "January 2026" (slothbar-calendar-view-title view)))
    (should (equal '(2025 12) (slothbar-calendar-view-previous view)))
    (should (equal '(2026 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 31)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let* ((slothbar-julian-day-style 'roman)
         (view (slothbar-calendar-view 'julian 2026 1)))
    (should (equal "January MMXXVI"
                   (slothbar-calendar-view-title view)))
    (should (member "I"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-date-current-period-rollover ()
  "Opening the current period advances after a day or month boundary."
  (let ((m (slothbar-date-create :calendar 'gregorian))
        (now '(2026 1)))
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&optional _calendar) now)))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2026 1)))
      (setq now '(2026 2))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2026 2)))
      (setf (slothbar-date-calendar-year m) 2025
            (slothbar-date-calendar-month m) 12)
      (setq now '(2026 3))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2025 12)))))
  (let ((m (slothbar-date-create :calendar 'mayan))
        (now (list 100 0)))
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&optional _calendar) now)))
      (slothbar-date--calendar-sync m)
      (should (= 100 (slothbar-date-calendar-year m)))
      (setq now (list 101 0))
      (slothbar-date--calendar-sync m)
      (should (= 101 (slothbar-date-calendar-year m))))))

(ert-deftest slothbar-unit-calendar-julian-bissextile ()
  "Julian bissextile numbering repeats 24 and shifts later days."
  (should (= 24 (slothbar-julian--bissextile-day 2024 2 24)))
  (should (= 24 (slothbar-julian--bissextile-day 2024 2 25)))
  (should (= 25 (slothbar-julian--bissextile-day 2024 2 26)))
  (should (= 28 (slothbar-julian--bissextile-day 2024 2 29)))
  (should (= 25 (slothbar-julian--bissextile-day 2023 2 25)))
  (dolist (case '(("2024-03-08" "24|24")
                  ("2024-03-09" "25|24")
                  ("2024-03-10" "26|25")
                  ("2024-03-13" "29|28")))
    (should (equal (cadr case)
                   (slothbar-format-julian-time-string
                    "%d|%f"
                    (date-to-time (concat (car case) " 12:00:00"))
                    nil))))
  (let* ((slothbar-julian-bissextile-display t)
         (view (slothbar-calendar-view 'julian 2024 2))
         (days (delq nil (apply #'append
                                (slothbar-calendar-view-rows view)))))
    (should (= 29 (length days)))
    (should (= 2 (cl-count 24 days)))
    (should-not (memq 29 days))))

(ert-deftest slothbar-unit-calendar-julian-leap ()
  "Julian February has 29 days in years divisible by four."
  (let ((view (slothbar-calendar-view 'julian 2024 2)))
    (should (= 29 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view)))))))
  (let ((view (slothbar-calendar-view 'julian 2023 2)))
    (should (= 28 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-julian ()
  "Julian current-date resolution returns the Julian year and month."
  (should (equal '(2026 11)
                 (slothbar-calendar-current-year-month
                  'julian (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-julian-bce ()
  "Julian formatting handles proleptic BCE years."
  (let ((year-1bce
         (encode-time (list 0 0 12 1 1 -1 nil t nil)))
        (year-2bce
         (encode-time (list 0 0 12 1 1 -2 nil t nil)))
        (year-1ce
         (encode-time (list 0 0 12 1 1 1 nil t nil))))
    (should (equal "-0001/01/02"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-1bce "UTC")))
    (should (equal "-0002/01/02"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-2bce "UTC")))
    (should (equal "0001/01/03"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-1ce "UTC")))
    (should (equal "-0001/01/02|2|BCE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-1bce "UTC")))
    (should (equal "-0002/01/02|3|BCE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-2bce "UTC")))
    (should (equal "0001/01/03|1|CE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-1ce "UTC")))
    (should (equal "-0001/01/02|02|-01"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-1bce "UTC")))
    (should (equal "-0002/01/02|03|-01"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-2bce "UTC")))
    (should (equal "0001/01/03|01|00"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-1ce "UTC")))))

(ert-deftest slothbar-unit-calendar-julian-ides ()
  "Julian 15 March 44 BCE matches JDN 1705426 and historical era output."
  (let ((ides (encode-time (list 0 0 12 13 3 -43 nil t nil))))
    (should (equal "Wednesday, March 15, 44 BCE"
                   (slothbar-format-julian-time-string
                    "%A, %B %-d, %O %E" ides "UTC")))
    (should (equal "15 Mar 44 bce"
                   (slothbar-format-julian-time-string
                    "%-d %b %O %#E" ides "UTC")))
    (should (equal "-0043-03-15"
                   (slothbar-format-julian-time-string "%F" ides "UTC")))
    (should (equal "03/15/44"
                   (slothbar-format-julian-time-string "%D" ides "UTC")))
    (should (equal "03/15/-0043"
                   (slothbar-format-julian-time-string "%x" ides "UTC")))))

(ert-deftest slothbar-unit-calendar-F-width-flags ()
  "%F honors width and padding flags for function-backed calendars."
  (let ((chinese (date-to-time "2025-07-25 12:00:00"))
        (julian (date-to-time "2026-12-05 12:00:00")))
    (dolist (case '(("%F" "4722-06L-01")
                    ("%6F" "004722-06L-01")
                    ("%06F" "004722-06L-01")
                    ("%-6F" "4722-06L-01")
                    ("%_6F" "  4722-06L-01")))
      (should (equal (cadr case)
                     (slothbar-format-chinese-time-string
                      (car case) chinese nil))))
    (dolist (case '(("%F" "2026-11-22")
                    ("%6F" "002026-11-22")
                    ("%06F" "002026-11-22")
                    ("%-6F" "2026-11-22")
                    ("%_6F" "  2026-11-22")))
      (should (equal (cadr case)
                     (slothbar-format-julian-time-string
                      (car case) julian nil))))))

(ert-deftest slothbar-unit-calendar-view-iso ()
  "ISO panels expose five weeks, week labels, and cell month metadata."
  (let ((view (slothbar-calendar-view 'iso 2026 1)))
    (should (equal "2026 · W01–W05"
                   (slothbar-calendar-view-title view)))
    (should (= 8 (slothbar-calendar-view-week-length view)))
    (should (equal "Wk" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal "Mon" (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (= 1 (slothbar-calendar-view-first-week view)))
    (should (= 5 (slothbar-calendar-view-week-count view)))
    (should (equal '("W01" 29 30 31 1 2 3 4)
                   (car (slothbar-calendar-view-rows view))))
    (should (equal '(nil 12 12 12 1 1 1 1)
                   (car (slothbar-calendar-view-cell-months view))))
    (should (equal '(2026 6) (slothbar-calendar-view-next view))))
  (let ((view (slothbar-calendar-view 'iso 2025 49)))
    (should (equal "2025-W49 ‥ 2026-W01"
                   (slothbar-calendar-view-title view)))
    (should (equal '(2025 44) (slothbar-calendar-view-previous view)))
    (should (equal '(2026 2) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-date-calendar-majority-month ()
  "ISO tinting uses the month with the most cells, not the first day."
  (should (= 1 (slothbar-date--calendar-majority-month
                '((nil 12 12 12 1 1 1 1)
                  (nil 1 1 1 1 1 1 1)
                  (nil 1 1 1 1 1 1 1))))
          )
  (should (= 12 (slothbar-date--calendar-majority-month
                 '((nil 12 12 12 12 1 1 1)
                   (nil 12 12 12 12 12 12 12))))))

(ert-deftest slothbar-unit-calendar-iso-current-cell ()
  "ISO panels mark today's date only when it is inside the panel."
  (cl-letf (((symbol-function 'calendar-current-date)
             (lambda () '(12 5 2026))))
    (let ((view (slothbar-calendar-view 'iso 2026 49)))
      (should (equal '(0 . 6)
                     (slothbar-calendar-view-current-cell view))))
    (let ((view (slothbar-calendar-view 'iso 2026 1)))
      (should-not (slothbar-calendar-view-current-cell view)))))

(ert-deftest slothbar-unit-calendar-current-iso ()
  "ISO current-date resolution returns the ISO week-year and week."
  (should (equal '(2026 49)
                 (slothbar-calendar-current-year-month
                  'iso (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-iso-bce ()
  "ISO negative week-years use unsigned %y and signed astronomical %C."
  (let ((year-3bce
         (encode-time (list 0 0 12 1 1 -3 nil t nil)))
        (year-2bce
         (encode-time (list 0 0 12 1 1 -2 nil t nil)))
        (year-1ce
         (encode-time (list 0 0 12 1 1 1 nil t nil))))
    (should (equal "-0003|03|-01"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-3bce "UTC")))
    (should (equal "-0002|02|-01"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-2bce "UTC")))
    (should (equal "0001|01|00"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-1ce "UTC")))))

(ert-deftest slothbar-unit-calendar-literal-percent ()
  "A literal %% survives the custom calendar formatter."
  (let ((julian (date-to-time "2026-12-05 12:00:00"))
        (chinese (date-to-time "2026-02-17 12:00:00")))
    (should (equal "%Y|2026-11-22"
                   (slothbar-format-julian-time-string
                    "%%Y|%F" julian nil)))
    (should (equal "%|2026-W49-6"
                   (slothbar-format-iso-time-string
                    "%%|%F" julian nil)))
    (should (equal "%|4723"
                   (slothbar-format-chinese-time-string
                    "%%|%Y" chinese nil)))))

(ert-deftest slothbar-unit-calendar-registry-loaded ()
  "Every built-in calendar registers a resolver."
  (dolist (name '(bahai chinese coptic ethiopic french hebrew islamic
                  iso julian mayan persian))
    (should (slothbar-calendar-spec-p
             (gethash name slothbar-calendar-registry)))))

(ert-deftest slothbar-unit-calendar-sunset-no-location ()
  "Without location the sunset rollover leaves the instant unchanged."
  (let ((calendar-latitude nil)
        (calendar-longitude nil)
        (time (date-to-time "2026-12-05 12:00:00")))
    (should (eq time (slothbar-calendar-sunset-rollover time nil)))))

(ert-deftest slothbar-unit-calendar-sunset-rollover-dst ()
  "Sunset rollover advances at Amsterdam sunset across standard time and DST."
  (let ((calendar-latitude 52.31)
        (calendar-longitude 4.76)
        (tz "Europe/Amsterdam"))
    (let* ((winter-before
            (encode-time (list 0 15 16 6 12 2026 nil -1 tz)))
           (winter-after
            (encode-time (list 0 45 16 6 12 2026 nil -1 tz)))
           (summer-before
            (encode-time (list 0 40 21 15 7 2026 nil -1 tz)))
           (summer-after
            (encode-time (list 0 10 22 15 7 2026 nil -1 tz))))
      (should (equal "14 Qawl 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" winter-before tz)))
      (should (equal "15 Qawl 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" winter-after tz)))
      (should (equal " 3 Kalimát 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" summer-before tz)))
      (should (equal " 4 Kalimát 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" summer-after tz)))
      (should (equal (format-time-string "%Y-%m-%d" winter-before tz)
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover winter-before tz)
                      tz)))
      (should (equal "2026-12-07"
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover winter-after tz)
                      tz)))
      (should (equal (format-time-string "%Y-%m-%d" summer-before tz)
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover summer-before tz)
                      tz)))
      (should (equal "2026-07-16"
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover summer-after tz)
                      tz))))))

(ert-deftest slothbar-unit-date-month-grid ()
  "Month grids expose Monday/Sunday starts and month arithmetic."
  (should (equal '((nil nil 1 2 3 4 5)
                    (6 7 8 9 10 11 12)
                    (13 14 15 16 17 18 19)
                    (20 21 22 23 24 25 26)
                    (27 28 29 30 31 nil nil))
                 (slothbar-date--month-grid 2026 12 0)))
  (should (equal '((nil 1 2 3 4 5 6)
                    (7 8 9 10 11 12 13)
                    (14 15 16 17 18 19 20)
                    (21 22 23 24 25 26 27)
                    (28 29 30 31 nil nil nil))
                 (slothbar-date--month-grid 2026 12 1)))
  (should (equal '(2027 1) (slothbar-date--month-shift 2026 12 1)))
  (should (equal '(2025 12) (slothbar-date--month-shift 2026 1 -1))))

(ert-deftest slothbar-unit-popup-opacity-default ()
  "Popup opacity defaults to fully opaque and is in the documented range."
  (should (boundp 'slothbar-popup-opacity))
  (should (<= 0 slothbar-popup-opacity))
  (should (<= slothbar-popup-opacity 1))
  (should (boundp 'slothbar-popup-background-opacity))
  (should (null slothbar-popup-background-opacity))
  (should (boundp 'slothbar-xcb-popup-argb))
  (should slothbar-xcb-popup-argb))

(ert-deftest slothbar-unit-menu-source-over-alpha ()
  "Text and image blends preserve translucent destination alpha."
  (let ((frame (make-string 4 0)))
    (aset frame 3 128)
    (slothbar-menu--blend-image frame 1 1 0 0 (list 1 1 [255 255 255 128]))
    (should (equal (vconcat frame) [170 170 170 191])))
  (let ((frame (make-string 4 0)))
    (aset frame 3 255)
    (slothbar-menu--blend-image frame 1 1 0 0 (list 1 1 [255 255 255 128]))
    (should (equal (vconcat frame) [128 128 128 255]))))

(ert-deftest slothbar-unit-popup-background-opacity-watcher ()
  "Background-opacity changes redraw every active popup."
  (let* ((redraws 0)
         (popup (slothbar-popup--make
                 :redraw-function (lambda () (cl-incf redraws))))
         (slothbar-popup--active (list popup)))
    (slothbar-popup--watch-background-opacity
     'slothbar-popup-background-opacity 0.5 'set nil)
    (should (= redraws 1))
    (slothbar-popup--watch-background-opacity
     'slothbar-popup-background-opacity 0.5 'let nil)
    (should (= redraws 1))))

(ert-deftest slothbar-unit-popup-background-alpha ()
  "Background opacity resolves to an 8-bit alpha value."
  (let ((slothbar-popup-background-opacity nil))
    (should (= 255 (slothbar-popup--background-alpha))))
  (let ((slothbar-popup-background-opacity 0.5))
    (should (= 128 (slothbar-popup--background-alpha))))
  (let ((slothbar-popup-background-opacity 2.0))
    (should (= 255 (slothbar-popup--background-alpha)))))

(ert-deftest slothbar-unit-background-opacity-default ()
  "Background opacity defaults to fully opaque."
  (should (boundp 'slothbar-background-opacity))
  (should (= 1.0 (float slothbar-background-opacity))))

(ert-deftest slothbar-unit-background-opacity-resolution ()
  "Background opacity resolves from module, bar, and global settings."
  (let* ((bar-global (slothbar-create :config nil))
         (bar-half (slothbar-create :config '(:background-opacity 0.75)))
         (bar-nil (slothbar-create :config '(:background-opacity nil)))
         (bar-zero (slothbar-create :config '(:background-opacity 0.0)))
         (bar-neg (slothbar-create :config '(:background-opacity -0.5)))
         (bar-high (slothbar-create :config '(:background-opacity 2.0)))
         (module (slothbar-module-create :name "opacity-module"))
         (slothbar-background-opacity 0.4))
    (should (= 0.4 (slothbar--effective-background-opacity bar-global)))
    (should (= 0.4 (slothbar--effective-background-opacity nil)))
    (should (= 0.75 (slothbar--effective-background-opacity bar-half)))
    (should (= 0.4 (slothbar--effective-background-opacity bar-nil)))
    (should (eql 0.0 (slothbar--effective-background-opacity bar-zero)))
    (should (eql 0.0 (slothbar--effective-background-opacity bar-neg)))
    (should (= 1.0 (slothbar--effective-background-opacity bar-high)))
    (cl-letf (((symbol-function 'slothbar--module-background-opacity)
               (lambda (m) (and (eq m module) 0.25))))
      (should (= 0.25 (slothbar--effective-background-opacity
                       bar-half module)))
      (should (= 0.75 (slothbar--effective-background-opacity bar-half))))))

(ert-deftest slothbar-unit-background-alpha-and-color ()
  "Background opacity yields 8/16-bit alpha and an opacity-scaled color."
  (let ((color (slothbar-color-from-plist
                '(:red #x1234 :green #x5678 :blue #x9abc :alpha #xffff)))
        (slothbar-background-opacity 0.5)
        (bar (slothbar-create :config '(:background-opacity 0.25))))
    (should (= 128 (slothbar--background-alpha nil)))
    (should (= 64 (slothbar--background-alpha bar)))
    (should (= #x8000 (slothbar--background-alpha-16 nil)))
    (should (= #x4000 (slothbar--background-alpha-16 bar)))
    (let ((scaled (slothbar--apply-background-opacity color 0.5)))
      (should (= #x1234 (slothbar-color-rgb-red scaled)))
      (should (= #x5678 (slothbar-color-rgb-green scaled)))
      (should (= #x9abc (slothbar-color-rgb-blue scaled)))
      (should (= #x8000 (slothbar-color-rgb-alpha scaled)))
      (should (= #xffff (slothbar-color-rgb-alpha color))))
    (should-not (slothbar--apply-background-opacity nil 0.5))))

(ert-deftest slothbar-unit-background-color-for ()
  "Bar and module colors are opacity-scaled without mutating stored colors."
  (let* ((base (slothbar-color-from-plist
                '(:red #x1111 :green #x2222 :blue #x3333 :alpha #xffff)))
         (module-bg (slothbar-color-from-plist
                     '(:red #x4444 :green #x5555 :blue #x6666 :alpha #xffff)))
         (module (slothbar-module-create :name "background-color-module"))
         (bar (slothbar-create
               :config '(:background-opacity 0.5)
               :module-list (list module)))
         (slothbar-background-opacity 1.0))
    (setf (slothbar-module-rgb-background-color
           (slothbar-module-colors module))
          module-bg)
    (setf (slothbar-module-bar module) bar)
    (cl-letf (((symbol-function 'slothbar--background-color)
               (lambda () base)))
      (let ((bar-color (slothbar--background-color-for bar))
            (module-color (slothbar--module-background-color-for module)))
        (should (= #x1111 (slothbar-color-rgb-red bar-color)))
        (should (= #x8000 (slothbar-color-rgb-alpha bar-color)))
        (should (= #x4444 (slothbar-color-rgb-red module-color)))
        (should (= #x8000 (slothbar-color-rgb-alpha module-color)))
        (should (= #xffff (slothbar-color-rgb-alpha module-bg)))
        (should (eq module-bg
                    (slothbar-module-rgb-background-color
                     (slothbar-module-colors module))))))))

(ert-deftest slothbar-unit-menu-fill-background-alpha ()
  "Menu background fills honor an explicit alpha byte."
  (let ((frame (make-string 4 0))
        (color (slothbar-color-from-name "red")))
    (slothbar-menu--fill frame 1 1 color 128)
    (should (= 128 (aref frame 3)))))

(ert-deftest slothbar-unit-popup-opacity-watcher ()
  "Opacity changes are forwarded to every active popup backend."
  (let* ((popup (slothbar-popup--make :backend 'fake :state 'state))
         (slothbar-popup--active (list popup))
         (calls nil))
    (cl-letf (((symbol-function 'slothbar-backend-set-popup-opacity)
               (lambda (backend state opacity)
                 (push (list backend state opacity) calls))))
      (slothbar-popup--watch-opacity
       'slothbar-popup-opacity 0.25 'set nil)
      (should (equal calls '((fake state 0.25))))
      (setq calls nil)
      (slothbar-popup--watch-opacity
       'slothbar-popup-opacity 0.25 'let nil)
      (should-not calls))))

(ert-deftest slothbar-unit-wayland-premultiplied-bgra ()
  "Wayland premultiplied BGRA helpers preserve alpha and scale opacity."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let ((color (slothbar-color-from-plist
                '(:red #xffff :green #x8000 :blue 0 :alpha #x8000))))
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-color-vector
                     color))
                   [0 64 128 128]))
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-color-vector
                     color 0.5))
                   [0 32 64 64]))
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-color-vector
                     color 0.0))
                   [0 0 0 0]))
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-pixel color))
                   [0 64 128 128]))
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-row 2 color))
                   [0 64 128 128 0 64 128 128]))
    ;; Nil keeps the existing color-helper fallback of opaque black.
    (should (equal (vconcat
                    (slothbar-backend-wayland--premultiplied-color-vector nil))
                   [0 0 0 255]))))

(ert-deftest slothbar-unit-wayland-frame-background-opacity ()
  "Wayland blank, clear, and damage fills honor resolved bar opacity."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let* ((color (slothbar-color-from-plist
                 '(:red #xffff :green #x8000 :blue 0 :alpha #xffff)))
         (bar (slothbar-create :config '(:background-opacity 0.5)))
         (surface (slothbar-backend-wayland-surface--make
                   :bar bar
                   :frame-width 2 :frame-height 1 :frame-stride 8)))
    (cl-letf (((symbol-function 'slothbar--background-color)
               (lambda () color)))
      (should (equal (vconcat
                      (slothbar-backend-wayland--blank-frame surface))
                     [0 64 128 128 0 64 128 128]))
      (let ((frame (make-string 8 0)))
        (slothbar-backend-wayland--clear-frame surface frame)
        (should (equal (vconcat frame)
                       [0 64 128 128 0 64 128 128])))
      (let ((frame (make-string 8 0)))
        (slothbar-backend-wayland--fill-rect
         frame 8 0 0 2 1 (slothbar--background-color-for bar))
        (should (equal (vconcat frame)
                       [0 64 128 128 0 64 128 128])))
      ;; The partial-damage path uses the same resolved bar background.
      (let ((frame (make-string 8 0)))
        (aset surface
              (cl-struct-slot-offset
               'slothbar-backend-wayland-surface 'frame)
              frame)
        (aset surface
              (cl-struct-slot-offset
               'slothbar-backend-wayland-surface 'rendered)
              t)
        (slothbar-backend-wayland--compose-frame surface nil '((0 1)))
        (should (equal (vconcat (substring frame 0 4))
                       [0 64 128 128]))
        (should (equal (vconcat (substring frame 4 8))
                       [0 0 0 0]))))))

(ert-deftest slothbar-unit-wayland-module-background-opacity ()
  "Wayland module fills use resolved module background opacity and replace."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let* ((bar (slothbar-create :config '(:background-opacity 0.5)))
         (module (slothbar-module-create :name "wayland-bg" :width 2))
         (module-color (slothbar-color-from-plist
                        '(:red #xffff :green 0 :blue 0 :alpha #xffff)))
         (surface (slothbar-backend-wayland-surface--make
                   :bar bar
                   :logical-height 1
                   :frame-width 2 :frame-height 1 :frame-stride 8)))
    (setf (slothbar-module-rgb-background-color
           (slothbar-module-colors module))
          module-color)
    ;; Start with an already-translucent bar background pixel.
    (let ((frame (unibyte-string 128 128 128 128 128 128 128 128)))
      (aset surface
            (cl-struct-slot-offset
             'slothbar-backend-wayland-surface 'frame)
            frame)
      (slothbar-backend-wayland--draw-module surface module 0 0)
      ;; Red at 50% replaces the bar background; alpha does not accumulate.
      (should (equal (vconcat frame)
                     [0 0 128 128 0 0 128 128])))))

(ert-deftest slothbar-unit-wayland-blend-rect-and-draw-rect ()
  "Wayland rectangle blending and draw-rect scaling work."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let ((frame (unibyte-string 128 128 128 128))
        (color (slothbar-color-from-plist
                '(:red #xffff :green 0 :blue 0 :alpha #x8000))))
    (slothbar-backend-wayland--blend-rect frame 4 0 0 1 1 color)
    (should (equal (vconcat frame) [63 63 191 191])))
  (let* ((frame (make-string (* 8 6 4) 0))
         (color (slothbar-color-from-name "#ff0000"))
         (rect (slothbar-draw-rect-create
                :x 1 :y 2 :width 2 :height 1)))
    ;; Scale 2, module at (1, 0) -> buffer rect x=4, y=4, width=4, height=2.
    (slothbar-backend-wayland--draw-rect frame 32 2 1 0 rect color)
    (should (equal (vconcat
                    (substring frame (+ (* 4 32) (* 4 4))
                               (+ (* 4 32) (* 4 4) 4)))
                   [0 0 255 255]))
    (should (equal (vconcat (substring frame 0 4)) [0 0 0 0]))))

(ert-deftest slothbar-unit-wayland-draw-ops-background-decoration ()
  "Wayland draw ops paint backgrounds and decorations in order."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let* ((fg (slothbar-color-from-name "#ff0000"))
         (bg (slothbar-color-from-name "#0000ff"))
         (deco-color (slothbar-color-from-name "#00ff00"))
         (geometry (slothbar-draw-rect-create :x 1 :y 0 :width 4 :height 2))
         (deco-rect (slothbar-draw-rect-create :x 1 :y 1 :width 4 :height 1))
         (op (slothbar-draw-op-create
              :glyph-positions nil
              :color fg
              :background bg
              :geometry geometry
              :decorations (list (slothbar-draw-decoration-create
                                  :kind 'underline
                                  :rect deco-rect
                                  :color deco-color))))
         (surface (slothbar-backend-wayland-surface--make
                   :frame-width 8 :frame-height 4 :frame-stride 32
                   :frame (make-string (* 8 4 4) 0))))
    (slothbar-backend-wayland--draw-ops surface nil (list op) 2 1)
    (let ((frame (slothbar-backend-wayland-surface-frame surface)))
      ;; Background blue at buffer x=3..6, y=1..2.
      (should (equal (vconcat (substring frame (+ (* 1 32) (* 3 4))
                                          (+ (* 1 32) (* 3 4) 4)))
                     [255 0 0 255]))
      ;; Decoration green at buffer x=3..6, y=2.
      (should (equal (vconcat (substring frame (+ (* 2 32) (* 3 4))
                                          (+ (* 2 32) (* 3 4) 4)))
                     [0 255 0 255]))
      (should (equal (vconcat (substring frame 0 4)) [0 0 0 0])))))

(ert-deftest slothbar-unit-wayland-draw-ops-inverse-video ()
  "Wayland draw ops fill inverse-video backgrounds and draw swapped glyphs."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let* ((fg (slothbar-color-from-name "#ff0000"))
         (bg (slothbar-color-from-name "#0000ff"))
         (style (slothbar-text-style-create
                 :foreground fg :background bg :inverse-video t))
         (palette (vector style nil nil nil nil nil nil nil nil nil))
         (glyph (fontsloth-layout-glyph-position-create
                 :key (fontsloth-layout-glyph-raster-config-create
                       :glyph-id 1 :px 10 :font-identity "test")
                 :parent ?a :x 0 :y -10 :width 5 :height 10
                 :font-index 0 :user-data '("/fake")))
         (blended nil)
         (surface (slothbar-backend-wayland-surface--make
                   :frame-width 8 :frame-height 4 :frame-stride 32
                   :frame (make-string (* 8 4 4) 0))))
    (let ((ops (slothbar-text-draw-ops (list glyph) palette nil bg)))
      (cl-letf (((symbol-function 'slothbar-backend-wayland--glyph)
                 (lambda (&rest _)
                   (fontsloth-metrics+pixmap-create
                    :metrics (fontsloth-metrics-create
                              :width 1 :height 1)
                    :pixmap (make-vector 1 255))))
                ((symbol-function 'slothbar-backend-wayland--blend-glyph)
                 (lambda (_frame _stride _frame-width _frame-height fg-vector
                               left top _pixmap _width _height
                               &optional _clip)
                   (push (list :fg fg-vector :left left :top top) blended))))
        (slothbar-backend-wayland--draw-ops surface nil ops 0 0)))
    (let ((frame (slothbar-backend-wayland-surface-frame surface)))
      ;; Inverse-video fills the run with the logical foreground (red).
      (should (equal (vconcat (substring frame 0 4)) [0 0 255 255])))
    (let ((call (car blended)))
      ;; Glyph color is the logical background (blue): BGRA [255 0 0 255].
      (should (equal (vconcat (plist-get call :fg)) [255 0 0 255])))))

(ert-deftest slothbar-unit-wayland-draw-ops-clip-to-module ()
  "Wayland draw ops are clipped to the module rectangle."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let* ((fg (slothbar-color-from-name "#ff0000"))
         (module (slothbar-module-create :name "clipped" :width 4))
         (glyph (fontsloth-layout-glyph-position-create
                 :key (fontsloth-layout-glyph-raster-config-create
                       :glyph-id 1 :px 10 :font-identity "test")
                 :parent ?a :x 2 :y -1 :width 4 :height 1
                 :font-index 0 :user-data '("/fake")))
         (surface (slothbar-backend-wayland-surface--make
                   :logical-height 1
                   :frame-width 8 :frame-height 1 :frame-stride 32
                   :frame (make-string 32 0))))
    (cl-letf (((symbol-function 'slothbar-backend-wayland--glyph)
               (lambda (&rest _)
                 (fontsloth-metrics+pixmap-create
                  :metrics (fontsloth-metrics-create :width 4 :height 1)
                  :pixmap (make-vector 4 255)))))
      (let ((op (slothbar-draw-op-create
                 :glyph-positions (list glyph)
                 :color fg)))
        (slothbar-backend-wayland--draw-ops surface module (list op) 0 0)))
    (let ((frame (slothbar-backend-wayland-surface-frame surface)))
      (should (= 255 (aref frame (+ (* 2 4) 3))))
      (should (= 255 (aref frame (+ (* 3 4) 3))))
      (should (= 0 (aref frame (+ (* 4 4) 3))))
      (should (= 0 (aref frame (+ (* 5 4) 3))))))
  (let* ((fg (slothbar-color-from-name "#ff0000"))
         (bg (slothbar-color-from-name "#00ff00"))
         (module (slothbar-module-create :name "clipped-bg" :width 4))
         (op (slothbar-draw-op-create
              :color fg :background bg
              :geometry (slothbar-draw-rect-create
                         :x 0 :y 0 :width 8 :height 1)))
         (surface (slothbar-backend-wayland-surface--make
                   :logical-height 1
                   :frame-width 8 :frame-height 1 :frame-stride 32
                   :frame (make-string 32 0))))
    (slothbar-backend-wayland--draw-ops surface module (list op) 0 0)
    (let ((frame (slothbar-backend-wayland-surface-frame surface)))
      (should (= 255 (aref frame (+ (* 3 4) 3))))
      (should (= 0 (aref frame (+ (* 4 4) 3)))))))

(ert-deftest slothbar-unit-wayland-glyph-alpha-compositing ()
  "Wayland glyph blending uses source-over and preserves destination alpha."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let ((frame (unibyte-string 0 0 0 128 0 0 0 128))
        (fg (vector 0 0 255 255)))
    ;; Left glyph pixel is uncovered; right is fully covered.
    (slothbar-backend-wayland--blend-glyph
     frame 8 2 1 fg 0 0 (unibyte-string 0 255) 2 1)
    (should (equal (vconcat (substring frame 0 4)) [0 0 0 128]))
    (should (equal (vconcat (substring frame 4 8)) [0 0 255 255])))
  ;; Partial coverage over a translucent destination raises alpha correctly.
  (let ((frame (unibyte-string 0 0 0 128))
        (fg (vector 255 255 255 255)))
    (slothbar-backend-wayland--blend-glyph
     frame 4 1 1 fg 0 0 (unibyte-string 128) 1 1)
    (should (equal (vconcat frame) [128 128 128 191]))))

(ert-deftest slothbar-unit-wayland-image-alpha-compositing ()
  "Wayland image blending uses source-over and preserves destination alpha."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  ;; Straight RGBA red at 50% alpha over translucent black.
  (let ((frame (unibyte-string 0 0 0 128))
        (data (unibyte-string 255 0 0 128)))
    (slothbar-backend-wayland--blend-image
     frame 4 1 1 0 0 1 1 data)
    (should (equal (vconcat frame) [0 0 128 191])))
  ;; Opaque image pixels over a translucent background become opaque.
  (let ((frame (unibyte-string 10 20 30 128))
        (data (unibyte-string 255 0 0 255)))
    (slothbar-backend-wayland--blend-image
     frame 4 1 1 0 0 1 1 data)
    (should (equal (vconcat frame) [0 0 255 255]))))

(ert-deftest slothbar-unit-wayland-popup-opacity ()
  "Wayland popup conversion applies opacity and premultiplies ARGB."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let ((data (make-string 8 0)))
    (aset data 0 255)
    (aset data 3 255)
    (aset data 5 255)
    (aset data 7 128)
    (should (equal (vconcat (slothbar-backend-wayland--rgba->bgra data 1.0))
                   [0 0 255 255 0 128 0 128]))
    (should (equal (vconcat (slothbar-backend-wayland--rgba->bgra data 0.5))
                   [0 0 128 128 0 64 0 64]))))

(ert-deftest slothbar-unit-date-current-day ()
  "The date view records the current day only for the current month."
  (let ((module (slothbar-date-create))
        (slothbar-date-calendar (slothbar-date-calendar (slothbar-date-create))))
    (setf (slothbar-date-calendar module) 'gregorian
          (slothbar-date-calendar-year module) 2026
          (slothbar-date-calendar-month module) 12
          (slothbar-date-calendar-context module) 'gregorian)
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&rest _) '(2026 12)))
              ((symbol-function 'slothbar-format-calendar-time-string)
               (lambda (&rest _) "08")))
      (should (= 8 (slothbar-calendar-view-current-day
                    (slothbar-date--calendar-view module)))))))

(ert-deftest slothbar-unit-date-week-start-watcher ()
  "Date modules refcount the week-start watcher and refresh open popups."
  (let ((slothbar-date--week-start-subscribers 0)
        (slothbar-date--open-modules nil)
        (added 0)
        (removed 0)
        (refreshed nil)
        (m1 (slothbar-date-create))
        (m2 (slothbar-date-create)))
    (cl-letf (((symbol-function 'add-variable-watcher)
               (lambda (_symbol _function) (cl-incf added)))
              ((symbol-function 'remove-variable-watcher)
               (lambda (_symbol _function) (cl-incf removed)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar-date--calendar-refresh)
               (lambda (module) (push module refreshed))))
      (slothbar-date--subscribe-week-start)
      (slothbar-date--subscribe-week-start)
      (should (= 2 slothbar-date--week-start-subscribers))
      (should (= 1 added))
      (setq slothbar-date--open-modules (list m1 m2))
      (slothbar-date--week-start-changed
       'calendar-week-start-day 1 'set nil)
      (should (equal (list m2 m1) refreshed))
      (setq refreshed nil)
      (slothbar-date--week-start-changed
       'calendar-week-start-day 1 'let nil)
      (should-not refreshed)
      (slothbar-date--unsubscribe-week-start)
      (should (= 1 slothbar-date--week-start-subscribers))
      (slothbar-date--unsubscribe-week-start)
      (should (= 0 slothbar-date--week-start-subscribers))
      (should (= 1 removed)))))

(ert-deftest slothbar-unit-calendar-gregorian-registry ()
  "Gregorian is a first-class calendar with Roman %· output."
  (let ((time (date-to-time "2026-12-05 12:00:00")))
    (should (slothbar-calendar-spec-p
             (gethash 'gregorian slothbar-calendar-registry)))
    (should (equal "MMXXVI"
                   (slothbar-format-gregorian-time-string "%·" time nil)))
    (should (equal "2026|12|05|MMXXVI"
                   (slothbar-format-calendar-time-string
                    'gregorian "%Y|%m|%d|%·" time nil)))))

(ert-deftest slothbar-unit-calendar-view-gregorian ()
  "Gregorian calendar views expose a normalized seven-column grid."
  (let* ((calendar-week-start-day 0)
         (view (slothbar-calendar-view 'gregorian 2026 12)))
    (should (slothbar-calendar-view-p view))
    (should (string-match-p "2026" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (= 7 (length (slothbar-calendar-view-weekdays view))))
    (should (equal '(2026 11) (slothbar-calendar-view-previous view)))
    (should (equal '(2027 1) (slothbar-calendar-view-next view)))
    (should (equal (slothbar-date--month-grid 2026 12 0)
                   (slothbar-calendar-view-rows view))))
  (let* ((calendar-week-start-day 1)
         (view (slothbar-calendar-view 'gregorian 2026 12)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon"
                   (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal (slothbar-date--month-grid 2026 12 1)
                   (slothbar-calendar-view-rows view))))
  (should-not (slothbar-calendar-view 'no-such-calendar 2026 12)))

(ert-deftest slothbar-unit-date-calendar-view-bahai-current ()
  "A Bahá’í popup view starts from the Bahá’í current year, not Gregorian."
  (let* ((m (slothbar-date-create))
         (current (slothbar-calendar-current-year-month 'bahai)))
    (setf (slothbar-date-calendar m) 'bahai)
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12
          (slothbar-date-calendar-context m) 'gregorian)
    (let ((view (slothbar-date--calendar-view m)))
      (should (string-match-p (number-to-string (nth 0 current))
                              (slothbar-calendar-view-title view)))
      (should-not (string-match-p "2026"
                                  (slothbar-calendar-view-title view))))
      (should (eq 'bahai (slothbar-date-calendar-context m)))))

(ert-deftest slothbar-unit-calendar-view-bahai ()
  "Bahá’í views expose 19-day months, Ayyám-i-Há, and month navigation."
  (let ((view (slothbar-calendar-view 'bahai 181 1)))
    (should (string-match-p "Bahá 181" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (equal '(180 20) (slothbar-calendar-view-previous view)))
    (should (equal '(181 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 19)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'bahai 181 19)))
    (should (string-match-p "Ayyám-i-Há 181"
                            (slothbar-calendar-view-title view)))
    (should (equal '(181 18) (slothbar-calendar-view-previous view)))
    (should (equal '(181 20) (slothbar-calendar-view-next view)))
    (should (memq (length (delq nil (apply #'append
                                            (slothbar-calendar-view-rows view))))
                  '(4 5))))
  (let ((view (slothbar-calendar-view 'bahai 181 20)))
    (should (string-match-p "181" (slothbar-calendar-view-title view)))
    (should (equal '(181 19) (slothbar-calendar-view-previous view)))
    (should (equal '(182 1) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-bahai-day-style ()
  "Baha'i views can use Arabic-Indic year and day numerals."
  (let ((slothbar-bahai-day-style 'arabic-indic))
    (let ((view (slothbar-calendar-view 'bahai 181 1)))
      (should (equal "Bahá ١٨١"
                     (slothbar-calendar-view-title view)))
      (should (member "١"
                      (delq nil (apply #'append
                                      (slothbar-calendar-view-rows view))))))
    (should (equal "١٨١" (slothbar-bahai--number-label 181)))))

(ert-deftest slothbar-unit-calendar-view-chinese ()
  "Chinese views expose the header, leap months, and lunar day grids."
  (let ((view (slothbar-calendar-view 'chinese 4723 1)))
    (should (string-match-p "4723 丙午" (slothbar-calendar-view-title view)))
    (should (string-match-p "78/43" (slothbar-calendar-view-title view)))
    (should (string-match-p "正月" (slothbar-calendar-view-title view)))
    (should (string-match-p "M1" (slothbar-calendar-view-title view)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon"
                   (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal '(4722 12) (slothbar-calendar-view-previous view)))
    (should (equal '(4723 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'chinese 4722 6.5)))
    (should (string-match-p "閏六月" (slothbar-calendar-view-title view)))
    (should (string-match-p "Leap M6"
                            (slothbar-calendar-view-title view)))
    (should (equal '(4722 6) (slothbar-calendar-view-previous view)))
    (should (equal '(4722 7) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-current-chinese ()
  "Chinese current-date resolution uses the Huangdi year and raw month."
  (should (equal '(4723 1)
                 (slothbar-calendar-current-year-month
                  'chinese (date-to-time "2026-02-17 12:00:00")))))

(ert-deftest slothbar-unit-calendar-chinese-hanzi-days ()
  "The Chinese view can label cells with traditional day names."
  (let* ((slothbar-chinese-day-style 'hanzi)
         (view (slothbar-calendar-view 'chinese 4723 1)))
    (should (equal "初一"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-coptic-epact ()
  "Coptic years use Epact numerals and %· reflects the Era of Martyrs."
  (should (equal "𐋫𐋥" (slothbar-coptic-epact-numeral 25)))
  (should (equal "𐋡𐋠𐋹𐋭𐋣"
                 (slothbar-coptic-epact-numeral 1743)))
  (should (equal "𐋡𐋠𐋹𐋭𐋣"
                 (slothbar-format-coptic-time-string
                  "%·" (date-to-time "2026-12-05 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-coptic ()
  "Coptic views expose 30-day months, epagomenal days, and navigation."
  (let ((view (slothbar-calendar-view 'coptic 1743 3)))
    (should (string-match-p "Hatur 1743" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(1743 2) (slothbar-calendar-view-previous view)))
    (should (equal '(1743 4) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'coptic 1743 13)))
    (should (string-match-p "al-Nasi 1743"
                            (slothbar-calendar-view-title view)))
    (should (equal '(1743 12) (slothbar-calendar-view-previous view)))
    (should (equal '(1744 1) (slothbar-calendar-view-next view)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-coptic ()
  "Coptic current-date resolution returns the Era of Martyrs year and month."
  (should (equal '(1743 3)
                 (slothbar-calendar-current-year-month
                  'coptic (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-coptic-epact-days ()
  "The Coptic view can label day cells with Epact numerals."
  (let* ((slothbar-coptic-day-style 'epact)
         (view (slothbar-calendar-view 'coptic 1743 3)))
    (should (equal "𐋡"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-french-rural ()
  "French rural day names are exposed through %r."
  (should (equal "Jour du Chevreuil"
                 (slothbar-format-french-time-string
                  "%r" (date-to-time "2026-12-05 12:00:00") nil)))
  (should (equal "Jour du Cyprès"
                 (slothbar-format-french-time-string
                  "%r" (date-to-time "2026-12-07 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-french ()
  "French views use Roman-year/rural headers and décade-width rows."
  (let ((view (slothbar-calendar-view 'french 2 1)))
    (should (equal "Vendémiaire II · Jour du Raisin"
                   (slothbar-calendar-view-title view)))
    (should (= 10 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(1 13) (slothbar-calendar-view-previous view)))
    (should (equal '(2 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'french 3 13)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))
    (should (equal '(3 12) (slothbar-calendar-view-previous view)))
    (should (equal '(4 1) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-current-french ()
  "French current-date resolution returns the Republican year and month."
  (should (equal '(235 3)
                 (slothbar-calendar-current-year-month
                  'french (date-to-time "2026-12-07 12:00:00")))))

(ert-deftest slothbar-unit-calendar-ethiopic-geez ()
  "Ethiopic years use Geʿez numerals and %· reflects the Ethiopic year."
  (should (equal "፩" (slothbar-ethiopic-geez-numeral 1)))
  (should (equal "፳፭" (slothbar-ethiopic-geez-numeral 25)))
  (should (equal "፻" (slothbar-ethiopic-geez-numeral 100)))
  (should (equal "፳፻፲፱" (slothbar-ethiopic-geez-numeral 2019)))
  (should (equal "፳፻፲፱"
                 (slothbar-format-ethiopic-time-string
                  "%·" (date-to-time "2026-12-05 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-ethiopic ()
  "Ethiopic views expose 30-day months, Paguem, and navigation."
  (let ((view (slothbar-calendar-view 'ethiopic 2019 3)))
    (should (string-match-p "Khedar 2019" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(2019 2) (slothbar-calendar-view-previous view)))
    (should (equal '(2019 4) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'ethiopic 2019 13)))
    (should (string-match-p "Paguem 2019"
                            (slothbar-calendar-view-title view)))
    (should (equal '(2019 12) (slothbar-calendar-view-previous view)))
    (should (equal '(2020 1) (slothbar-calendar-view-next view)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-ethiopic ()
  "Ethiopic current-date resolution returns the Ethiopic year and month."
  (should (equal '(2019 3)
                 (slothbar-calendar-current-year-month
                  'ethiopic (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-ethiopic-geez-days ()
  "The Ethiopic view can label day cells with Geʿez numerals."
  (let* ((slothbar-ethiopic-day-style 'geez)
         (view (slothbar-calendar-view 'ethiopic 2019 3)))
    (should (equal "፩"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-bahai ()
  "Bahá’í current-date resolution maps Ayyám-i-Há and ‘Alá’ to pseudo-months."
  (should (equal '(181 1)
                 (slothbar-calendar-current-year-month
                  'bahai (date-to-time "2024-03-20 12:00:00"))))
  (should (equal '(180 20)
                 (slothbar-calendar-current-year-month
                  'bahai (date-to-time "2024-03-19 12:00:00")))))

(ert-deftest slothbar-unit-calendar-view-normalize ()
  "Custom view plists normalize with explicit and default geometry."
  (let ((view (slothbar-calendar--normalize-view
               '(:title "Custom" :week-length 10 :week-start 1
                 :rows ((1 2 3 4 5 6 7 8 9 10))))))
    (should (slothbar-calendar-view-p view))
    (should (equal "Custom" (slothbar-calendar-view-title view)))
    (should (= 10 (slothbar-calendar-view-week-length view)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal '((1 2 3 4 5 6 7 8 9 10))
                   (slothbar-calendar-view-rows view)))))

(ert-deftest slothbar-unit-calendar-current-year-month ()
  "Calendar current-date resolution supports Gregorian and custom specs."
  (let ((time (date-to-time "2026-12-07 12:00:00")))
    (should (equal '(2026 12)
                   (slothbar-calendar-current-year-month 'gregorian time)))
    (unwind-protect
        (progn
          (slothbar-register-calendar
           'unit-current-calendar
           :current-fn (lambda (_time _zone) '(42 7)))
          (should (equal '(42 7)
                         (slothbar-calendar-current-year-month
                          'unit-current-calendar time)))
          (should-not (slothbar-calendar-current-year-month
                       'no-such-calendar time)))
      (remhash 'unit-current-calendar slothbar-calendar-registry))))

(ert-deftest slothbar-unit-date-calendar-popup-open ()
  "Opening the date calendar creates a popup and presents the rendered view."
  (let* ((m (slothbar-date-create))
         (bar (slothbar-create :pixel-width 100 :pixel-height 20))
         (popup (slothbar-popup--make :backend 'test :bar bar :state 'state
                                      :x 0 :y 0 :width 100 :height 100))
         (presented nil))
    (setf (slothbar-module-bar m) bar
          (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (cl-letf (((symbol-function 'slothbar-date--calendar-geometry)
               (lambda (&rest _) (list 100 100 10 20)))
              ((symbol-function 'slothbar-popup-create)
               (lambda (&rest _) popup))
              ((symbol-function 'slothbar-date--calendar-render)
               (lambda (&rest _) "FRAME"))
              ((symbol-function 'slothbar-popup-present)
               (lambda (_popup frame) (setq presented frame)))
              ((symbol-function 'slothbar-popup-destroy)
               (lambda (&rest _) nil)))
      (should (eq popup (slothbar-date--calendar-open m 0)))
      (should (eq popup (slothbar-date-calendar-popup m)))
      (should (equal "FRAME" presented))
      (slothbar-date--calendar-close m)
      (should-not (slothbar-date-calendar-popup m)))))

(ert-deftest slothbar-unit-date-calendar-click-deferred ()
  "Calendar open is deferred out of the pointer dispatch."
  (let ((m (slothbar-date-create))
        (opened nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar-date--calendar-open)
               (lambda (&rest _) (setq opened t))))
      (slothbar-module-click m 3 4 :left)
      (should opened))))

(ert-deftest slothbar-unit-date-calendar-geometry-width ()
  "Calendar geometry uses the widest weekday heading for every column."
  (let ((view (slothbar-calendar--normalize-view
               '(:week-length 10
                 :weekdays ["Sun" "Mon" "Wed" "Thu" "Fri" "Sat"]
                 :rows ((1 2 3 4 5 6 7 8 9 10))))))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (text) (if (equal text "Wed") 24 10))))
      (pcase-let* ((`(,width _height ,cell _row-height)
                    (slothbar-date--calendar-geometry view)))
        (should (= 10 (slothbar-calendar-view-week-length view)))
        (should (= 24 cell))
        (should (>= width (+ (* 10 cell)
                             (* 2 slothbar-menu-padding))))))))

(ert-deftest slothbar-unit-date-calendar-title-lines ()
  "Wide headers split into two centered lines and truncate with an ellipsis."
  (cl-letf (((symbol-function 'slothbar-menu--text-width)
             (lambda (text) (length text))))
    (let ((lines (slothbar-date--calendar-title-lines
                  "4723 丙午 · 78/43 · Fire Horse · 正月 · Month 1" 18)))
      (should (= 2 (length lines)))
      (should (cl-every (lambda (line) (<= (length line) 18)) lines)))
    (let ((lines (slothbar-date--calendar-title-lines
                  "ABCDEFGHIJKLMNOPQRSTUVWXYZ" 5)))
      (should (= 1 (length lines)))
      (should (string-suffix-p "…" (car lines))))))

(ert-deftest slothbar-unit-date-calendar-render-bottom-row ()
  "The last day row stays inside the rendered frame."
  (let ((positions nil)
        (view (slothbar-calendar--normalize-view
               '(:title "TITLE"
                 :week-length 7
                 :week-start 0
                 :weekdays ["S" "M" "T" "W" "T" "F" "S"]
                 :rows ((1 2 3 4 5 6 7)
                        (8 9 10 11 12 13 14))))))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (_text) 10))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height x y text _color)
                 (push (cons text y) positions)))
              ((symbol-function 'slothbar--background-color)
               (lambda () (slothbar-color-from-name "#000000")))
              ((symbol-function 'slothbar--foreground-color)
               (lambda () (slothbar-color-from-name "#ffffff"))))
      (slothbar-date--calendar-render view 100 80 10 20))
    (let ((last (cdr (assoc "9" positions))))
      (should last)
      (should (< last 80)))))

(ert-deftest slothbar-unit-date-calendar-column-gap ()
  "Column gaps add space between, but not after, calendar columns."
  (let ((view (slothbar-calendar--normalize-view
               '(:title "T"
                 :week-length 7
                 :week-start 0
                 :weekdays ["S" "M" "T" "W" "T" "F" "S"]
                 :rows ((1 2 3 4 5 6 7)))))
        (slothbar--bar nil)
        (slothbar-width 0))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (_text) 10)))
      (let ((slothbar-date-calendar-column-gap 0))
        (pcase-let* ((`(,plain-width _height ,cell _row-height)
                      (slothbar-date--calendar-geometry view)))
          (let ((slothbar-date-calendar-column-gap 2))
            (pcase-let* ((`(,gapped-width _height _cell _row-height)
                          (slothbar-date--calendar-geometry view)))
              (should (= (+ plain-width (* 6 2)) gapped-width))
              (should (= cell (slothbar-date--calendar-cell-width view))))))))))

(ert-deftest slothbar-unit-date-calendar-anchor-x ()
  "Calendar popups align to the module's left or right edge."
  (let ((bar (slothbar-create :pixel-width 200)))
    ;; Left-side module: popup left edge at module left.
    (should (= 10 (slothbar-date--calendar-anchor-x bar 10 30 100)))
    ;; Right-side module: popup right edge at module right.
    (should (= 80 (slothbar-date--calendar-anchor-x bar 150 30 100)))))

(ert-deftest slothbar-unit-date-calendar-cycle ()
  "Calendar month navigation uses the normalized view's previous/next."
  (let ((m (slothbar-date-create))
        (refreshed nil))
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (cl-letf (((symbol-function 'slothbar-date--calendar-refresh)
               (lambda (&rest _) (setq refreshed t))))
      (should (slothbar-date--calendar-cycle m 1))
      (should (equal 2027 (slothbar-date-calendar-year m)))
      (should (equal 1 (slothbar-date-calendar-month m)))
      (should refreshed))))

(ert-deftest slothbar-unit-date-set-current-calendar ()
  "Interactive calendar values are coerced and set the module preference."
  (let ((module (slothbar-date-create)))
    (cl-letf (((symbol-function 'slothbar-module--find-visible-by-name)
               (lambda (_name) module)))
      (slothbar-date-set-current-calendar "julian")
      (should (eq 'julian (slothbar-date-preferred-calendar module)))
      (should (null (slothbar-date-calendar module)))
      (should (slothbar-module-needs-refresh? module))
      (slothbar-date-set-current-calendar 'persian)
      (should (eq 'persian (slothbar-date-preferred-calendar module)))
      (should (null (slothbar-date-calendar module)))
      (setf (slothbar-date-calendar module) 'islamic)
      (slothbar-date-set-current-calendar 'julian)
      (should (eq 'julian (slothbar-date-preferred-calendar module)))
      (should (eq 'islamic (slothbar-date-calendar module))))))

(ert-deftest slothbar-unit-date-cycle-current-format ()
  "The interactive date-format command cycles the selected visible module."
  (let ((m (slothbar-date-create))
        (step nil))
    (cl-letf (((symbol-function 'slothbar-module--find-visible-by-name)
               (lambda (_name) m))
              ((symbol-function 'slothbar-date--cycle-format)
               (lambda (_module arg) (setq step arg))))
      (slothbar-date-cycle-current-format 3)
      (should (= 3 step)))))

(ert-deftest slothbar-unit-date-format-presets ()
  "Date scroll actions cycle and wrap format presets per module."
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((first . "ONE")
                                 (second . "TWO")
                                 (third . "THREE"))))
    (should (= 0 (slothbar-date-format-index m)))
    (slothbar-module-action m :scroll-down nil nil)
    (should (equal "TWO" (slothbar-module-format m)))
    (should (= 1 (slothbar-date-format-index m)))
    (should (slothbar-module-needs-refresh? m))
    (slothbar-module-action m :scroll-up nil nil)
    (should (equal "ONE" (slothbar-module-format m)))
    (slothbar-module-action m :scroll-up nil nil)
    (should (equal "THREE" (slothbar-module-format m)))
    (should (= 2 (slothbar-date-format-index m)))
    (slothbar-module-action m :scroll-down nil nil)
    (should (equal "ONE" (slothbar-module-format m)))))

(ert-deftest slothbar-unit-date-preset-seasonal-marker ()
  "Every default date preset carries the seasonal zone-color marker."
  (dolist (entry slothbar-date-formats)
    (let ((format (if (consp (cdr entry)) (cadr entry) (cdr entry))))
      (should (string-match-p (regexp-quote "%ζ^;") format)))))

(ert-deftest slothbar-unit-date-calendar-preset ()
  "Calendar presets store a calendar symbol and resolve at format time."
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((plain . "TIME")
                                 (julian . ("%F" julian)))))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) (error "unexpected warning"))))
      (slothbar-module-action m :scroll-down nil nil)
      (should (eq 'julian (slothbar-date-calendar m)))
      (should (string-match-p "[0-9]"
                              (slothbar-date-format-format m)))
      (slothbar-module-action m :scroll-down nil nil)
      (should (null (slothbar-date-calendar m)))
      (should (equal "TIME" (slothbar-date-format-format m)))))
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((bahai . ("%Y" bahai)))))
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (slothbar-module-action m :scroll-down nil nil)
    (should (eq 'bahai (slothbar-date-calendar m)))
    (should (null (slothbar-date-calendar-year m)))
    (should (null (slothbar-date-calendar-month m)))))

(ert-deftest slothbar-unit-date-invalid-calendar-warning ()
  "An unknown preset calendar warns, then uses the preferred calendar."
  (let ((m (slothbar-date-create))
        (warnings 0)
        (slothbar-date-formats '((plain . "TIME")
                                 (bad . ("%Y" no-such-calendar))))
        (slothbar-date-preferred-calendar 'gregorian))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) (cl-incf warnings))))
      (slothbar-module-action m :scroll-down nil nil)
      (should (= 1 warnings))
      (should (eq 'no-such-calendar (slothbar-date-calendar m)))
      (let ((formatted (slothbar-date-format-format m)))
        (should (and (= 4 (length formatted))
                     (cl-every (lambda (char) (and (>= char ?0) (<= char ?9))) formatted))))
      (should (= 1 warnings)))))

(ert-deftest slothbar-unit-date-preferred-formatter ()
  "The module preferred calendar controls formatting until overridden."
  (let ((m (slothbar-date-create))
        (slothbar-date-preferred-calendar 'persian))
    (setf (slothbar-date-preferred-calendar m) 'julian
          (slothbar-module-format m) "%·")
    (should (string-match-p "[IVX]" (slothbar-date-format-format m)))
    (setf (slothbar-date-calendar m) 'persian)
    (should (string-match-p "[۰-۹]" (slothbar-date-format-format m)))))

(ert-deftest slothbar-unit-date-preferred-calendar-precedence ()
  "Explicit calendar beats module preference, then global preference."
  (let ((m (slothbar-date-create))
        (slothbar-date-preferred-calendar 'bahai))
    (should (eq 'bahai (slothbar-date--select-calendar m)))
    (setf (slothbar-date-preferred-calendar m) 'julian)
    (should (eq 'julian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-calendar m) 'persian)
    (should (eq 'persian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-calendar m) nil)
    (should (eq 'julian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-preferred-calendar m) nil)
    (should (eq 'bahai (slothbar-date--select-calendar m)))
    (setq slothbar-date-preferred-calendar nil)
    (should (eq 'gregorian (slothbar-date--select-calendar m)))))

(ert-deftest slothbar-unit-xcb-bar-geometry ()
  "The XCB backend resolves geometry from each bar."
  (require 'slothbar-backend-xcb)
  (let ((bar (slothbar-create :pixel-width 200
                              :pixel-height 20
                              :x-offset 1080
                              :y-offset 700
                              :bottom t)))
    (should (equal (slothbar-backend-xcb--bar-geometry bar)
                   '(:x 1080 :y 700 :width 200 :height 20 :bottom t))))
  (let ((slothbar-width 500)
        (slothbar-height 30)
        (slothbar-offset-x 4)
        (slothbar-offset-y 5)
        (slothbar-is-bottom t))
    (should (equal (slothbar-backend-xcb--bar-geometry nil)
                   '(:x 4 :y 5 :width 500 :height 30 :bottom t)))))

(ert-deftest slothbar-unit-xcb-bar-struts ()
  "The XCB backend gives each bar struts over its own edge span."
  (require 'slothbar-backend-xcb)
  (let ((slothbar-margin-y 2)
        (top (slothbar-create :pixel-width 200
                              :pixel-height 20
                              :x-offset 0
                              :y-offset 0))
        (end (slothbar-create :pixel-width 200
                              :pixel-height 24
                              :x-offset 1080
                              :y-offset 0))
        (bottom (slothbar-create :pixel-width 300
                                 :pixel-height 20
                                 :x-offset 0
                                 :y-offset 700
                                 :bottom t)))
    (should (equal (slothbar-backend-xcb--bar-struts top 720)
                   '(22 0 0 0 199 0 0)))
    (should (equal (slothbar-backend-xcb--bar-struts end 720)
                   '(26 0 0 1080 1279 0 0)))
    (should (equal (slothbar-backend-xcb--bar-struts bottom 720)
                   '(0 22 0 0 0 0 299)))))

(ert-deftest slothbar-unit-render-xcb-argb-pixmap-and-picture ()
  "ARGB render helpers select 32-bit depth and ARGB32 picture format."
  (require 'slothbar-render-xcb)
  (let ((pixmap-call nil))
    (cl-letf (((symbol-function 'slothbar-render-create-pixmap)
               (lambda (c id width height &optional depth)
                 (setq pixmap-call (list c id width height depth)))))
      (slothbar-render-create-argb-pixmap 'conn 123 40 20)
      (should (equal pixmap-call '(conn 123 40 20 32)))))
  (let ((formats nil)
        (requests nil))
    (cl-letf (((symbol-function 'xcb:generate-id) (lambda (_c) 77))
              ((symbol-function 'slothbar-render--format)
               (lambda (_c standard)
                 (push standard formats)
                 'format-object))
              ((symbol-function 'xcb:-+request)
               (lambda (_c request)
                 (push request requests)
                 nil)))
      (should (= 77 (slothbar-render-create-picture 'conn 'pmap)))
      (let ((picture (car requests)))
        (should (eq 'format-object (slot-value picture 'format)))
        (should (eq 'pmap (slot-value picture 'drawable)))
        (should (equal formats (list xcb:renderutil:PICT_STANDARD:RGB_24))))
      (setq requests nil formats nil)
      (should (= 77 (slothbar-render-create-argb-picture 'conn 'pmap)))
      (let ((picture (car requests)))
        (should (eq 'format-object (slot-value picture 'format)))
        (should (equal formats
                       (list xcb:renderutil:PICT_STANDARD:ARGB_32)))))))

(ert-deftest slothbar-unit-render-xcb-premultiplied-conversions ()
  "ARGB pixel, color, and byte conversions premultiply alpha."
  (require 'slothbar-render-xcb)
  (let ((color (slothbar-color-from-plist
                '(:red #xffff :green #x8000 :blue 0 :alpha #x8000))))
    (should (equal #x80804000
                   (slothbar-render-color->premultiplied-argb color)))
    (should (equal #x40402000
                   (slothbar-render-color->premultiplied-argb color 0.5)))
    (should-not (slothbar-render-color->premultiplied-argb nil))
    (let ((xcolor (slothbar-render-color->premultiplied-xcb color)))
      (should (= #x8000 (slot-value xcolor 'alpha)))
      (should (= #x8000 (slot-value xcolor 'red)))
      (should (= #x4000 (slot-value xcolor 'green)))
      (should (= 0 (slot-value xcolor 'blue))))
    (let ((xcolor (slothbar-render-color->premultiplied-xcb color 0.5)))
      (should (= #x4000 (slot-value xcolor 'alpha)))
      (should (= #x4000 (slot-value xcolor 'red)))
      (should (= #x2000 (slot-value xcolor 'green))))
    (should-not (slothbar-render-color->premultiplied-xcb nil)))
  (let ((data (make-string 8 0)))
    (aset data 0 255)
    (aset data 3 255)
    (aset data 4 255)
    (aset data 5 255)
    (aset data 6 255)
    (aset data 7 128)
    (should (equal (vconcat
                    (slothbar-render-rgba->premultiplied-argb data 1.0 t))
                   [0 0 255 255 128 128 128 128]))
    (should (equal (vconcat
                    (slothbar-render-rgba->premultiplied-argb data 1.0 nil))
                   [255 255 0 0 128 128 128 128]))
    (should (equal (vconcat
                    (slothbar-render-rgba->premultiplied-argb data 0.5 t))
                   [0 0 128 128 64 64 64 64]))))

(ert-deftest slothbar-unit-render-xcb-argb-requests ()
  "ARGB fill and composite helpers send Over requests with proper geometry."
  (require 'slothbar-render-xcb)
  (let ((color (slothbar-color-from-plist
                '(:red #xffff :green 0 :blue 0 :alpha #x8000)))
        (filled nil)
        (composited nil))
    (cl-letf (((symbol-function 'xcb:-+request-checked)
               (lambda (_c request)
                 (push request filled)
                 nil))
              ((symbol-function 'xcb:-request-check)
               (lambda (_c _result) nil)))
      (slothbar-render-fill-argb-rectangle
       'conn 'picture color 1 2 3 4 0.5)
      (let ((request (car filled)))
        (should (= xcb:render:PictOp:Over (slot-value request 'op)))
        (should (eq 'picture (slot-value request 'dst)))
        (let ((xcolor (slot-value request 'color)))
          (should (= #x4000 (slot-value xcolor 'alpha)))
          (should (= #x4000 (slot-value xcolor 'red))))
        (let ((rect (car (slot-value request 'rects))))
          (should (= 1 (slot-value rect 'x)))
          (should (= 2 (slot-value rect 'y)))
          (should (= 3 (slot-value rect 'width)))
          (should (= 4 (slot-value rect 'height))))))
    (cl-letf (((symbol-function 'xcb:-+request)
               (lambda (_c request)
                 (push request composited)
                 nil)))
      (slothbar-render-composite-argb-picture 'conn 11 22 3 4 5 6 7 8)
      (let ((request (car composited)))
        (should (= xcb:render:PictOp:Over (slot-value request 'op)))
        (should (= 11 (slot-value request 'src)))
        (should (= 22 (slot-value request 'dst)))
        (should (= 3 (slot-value request 'dst-x)))
        (should (= 4 (slot-value request 'dst-y)))
        (should (= 5 (slot-value request 'width)))
        (should (= 6 (slot-value request 'height)))
        (should (= 7 (slot-value request 'src-x)))
        (should (= 8 (slot-value request 'src-y)))
        (should (= 0 (slot-value request 'mask))))
      (setq composited nil)
      (slothbar-render-composite-argb-picture
       'conn 11 22 3 4 5 6 7 8 xcb:render:PictOp:Src)
      (should (= xcb:render:PictOp:Src
                 (slot-value (car composited) 'op))))))

(ert-deftest slothbar-unit-render-xcb-fill-rectangle-origin ()
  "GC rectangle fills honor an explicit origin."
  (require 'slothbar-render-xcb)
  (let ((requests nil))
    (cl-letf (((symbol-function 'xcb:-+request-checked)
               (lambda (_c request) (push request requests) nil))
              ((symbol-function 'xcb:-request-check)
               (lambda (_c _result) nil)))
      (slothbar-render-fill-rectangle 'conn 'gc 'drawable 10 5 3 4)
      (let ((rect (car (slot-value (car requests) 'rectangles))))
        (should (= 3 (slot-value rect 'x)))
        (should (= 4 (slot-value rect 'y)))
        (should (= 10 (slot-value rect 'width)))
        (should (= 5 (slot-value rect 'height)))))))

(ert-deftest slothbar-unit-xcb-fill-module-rectangle ()
  "XCB module rectangle fills use ARGB or opaque primitives."
  (require 'slothbar-backend-xcb)
  (let* ((backend (slothbar-backend-xcb--make :kind 'xcb :connection 'conn))
         (color (slothbar-color-from-name "#ff0000"))
         (rect (slothbar-draw-rect-create :x 1 :y 2 :width 3 :height 4))
         (argb-surface (slothbar-backend-xcb--module-surface-create
                        :argb t :picture 'pic))
         (opaque-surface (slothbar-backend-xcb--module-surface-create
                          :argb nil :gc 'gc :pixmap 'pm))
         (argb-calls nil)
         (gc-fills nil)
         (gc-requests nil))
    (cl-letf (((symbol-function 'slothbar-render-fill-argb-rectangle)
               (lambda (&rest args) (push args argb-calls)))
              ((symbol-function 'slothbar-render-fill-rectangle)
               (lambda (&rest args) (push args gc-fills)))
              ((symbol-function 'xcb:-+request-checked)
               (lambda (_c request) (push request gc-requests) nil))
              ((symbol-function 'xcb:-request-check)
               (lambda (_c _result) nil)))
      (slothbar-backend-xcb--fill-module-rectangle
       backend argb-surface rect color)
      (should (equal (car argb-calls)
                     (list 'conn 'pic color 1 2 3 4 1.0
                           xcb:render:PictOp:Over)))
      (slothbar-backend-xcb--fill-module-rectangle
       backend opaque-surface rect color)
      (should (equal (car gc-fills) (list 'conn 'gc 'pm 3 4 1 2)))
      (should (equal (slot-value (car gc-requests) 'foreground)
                     (slothbar-render-color->pixel color))))))

(ert-deftest slothbar-unit-xcb-draw-text-background-decoration ()
  "XCB draw-text fills backgrounds and decorations around glyphs."
  (require 'slothbar-backend-xcb)
  (let* ((backend (slothbar-backend-xcb--make :kind 'xcb :connection 'conn))
         (module (slothbar-module-create :name "xcb-op" :width 4))
         (surface (slothbar-backend-xcb--module-surface-create
                   :pixmap 'pm :gs 'gs :picture 'pic :argb t
                   :pens (make-hash-table :test 'equal)))
         (bg (slothbar-color-from-name "#0000ff"))
         (fg (slothbar-color-from-name "#ff0000"))
         (deco-color (slothbar-color-from-name "#00ff00"))
         (geometry (slothbar-draw-rect-create :x 0 :y 0 :width 4 :height 2))
         (deco-rect (slothbar-draw-rect-create :x 0 :y 1 :width 4 :height 1))
         (op (slothbar-draw-op-create
              :glyph-positions nil
              :color fg
              :background bg
              :geometry geometry
              :decorations (list (slothbar-draw-decoration-create
                                  :kind 'underline
                                  :rect deco-rect
                                  :color deco-color))))
         (calls nil))
    (cl-letf (((symbol-function 'slothbar-text-draw-ops)
               (lambda (&rest _) (list op)))
              ((symbol-function 'slothbar-backend-xcb--fill-module-rectangle)
               (lambda (_backend _surface rect color)
                 (push (list :fill rect color) calls)))
              ((symbol-function 'slothbar-render--create-pen)
               (lambda (_c _color) 'pen))
              ((symbol-function 'slothbar-render-draw-text)
               (lambda (_c _pmap _gs positions color _picture _pen)
                 (push (list :text color positions) calls))))
      (slothbar-backend-xcb--draw-text backend module surface))
    (setq calls (nreverse calls))
    (should (equal (mapcar #'car calls) '(:fill :text :fill)))
    (should (equal (nth 1 (nth 0 calls)) geometry))
    (should (equal (nth 2 (nth 0 calls)) bg))
    (should (equal (nth 1 (nth 1 calls)) fg))
    (should (equal (nth 1 (nth 2 calls)) deco-rect))
    (should (equal (nth 2 (nth 2 calls)) deco-color))))

(ert-deftest slothbar-unit-background-opacity-watcher ()
  "Changing background opacity invalidates bars and triggers a refresh."
  (let* ((backend (make-slothbar-unit-present-backend :kind 'test))
         (module (slothbar-module-create :name "opacity" :width 10))
         (bar (slothbar-create :display-backend backend
                               :module-list (list module)
                               :pixel-width 100 :pixel-height 20))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--enabled t)
         (slothbar-background-opacity 1.0)
         (refreshed 0)
         (seen-opacity nil))
    (setf (slothbar-placements bar) (list (list (list 0 0) module)))
    (cl-letf (((symbol-function 'slothbar-refresh-modules)
               (lambda (&optional _modules _bar)
                 (setq refreshed (1+ refreshed)
                       seen-opacity slothbar-background-opacity))))
      (slothbar--watch-background-opacity
       'slothbar-background-opacity 0.5 'set nil)
      (should (= 1 refreshed))
      (should (= 0.5 seen-opacity))
      (should-not (slothbar-placements bar))
      (should (slothbar-module-needs-refresh? module))
      (setq refreshed 0)
      (setf (slothbar-placements bar) :keep
            (slothbar-module-needs-refresh? module) nil)
      (slothbar--watch-background-opacity
       'slothbar-background-opacity 0.5 'let nil)
      (should (= 0 refreshed))
      (should (eq :keep (slothbar-placements bar)))
      (should-not (slothbar-module-needs-refresh? module)))))

(ert-deftest slothbar-unit-update-bar-background-invalidation ()
  "A background-only config change invalidates bar and module backgrounds."
  (let* ((slothbar-modules nil)
         (backend (make-slothbar-unit-backend :kind 'test))
         (module (slothbar-module-create :name "opacity-module" :width 10))
         (bar (slothbar-create
               :id '("main" "A")
               :config '(:id "main" :output "A" :width 100 :height 20
                         :offset-x 0 :offset-y 0 :background-opacity 1.0)
               :output "A" :pixel-width 100 :pixel-height 20
               :x-offset 0 :y-offset 0 :module-list (list module)))
         (slothbar--enabled nil)
         (spec (list
                :config '(:id "main" :output "A" :width 100 :height 20
                          :offset-x 0 :offset-y 0 :background-opacity 0.5)
                :index 0 :output "A")))
    (setf (slothbar-placements bar) (list (list (list 0 0) module))
          (slothbar-module-needs-refresh? module) nil)
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1000) (height . 700)))))
      (should (slothbar--update-bar backend bar spec)))
    (should-not (slothbar-placements bar))
    (should (slothbar-module-needs-refresh? module))))

(ert-deftest slothbar-unit-xcb-bar-surface-resize ()
  "Resizing an ARGB bar surface recreates its pixmap and picture."
  (require 'slothbar-backend-xcb)
  (let* ((backend (slothbar-backend-xcb--make :kind 'xcb
                                               :connection 'conn))
         (surface (slothbar-backend-xcb-surface--make
                   :backend backend
                   :pixmap 11 :picture 12 :argb t
                   :width 10 :height 20))
         (requests nil)
         (created-pixmap nil)
         (next-id 0))
    (cl-letf (((symbol-function 'xcb:generate-id)
               (lambda (_c) (setq next-id (1+ next-id)) (+ 100 next-id)))
              ((symbol-function 'xcb:-+request)
               (lambda (_c request) (push request requests)))
              ((symbol-function 'slothbar-render-create-argb-pixmap)
               (lambda (_c id w h) (setq created-pixmap (list id w h))))
              ((symbol-function 'slothbar-render-create-argb-picture)
               (lambda (_c pmap)
                 (should (= 101 pmap))
                 200)))
      (slothbar-backend-xcb--resize-bar-surface surface 30 40)
      (should (equal created-pixmap '(101 30 40)))
      (should (= 200 (slothbar-backend-xcb-surface-picture surface)))
      (should (= 101 (slothbar-backend-xcb-surface-pixmap surface)))
      (should (= 30 (slothbar-backend-xcb-surface-width surface)))
      (should (= 40 (slothbar-backend-xcb-surface-height surface)))
      (should (= 2 (length requests)))
      (setq requests nil created-pixmap nil)
      (slothbar-backend-xcb--resize-bar-surface surface 30 40)
      (should-not requests)
      (should-not created-pixmap))))

(ert-deftest slothbar-unit-xcb-compositing-detection ()
  "XCB bar ARGB surfaces require an EWMH compositing manager."
  (require 'slothbar-backend-xcb)
  (let ((owner 0)
        (old-atom (and (boundp 'xcb:Atom:_NET_WM_CM_S0)
                       (symbol-value 'xcb:Atom:_NET_WM_CM_S0))))
    (unwind-protect
        (progn
          (set 'xcb:Atom:_NET_WM_CM_S0 77)
          (cl-letf (((symbol-function 'xcb:icccm:intern-atoms)
                     (lambda (_connection _atoms) nil))
                    ((symbol-function 'xcb:-+request-unchecked)
                     (lambda (_connection request)
                       (should (= 77 (slot-value request 'selection)))
                       'request))
                    ((symbol-function 'xcb:-+reply)
                     (lambda (&rest _)
                       (when (> owner 0)
                         (list (make-instance
                                'xcb:GetSelectionOwner~reply
                                :owner owner))))))
            (should-not (slothbar-backend-xcb--compositing-p 'conn))
            (setq owner 2097154)
            (should (slothbar-backend-xcb--compositing-p 'conn))))
      (if old-atom
          (set 'xcb:Atom:_NET_WM_CM_S0 old-atom)
        (makunbound 'xcb:Atom:_NET_WM_CM_S0)))))

(defface slothbar-unit-menu-explicit-face
  '((t :foreground "#123456" :background "#654321"))
  "Explicit test face for menu attribute resolution."
  :group 'slothbar)

(defface slothbar-unit-menu-ancestor-face
  '((t :inherit slothbar-unit-menu-explicit-face))
  "Inherited test face for menu attribute resolution."
  :group 'slothbar)

(ert-deftest slothbar-unit-color-face-explicit-attribute ()
  "Explicit face attributes follow inheritance without default fallback."
  (should (equal (slothbar-color-from-name "#123456")
                 (slothbar-color-face-explicit-attribute
                  'slothbar-unit-menu-explicit-face :foreground)))
  (should (equal (slothbar-color-from-name "#654321")
                 (slothbar-color-face-explicit-attribute
                  'slothbar-unit-menu-ancestor-face :background)))
  (should-not (slothbar-color-face-explicit-attribute
               'slothbar-menu-item-selected :foreground))
  (should-not (slothbar-color-face-explicit-attribute
               'slothbar-menu-item-selected :background)))

(ert-deftest slothbar-unit-popup-face-definitions ()
  "Popup and menu faces exist and the popup face inherits the bar face."
  (dolist (face '(slothbar-popup slothbar-menu-item-selected
                  slothbar-menu-item-disabled slothbar-menu-separator
                  slothbar-menu-shortcut slothbar-menu-indicator))
    (should (facep face)))
  (let ((inherit (face-attribute 'slothbar-popup :inherit)))
    (should (or (eq 'slothbar-bar inherit)
                (memq 'slothbar-bar
                      (if (listp inherit) inherit (list inherit)))))))

(ert-deftest slothbar-unit-popup-face-colors ()
  "Popup colors resolve `slothbar-popup' with bar color fallbacks."
  (let* ((fg (slothbar-color-from-name "#112233"))
         (bg (slothbar-color-from-name "#445566"))
         (style (slothbar-text-style-create :foreground fg :background bg)))
    (cl-letf (((symbol-function 'slothbar-color-face-style)
               (lambda (face &optional _frame)
                 (should (eq 'slothbar-popup face))
                 style)))
      (should (equal fg (slothbar-popup--foreground-color)))
      (should (equal bg (slothbar-popup--background-color)))))
  (let ((style (slothbar-text-style-create))
        (bar-fg (slothbar-color-from-name "#111111"))
        (bar-bg (slothbar-color-from-name "#222222")))
    (cl-letf (((symbol-function 'slothbar-color-face-style)
               (lambda (&rest _) style))
              ((symbol-function 'slothbar--foreground-color)
               (lambda (&optional _frame) bar-fg))
              ((symbol-function 'slothbar--background-color)
               (lambda (&optional _frame) bar-bg)))
      (should (equal bar-fg (slothbar-popup--foreground-color)))
      (should (equal bar-bg (slothbar-popup--background-color))))))

(defun slothbar-unit--menu-face-probe (explicit selected)
  "Render a test menu using EXPLICIT resolver and SELECTED row index.
Return a plist with :fg, :bg, :fills, :row-fills, and :texts."
  (let* ((fg (slothbar-color-from-plist
              '(:red #x1000 :green #x2000 :blue #x3000)))
         (bg (slothbar-color-from-plist
              '(:red #x4000 :green #x5000 :blue #x6000)))
         (enabled (slothbar-dbusmenu-item--make
                   :id 1 :label "Enabled" :visible t :enabled t))
         (disabled (slothbar-dbusmenu-item--make
                    :id 2 :label "Disabled" :visible t :enabled nil))
         (rows (list
                (slothbar-menu-row--make
                 :item enabled :label "Enabled" :type "item"
                 :y 0 :height 20 :indicator "✓" :indicator-x 4
                 :label-x 20 :shortcut "Ctrl+E" :shortcut-x 80)
                (slothbar-menu-row--make
                 :item disabled :label "Disabled" :type "item"
                 :y 20 :height 20 :label-x 20)
                (slothbar-menu-row--make
                 :label "" :type "separator" :y 40 :height 20)
                (slothbar-menu-row--make
                 :item enabled :label "Selected" :type "item"
                 :y 60 :height 20 :label-x 20)))
         (menu (slothbar-menu--make
                :rows rows :width 100 :height 80 :selected selected))
         (fills nil)
         (row-fills nil)
         (texts nil))
    (cl-letf (((symbol-function 'slothbar-popup--background-color)
               (lambda (&optional _frame) bg))
              ((symbol-function 'slothbar-popup--foreground-color)
               (lambda (&optional _frame) fg))
              ((symbol-function 'slothbar-popup--background-alpha)
               (lambda () 255))
              ((symbol-function 'slothbar-color-face-explicit-attribute)
               (lambda (face attribute &optional _frame _remapping)
                 (funcall explicit face attribute)))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (_frame _width _height color &optional _alpha)
                 (push color fills)))
              ((symbol-function 'slothbar-menu--fill-row)
               (lambda (_frame _width _x _y _row-width _height color
                              &optional _alpha)
                 (push color row-fills)))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height _x _y text color)
                 (push (cons text color) texts))))
      (slothbar-menu-render-frame menu))
    (list :fg fg :bg bg
          :fills (nreverse fills)
          :row-fills (nreverse row-fills)
          :texts (nreverse texts))))

(ert-deftest slothbar-unit-menu-face-fallbacks ()
  "Unspecified menu faces fall back to popup blends and foreground."
  (let* ((probe (slothbar-unit--menu-face-probe (lambda (&rest _) nil) 3))
         (fg (plist-get probe :fg))
         (bg (plist-get probe :bg))
         (texts (plist-get probe :texts)))
    (should (equal (list bg) (plist-get probe :fills)))
    (should (equal (list fg (slothbar-menu--mix-color fg bg 0.18))
                   (plist-get probe :row-fills)))
    (should (equal fg (cdr (assoc "Enabled" texts))))
    (should (equal (slothbar-menu--mix-color fg bg 0.55)
                   (cdr (assoc "Disabled" texts))))
    (should (equal fg (cdr (assoc "✓" texts))))
    (should (equal fg (cdr (assoc "Ctrl+E" texts))))
    (should (equal fg (cdr (assoc "Selected" texts))))))

(ert-deftest slothbar-unit-menu-face-overrides ()
  "Menu faces override popup and blend fallbacks when attributes are set."
  (let* ((selected-bg (slothbar-color-from-plist
                       '(:red #x3000 :green #x3100 :blue #x3200)))
         (selected-fg (slothbar-color-from-plist
                       '(:red #x4000 :green #x4100 :blue #x4200)))
         (disabled-fg (slothbar-color-from-plist
                       '(:red #x5000 :green #x5100 :blue #x5200)))
         (separator-fg (slothbar-color-from-plist
                        '(:red #x6000 :green #x6100 :blue #x6200)))
         (shortcut-fg (slothbar-color-from-plist
                       '(:red #x7000 :green #x7100 :blue #x7200)))
         (indicator-fg (slothbar-color-from-plist
                        '(:red #x8000 :green #x8100 :blue #x8200)))
         (explicit
          (lambda (face attribute)
            (pcase (list face attribute)
              (`(slothbar-menu-item-selected :background) selected-bg)
              (`(slothbar-menu-item-selected :foreground) selected-fg)
              (`(slothbar-menu-item-disabled :foreground) disabled-fg)
              (`(slothbar-menu-separator :foreground) separator-fg)
              (`(slothbar-menu-shortcut :foreground) shortcut-fg)
              (`(slothbar-menu-indicator :foreground) indicator-fg)
              (_ nil))))
         (probe (slothbar-unit--menu-face-probe explicit 3))
         (texts (plist-get probe :texts)))
    (should (equal (list separator-fg selected-bg)
                   (plist-get probe :row-fills)))
    (should (equal (plist-get probe :fg) (cdr (assoc "Enabled" texts))))
    (should (equal disabled-fg (cdr (assoc "Disabled" texts))))
    (should (equal shortcut-fg (cdr (assoc "Ctrl+E" texts))))
    (should (equal indicator-fg (cdr (assoc "✓" texts))))
    (should (equal selected-fg (cdr (assoc "Selected" texts))))))

(ert-deftest slothbar-unit-popup-redraw-active ()
  "Theme changes and popup redraws forward to active popup redraw hooks."
  (let* ((redrawn nil)
         (popup (slothbar-popup--make
                 :redraw-function (lambda () (push 'popup redrawn))))
         (slothbar-popup--active (list popup (slothbar-popup--make))))
    (slothbar-popup--redraw-active)
    (should (equal '(popup) redrawn))
    (let ((slothbar--bars nil)
          (slothbar--bar nil)
          (slothbar--enabled nil))
      (slothbar--on-theme-change nil))
    (should (equal '(popup popup) redrawn))))

(ert-deftest slothbar-unit-calendar-face-definitions ()
  "Calendar faces are defined for titles, headings, days, and separators."
  (dolist (face '(slothbar-calendar-title slothbar-calendar-weekday
                  slothbar-calendar-day slothbar-calendar-day-current
                  slothbar-calendar-day-muted slothbar-calendar-separator))
    (should (facep face))))

(defun slothbar-unit--calendar-face-probe (explicit view)
  "Render VIEW with EXPLICIT resolver.
Return a plist with :fill, :row-fills, and :texts."
  (let* ((fg (slothbar-color-from-plist
              '(:red #x1000 :green #x2000 :blue #x3000)))
         (bg (slothbar-color-from-plist
              '(:red #x4000 :green #x5000 :blue #x6000)))
         (fills nil)
         (row-fills nil)
         (texts nil))
    (cl-letf (((symbol-function 'slothbar-popup--background-color)
               (lambda (&optional _frame) bg))
              ((symbol-function 'slothbar-popup--foreground-color)
               (lambda (&optional _frame) fg))
              ((symbol-function 'slothbar-popup--background-alpha)
               (lambda () 255))
              ((symbol-function 'slothbar-color-face-explicit-attribute)
               (lambda (face attribute &optional _frame _remapping)
                 (funcall explicit face attribute)))
              ((symbol-function 'slothbar-menu--text-width)
               (lambda (text) (length (or text ""))))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (_frame _width _height color &optional _alpha)
                 (push color fills)))
              ((symbol-function 'slothbar-menu--fill-row)
               (lambda (_frame _width _x _y _row-width _height color
                              &optional _alpha)
                 (push color row-fills)))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height _x _y text color)
                 (push (cons text color) texts))))
      (slothbar-date--calendar-render view 200 200 20 20))
    (list :fg fg :bg bg
          :fills (nreverse fills)
          :row-fills (nreverse row-fills)
          :texts (nreverse texts))))

(defun slothbar-unit--calendar-test-view ()
  "Return a Gregorian test view with current-day and month boundaries."
  (slothbar-calendar--normalize-view
   '(:title "TITLE"
     :week-length 7
     :week-start 0
     :weekdays ["S" "M" "T" "W" "T" "F" "S"]
     :rows ((1 2 3 4 5 6 7)
            (8 9 10 11 12 13 14))
     :current-day 3
     :cell-months ((nil 12 12 12 12 12 12 12)
                   (nil 12 12 12 12 1 1 1)))))

(ert-deftest slothbar-unit-calendar-face-fallbacks ()
  "Unspecified calendar faces fall back to popup colors and blends."
  (let* ((probe (slothbar-unit--calendar-face-probe
                 (lambda (&rest _) nil)
                 (slothbar-unit--calendar-test-view)))
         (fg (plist-get probe :fg))
         (bg (plist-get probe :bg))
         (texts (plist-get probe :texts)))
    (should (equal (list bg) (plist-get probe :fills)))
    (dolist (fill (list (slothbar-menu--mix-color fg bg 0.10)
                        (slothbar-menu--mix-color fg bg 0.35)
                        (slothbar-menu--mix-color fg bg 0.18)))
      (should (member fill (plist-get probe :row-fills))))
    (should (equal fg (cdr (assoc "◀" texts))))
    (should (equal fg (cdr (assoc "TITLE" texts))))
    (should (equal fg (cdr (assoc "S" texts))))
    (should (equal fg (cdr (assoc "1" texts))))
    (should (equal fg (cdr (assoc "3" texts))))))

(ert-deftest slothbar-unit-calendar-face-overrides ()
  "Calendar faces override title, weekday, day, current, muted, and separators."
  (let* ((title-fg (slothbar-color-from-plist
                    '(:red #x1100 :green #x1200 :blue #x1300)))
         (weekday-fg (slothbar-color-from-plist
                      '(:red #x2100 :green #x2200 :blue #x2300)))
         (day-fg (slothbar-color-from-plist
                  '(:red #x3100 :green #x3200 :blue #x3300)))
         (current-fg (slothbar-color-from-plist
                      '(:red #x4100 :green #x4200 :blue #x4300)))
         (current-bg (slothbar-color-from-plist
                      '(:red #x5100 :green #x5200 :blue #x5300)))
         (muted-fg (slothbar-color-from-plist
                    '(:red #x6100 :green #x6200 :blue #x6300)))
         (muted-bg (slothbar-color-from-plist
                    '(:red #x7100 :green #x7200 :blue #x7300)))
         (separator-fg (slothbar-color-from-plist
                        '(:red #x8100 :green #x8200 :blue #x8300)))
         (explicit
          (lambda (face attribute)
            (pcase (list face attribute)
              (`(slothbar-calendar-title :foreground) title-fg)
              (`(slothbar-calendar-weekday :foreground) weekday-fg)
              (`(slothbar-calendar-day :foreground) day-fg)
              (`(slothbar-calendar-day-current :foreground) current-fg)
              (`(slothbar-calendar-day-current :background) current-bg)
              (`(slothbar-calendar-day-muted :foreground) muted-fg)
              (`(slothbar-calendar-day-muted :background) muted-bg)
              (`(slothbar-calendar-separator :foreground) separator-fg)
              (_ nil))))
         (probe (slothbar-unit--calendar-face-probe
                 explicit (slothbar-unit--calendar-test-view)))
         (texts (plist-get probe :texts)))
    (dolist (fill (list muted-bg current-bg separator-fg))
      (should (member fill (plist-get probe :row-fills))))
    (should (equal title-fg (cdr (assoc "◀" texts))))
    (should (equal title-fg (cdr (assoc "TITLE" texts))))
    (should (equal weekday-fg (cdr (assoc "S" texts))))
    (should (equal day-fg (cdr (assoc "1" texts))))
    (should (equal current-fg (cdr (assoc "3" texts)))))
  (let* ((abs (calendar-absolute-from-gregorian (quote (12 21 2012))))
         (view (slothbar-calendar-view 'mayan abs 0))
         (data (slothbar-calendar-view-mayan view))
         (muted-fg (slothbar-color-from-plist
                    '(:red #x9000 :green #x9100 :blue #x9200)))
         (current-fg (slothbar-color-from-plist
                      '(:red #xa000 :green #xa100 :blue #xa200)))
         (weekday-fg (slothbar-color-from-plist
                      '(:red #xb000 :green #xb100 :blue #xb200)))
         (title-fg (slothbar-color-from-plist
                    '(:red #xc000 :green #xc100 :blue #xc200)))
         (explicit
          (lambda (face attribute)
            (pcase (list face attribute)
              (`(slothbar-calendar-title :foreground) title-fg)
              (`(slothbar-calendar-weekday :foreground) weekday-fg)
              (`(slothbar-calendar-day :foreground) nil)
              (`(slothbar-calendar-day-current :foreground) current-fg)
              (`(slothbar-calendar-day-muted :foreground) muted-fg)
              (_ nil))))
         (probe (slothbar-unit--calendar-face-probe explicit view))
         (texts (plist-get probe :texts))
         (tz-current (nth (plist-get data :tzolkin-current)
                          (plist-get data :tzolkin)))
         (footer (format "Long Count %s" (plist-get data :long-count))))
    (should (equal weekday-fg (cdr (assoc "Tzolk'in" texts))))
    (should (equal weekday-fg (cdr (assoc "Haab'" texts))))
    (should (equal title-fg (cdr (assoc "◀" texts))))
    (should (equal muted-fg (cdr (assoc footer texts))))
    (should (equal current-fg (cdr (assoc tz-current texts))))))

(ert-deftest slothbar-unit-face-refresh-state ()
  "Face refreshes clear style chains and invalidate palettes and layouts."
  (slothbar-font--clear-style-chain-cache)
  (puthash '(fake-font-style) '("/cached-font")
           slothbar-font--style-chain-cache)
  (let* ((bar (slothbar-create :config '(:id "face-refresh")))
         (module (slothbar-module-create :name "face-refresh-module"))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--enabled nil))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module)
          (slothbar-style-palette-cache bar) :cached
          (slothbar-module-style-palette-cache module) :cached)
    (slothbar--refresh-face-state)
    (should (= 0 (hash-table-count slothbar-font--style-chain-cache)))
    (should-not (slothbar-style-palette-cache bar))
    (should-not (slothbar-module-style-palette-cache module))
    (should (slothbar-module-needs-refresh? module))))

(ert-deftest slothbar-unit-face-change-debounce ()
  "Face attribute changes coalesce into one scheduled idle refresh."
  (let ((slothbar--face-refresh-timer nil)
        (slothbar--relevant-face-cache :stale)
        (callbacks nil)
        (refreshes 0))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_seconds _repeat function)
                 (push function callbacks)
                 'fake-timer))
              ((symbol-function 'slothbar--refresh-face-state)
               (lambda () (cl-incf refreshes))))
      (slothbar--on-face-attribute-change
       'slothbar-bar nil :foreground "#ffffff")
      (should-not slothbar--relevant-face-cache)
      (slothbar--on-face-attribute-change
       'slothbar-bar nil :background "#000000")
      (should (= 1 (length callbacks)))
      (should (eq 'fake-timer slothbar--face-refresh-timer))
      (funcall (car callbacks))
      (should (= 1 refreshes))
      (should-not slothbar--face-refresh-timer))))

(ert-deftest slothbar-unit-face-map-watcher ()
  "Changing palette face mappings schedules a face refresh."
  (let ((scheduled 0))
    (cl-letf (((symbol-function 'slothbar--schedule-face-refresh)
               (lambda () (cl-incf scheduled))))
      (slothbar--watch-face-map 'slothbar-color-map-faces nil 'set nil)
      (should (= 1 scheduled))
      (slothbar--watch-face-map 'slothbar-color-map-faces nil 'let nil)
      (should (= 1 scheduled))
      (slothbar--watch-face-map 'slothbar-color-map-bg-faces nil
                                'set 'somewhere)
      (should (= 1 scheduled)))))

(ert-deftest slothbar-unit-cleanup-face-refresh-timer ()
  "Mode cleanup cancels a pending face refresh timer."
  (let ((slothbar--face-refresh-timer 'fake-timer)
        (cancelled nil))
    (cl-letf (((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer))))
      (slothbar--cleanup-mode-hooks))
    (should (eq 'fake-timer cancelled))
    (should-not slothbar--face-refresh-timer)))

(defface slothbar-unit-color-multi-face
  '((t :inherit (slothbar-unit-color-alt-face
                 slothbar-unit-color-parent-face)))
  "Multi-parent test face for slothbar color resolution."
  :group 'slothbar)

(defface slothbar-unit-empty-face
  '((t))
  "Empty test face for palette fallback resolution."
  :group 'slothbar)

(defface slothbar-unit-advice-face
  '((t :foreground "#123456"))
  "Face modified by direct face-change advice tests."
  :group 'slothbar)

(ert-deftest slothbar-unit-color-face-inheritance-fallback ()
  "Inheritance lists prefer earlier parents and style fallbacks merge."
  (should (equal (slothbar-color-from-name "#abcdef")
                 (slothbar-color-face-attribute
                  'slothbar-unit-color-multi-face :foreground)))
  (should (equal (slothbar-color-from-name "#654321")
                 (slothbar-color-face-attribute
                  'slothbar-unit-color-multi-face :background)))
  (let ((style (slothbar-color-resolve-style
                '(:face slothbar-unit-color-parent-face
                        :fallback slothbar-unit-style-parent-face))))
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar-text-style-foreground style)))
    (should (equal (slothbar-color-from-name "#445566")
                   (slothbar-text-style-background style)))
    (should (eq t (slothbar-text-style-underline style)))
    (should (equal "#ff0000" (slothbar-text-style-overline style)))
    (should (equal '(:color "#00ff00" :style wave)
                   (slothbar-text-style-strike-through style))))
  (should (equal (slothbar-color-from-name "#123456")
                 (slothbar-color-resolve
                  '(:face slothbar-unit-missing-face
                          :attribute :background
                          :fallback "#123456"))))
  (should-not (slothbar-color-face-attribute-value
               'slothbar-unit-missing-face :family))
  (should-not (slothbar-color-face-style 'slothbar-unit-missing-face)))

(ert-deftest slothbar-unit-palette-face-fallback ()
  "Palette faces fall back to legacy colors and background specs resolve."
  (let* ((explicit (slothbar-color-from-plist
                    '(:red #x1111 :green #x2222 :blue #x3333)))
         (slothbar-color-map-faces
          (vector nil 'slothbar-unit-empty-face "#112233" explicit))
         (map (slothbar-color--gen-color-map))
         (legacy (slothbar-color--legacy-color-map)))
    (should (equal (aref legacy 0) (aref map 0)))
    (should (equal (aref legacy 1) (aref map 1)))
    (should (equal (slothbar-color-from-name "#112233") (aref map 2)))
    (should (equal explicit (aref map 3))))
  (let* ((bg (slothbar-color-from-name "#445566"))
         (slothbar-color-map-bg-faces
          (vector nil 'slothbar-unit-style-parent-face "#abcdef" bg))
         (palette (slothbar-color-bg-style-palette)))
    (should-not (slothbar-text-style-background (aref palette 0)))
    (should (equal (slothbar-color-from-name "#654321")
                   (slothbar-text-style-background (aref palette 1))))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar-text-style-background (aref palette 2))))
    (should (equal bg (slothbar-text-style-background (aref palette 3))))))

(ert-deftest slothbar-unit-bar-module-face-defaults ()
  "Bar and module face defaults resolve their base faces and arguments."
  (let* ((bar (slothbar-create))
         (module (slothbar-module-create :name "default-face-module"))
         (seen nil))
    (should (eq 'slothbar-bar (slothbar--bar-face bar)))
    (should (eq 'slothbar-module (slothbar--module-face module)))
    (should-not (slothbar--bar-face-remapping bar))
    (should-not (slothbar--module-face-remapping module))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (face attribute &optional frame remapping)
                 (push (list face attribute frame remapping) seen)
                 nil)))
      (slothbar--bar-face-attribute bar :foreground)
      (slothbar--module-face-attribute module :background))
    (should (equal (nreverse seen)
                   '((slothbar-bar :foreground nil nil)
                     (slothbar-module :background nil nil))))))

(ert-deftest slothbar-unit-module-explicit-colors ()
  "Module color defaults and explicit color slots preserve their values."
  (let ((module (slothbar-module-create :name "explicit-colors")))
    (should (eq 'slothbar-module (slothbar-module-face module)))
    (should-not (slothbar-module-face-remapping module)))
  (let* ((bg (slothbar-color-from-name "#112233"))
         (fg (slothbar-color-from-name "#445566"))
         (colors (slothbar-module-rgb-create
                  :background-color bg :foreground-color fg)))
    (should (eq bg (slothbar-module-rgb-background-color colors)))
    (should (eq fg (slothbar-module-rgb-foreground-color colors)))))

(ert-deftest slothbar-unit-explicit-overrides-survive-theme-change ()
  "Theme changes preserve explicit bar/module faces, remappings, and colors."
  (let* ((bar (slothbar-create
               :config (list :id "explicit-faces"
                             :face 'slothbar-unit-color-parent-face
                             :face-remapping
                             '((slothbar-warning
                                . slothbar-unit-color-alt-face)))
               :face 'slothbar-unit-color-parent-face
               :face-remapping
               '((slothbar-warning . slothbar-unit-color-alt-face))))
         (module (slothbar-module-create
                  :name "explicit-face-module" :width 10
                  :face 'slothbar-unit-color-alt-face
                  :face-remapping
                  '((slothbar-critical
                     . slothbar-unit-color-parent-face))))
         (stored-bg (slothbar-color-from-name "#010203"))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--enabled nil)
         (slothbar-popup--active nil)
         (slothbar-color-map-fg (slothbar-color--gen-color-map)))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module)
          (slothbar-module-rgb-background-color
           (slothbar-module-colors module)) stored-bg)
    (slothbar-bar-palette bar)
    (slothbar-module-palette module)
    (slothbar--on-theme-change nil)
    (should (eq 'slothbar-unit-color-parent-face (slothbar-face bar)))
    (should (equal '((slothbar-warning . slothbar-unit-color-alt-face))
                   (slothbar-face-remapping bar)))
    (should (eq 'slothbar-unit-color-alt-face (slothbar-module-face module)))
    (should (equal '((slothbar-critical . slothbar-unit-color-parent-face))
                   (slothbar-module-face-remapping module)))
    (should (eq stored-bg
                (slothbar-module-rgb-background-color
                 (slothbar-module-colors module))))
    (should (equal (slothbar-color-from-name "#112233")
                   (slothbar--bar-face-attribute bar :foreground)))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (slothbar--module-face-attribute module :foreground)))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (aref (slothbar-bar-palette bar) 3)))
    (should (equal (slothbar-color-from-name "#abcdef")
                   (aref (slothbar-module-palette module) 3)))
    (should (equal (slothbar-color-from-name "#112233")
                   (aref (slothbar-module-palette module) 4))))
  (let ((slothbar-color-map-faces
         (vector 'slothbar-unit-color-parent-face))
        (slothbar-color-map-fg (slothbar-color--gen-color-map)))
    (slothbar--on-theme-change nil)
    (should (eq 'slothbar-unit-color-parent-face
                (aref slothbar-color-map-faces 0)))
    (should (equal (slothbar-color-from-name "#112233")
                   (aref slothbar-color-map-fg 0)))))

(ert-deftest slothbar-unit-face-backed-format-mapping ()
  "Format color codes use face-backed foreground and background palettes."
  (let* ((style-fg (slothbar-color-from-name "#abcdef"))
         (slothbar-color-map-faces
          (vector 'slothbar-unit-color-parent-face
                  'slothbar-unit-style-alt-face))
         (slothbar-color-map-bg-faces
          (vector 'slothbar-unit-style-parent-face))
         (layout (fontsloth-layout-create :current-pos 4))
         (calls nil))
    (let ((styles-palette (slothbar-color-style-palette))
          (bg-palette (slothbar-color-bg-style-palette)))
      (should (eq 'bold (slothbar-text-style-weight
                         (aref styles-palette 1))))
      (should (eq 'oblique (slothbar-text-style-slant
                            (aref styles-palette 1))))
      (should (equal style-fg
                     (slothbar-text-style-foreground
                      (aref styles-palette 1))))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-text-style-background
                      (aref bg-palette 0)))))
    (cl-letf (((symbol-function 'slothbar-font--style-chain)
               (lambda (fidx style)
                 (push (list fidx style) calls)
                 '("/fake/font")))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (&rest _) 10))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let ((slothbar-font-px-size (vector 10 10 10 10 10 10 10 10 10 10))
            (slothbar-font-px-delta (vector 0 0 0 0 0 0 0 0 0 0))
            (slothbar-font-y-delta (vector 0 0 0 0 0 0 0 0 0 0)))
        (slothbar-module--layout-format "^1a^0b" nil 0)
        (let ((calls (nreverse calls)))
          (should (equal (mapcar #'car calls) '(0 0)))
          (should (eq 'bold (slothbar-text-style-weight
                             (cadr (nth 0 calls)))))
          (should (eq 'oblique (slothbar-text-style-slant
                                (cadr (nth 0 calls)))))
          (should (equal style-fg
                         (slothbar-text-style-foreground
                          (cadr (nth 0 calls)))))
          (should (equal (slothbar-color-from-name "#112233")
                         (slothbar-text-style-foreground
                          (cadr (nth 1 calls))))))))
    (let* ((a (slothbar-unit--glyph ?a 0))
           (ops (slothbar-text-draw-ops (list '(:bg 0) a))))
      (should (= 1 (length ops)))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-draw-op-background (car ops)))))))

(ert-deftest slothbar-unit-face-frame-context ()
  "Face resolution and popup/bar colors honor a supplied frame."
  (let ((calls nil))
    (cl-letf (((symbol-function 'face-attribute)
               (lambda (face attribute &optional frame &rest _)
                 (push (list face attribute frame) calls)
                 (when (memq attribute '(:foreground :background))
                   (pcase (list frame attribute)
                     (`(frame-a :foreground) "#112233")
                     (`(frame-a :background) "#445566")
                     (`(frame-b :foreground) "#abcdef")
                     (`(frame-b :background) "#654321")
                     (_ nil))))))
      (let ((light (slothbar-color-face-style 'slothbar-bar 'frame-a))
            (dark (slothbar-color-face-style 'slothbar-bar 'frame-b)))
        (should (equal (slothbar-color-from-name "#112233")
                       (slothbar-text-style-foreground light)))
        (should (equal (slothbar-color-from-name "#445566")
                       (slothbar-text-style-background light)))
        (should (equal (slothbar-color-from-name "#abcdef")
                       (slothbar-text-style-foreground dark)))
        (should (equal (slothbar-color-from-name "#654321")
                       (slothbar-text-style-background dark))))
      (should (equal (slothbar-color-from-name "#112233")
                     (slothbar-color-face-attribute
                      'slothbar-bar :foreground 'frame-a)))
      (should (equal (slothbar-color-from-name "#654321")
                     (slothbar-color-face-attribute
                      'slothbar-bar :background 'frame-b)))
      (let ((palette-a (slothbar-color-palette nil 'frame-a))
            (palette-b (slothbar-color-palette nil 'frame-b)))
        (should (equal (slothbar-color-from-name "#112233")
                       (aref palette-a 0)))
        (should (equal (slothbar-color-from-name "#abcdef")
                       (aref palette-b 0))))
      (let ((bg-a (slothbar-color-bg-style-palette nil 'frame-a)))
        (should (equal (slothbar-color-from-name "#445566")
                       (slothbar-text-style-background (aref bg-a 0)))))
      (let ((bar (slothbar-create))
            (module (slothbar-module-create :name "frame-module")))
        (should (equal (slothbar-color-from-name "#112233")
                       (slothbar--bar-face-attribute
                        bar :foreground 'frame-a)))
        (should (equal (slothbar-color-from-name "#654321")
                       (slothbar--module-face-attribute
                        module :background 'frame-b)))
        (should (equal (slothbar-color-from-name "#654321")
                       (slothbar--background-color 'frame-b)))
        (should (equal (slothbar-color-from-name "#abcdef")
                       (slothbar--foreground-color 'frame-b))))
      (should (equal (slothbar-color-from-name "#445566")
                     (slothbar-popup--background-color 'frame-a)))
      (should (equal (slothbar-color-from-name "#abcdef")
                     (slothbar-popup--foreground-color 'frame-b)))
      (should (equal (slothbar-color-from-name "#445566")
                     (slothbar-color-find 0 nil 'frame-a)))
      (should (cl-some (lambda (call) (equal (caddr call) 'frame-a))
                       calls)))))

(defface unit-irrelevant-face
  '((t :foreground "#123456"))
  "Unrelated test face for face relevance filtering."
  :group 'slothbar)

(ert-deftest slothbar-unit-face-attribute-advice ()
  "Direct set-face-attribute changes schedule only relevant face refreshes."
  (let ((scheduled 0)
        (slothbar--relevant-face-cache nil)
        (slothbar--bars nil)
        (slothbar--bar nil))
    (advice-add 'set-face-attribute :after
                #'slothbar--on-face-attribute-change)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'slothbar--schedule-face-refresh)
                     (lambda () (cl-incf scheduled))))
            (set-face-attribute 'unit-irrelevant-face
                                nil :weight 'bold)
            (should (= 0 scheduled))
            (set-face-attribute 'slothbar-unit-advice-face
                                nil :weight 'bold)
            (should (= 1 scheduled))
            (set-face-attribute 'default nil :weight 'bold)
            (should (= 2 scheduled))))
      (advice-remove 'set-face-attribute
                     #'slothbar--on-face-attribute-change)
      (face-spec-set 'slothbar-unit-advice-face
                     '((t :foreground "#123456")))
      (face-spec-set 'unit-irrelevant-face
                     '((t :foreground "#123456")))
      (face-spec-reset-face 'default))))

(ert-deftest slothbar-unit-face-relevance-filter ()
  "Face relevance includes inherited, palette, and configured faces."
  (let ((slothbar--relevant-face-cache nil)
        (slothbar--bars nil)
        (slothbar--bar nil))
    (should (slothbar--relevant-face-p 'default))
    (should (slothbar--relevant-face-p 'slothbar-bar))
    (should (slothbar--relevant-face-p 'shadow))
    (should-not (slothbar--relevant-face-p 'mode-line))
    (should-not (slothbar--relevant-face-p 'unit-irrelevant-face)))
  (let* ((bar (slothbar-create
               :face 'italic
               :face-remapping '((slothbar-warning . bold))))
         (module (slothbar-module-create
                  :name "relevance-module" :face 'bold))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--relevant-face-cache nil))
    (setf (slothbar-module-bar module) bar
          (slothbar-module-list bar) (list module))
    (let ((slothbar--relevant-face-cache nil))
      (should (slothbar--relevant-face-p 'italic))
      (should (slothbar--relevant-face-p 'bold))
      (should-not (slothbar--relevant-face-p 'mode-line)))))

(ert-deftest slothbar-unit-color-luminance ()
  "Luminance uses straight RGB luma coefficients and ignores alpha."
  (should (= 0.0 (slothbar-color-luminance
                  (slothbar-color-rgb-create :red 0 :green 0 :blue 0))))
  (should (< (abs (- 1.0 (slothbar-color-luminance
                          (slothbar-color-rgb-create :red #xffff :green #xffff
                                                     :blue #xffff))))
             1e-9))
  (should (< (abs (- 0.299 (slothbar-color-luminance
                            (slothbar-color-rgb-create
                             :red #xffff :green 0 :blue 0))))
             1e-9))
  (should (< (abs (- 0.587 (slothbar-color-luminance
                            (slothbar-color-rgb-create
                             :red 0 :green #xffff :blue 0))))
             1e-9))
  (should (< (abs (- 0.114 (slothbar-color-luminance
                            (slothbar-color-rgb-create
                             :red 0 :green 0 :blue #xffff))))
             1e-9))
  (should (= (slothbar-color-luminance
              (slothbar-color-rgb-create
               :red #x8000 :green #x4000 :blue #x2000 :alpha 0))
             (slothbar-color-luminance
              (slothbar-color-rgb-create
               :red #x8000 :green #x4000 :blue #x2000 :alpha #xffff))))
  (should-not (slothbar-color-luminance nil)))

(ert-deftest slothbar-unit-icon-background-luminance ()
  "Icon theme mode follows background face luminance with fallbacks."
  (let* ((light-bg (slothbar-color-from-plist
                    '(:red #xffff :green #xffff :blue #xffff)))
         (dark-bg (slothbar-color-from-plist
                   '(:red 0 :green 0 :blue 0))))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (face attribute &optional _frame _remapping)
                 (and (eq face 'slothbar-bar)
                      (eq attribute :background)
                      light-bg)))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil)))
      (should (eq 'light (slothbar-icon--background-mode))))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (face attribute &optional _frame _remapping)
                 (and (eq face 'slothbar-bar)
                      (eq attribute :background)
                      dark-bg)))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil)))
      (should (eq 'dark (slothbar-icon--background-mode))))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter &rest _)
                 (pcase parameter
                   ('background-color "#ffffff")
                   (_ nil)))))
      (should (eq 'light (slothbar-icon--background-mode))))
    (cl-letf (((symbol-function 'slothbar-color-face-attribute)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-color-from-name)
               (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter)
               (lambda (_frame parameter &rest _)
                 (pcase parameter
                   ('background-mode 'light)
                   (_ nil)))))
      (should (eq 'light (slothbar-icon--background-mode))))
    (let* ((root (make-temp-file "slothbar-luminance-" t))
           (light (expand-file-name "light-theme" root))
           (dark (expand-file-name "dark-theme" root))
           (slothbar-icon-preferred-themes
            '((dark "dark-theme") (light "light-theme"))))
      (unwind-protect
          (progn
            (make-directory light)
            (make-directory dark)
            (cl-letf (((symbol-function 'slothbar-color-face-attribute)
                       (lambda (face attribute &optional _frame _remapping)
                         (and (eq face 'slothbar-bar)
                              (eq attribute :background)
                              dark-bg)))
                      ((symbol-function 'frame-parameter)
                       (lambda (&rest _) 'light)))
              (should
               (equal (mapcar #'file-name-base
                              (slothbar-icon--preferred-subdirs (list root)))
                      '("dark-theme")))))
        (delete-directory root t)))))

(ert-deftest slothbar-unit-color-parse-wildcard ()
  "Asterisk wildcards leave the omitted foreground or background state."
  (should (equal (slothbar-color-parse "^**") nil))
  (should (equal (slothbar-color-parse "^*") '((:bg :reset))))
  (should (equal (slothbar-color-parse "^*9") '((:bg 9))))
  (should (equal (slothbar-color-parse "^9*") '((:fg 9))))
  (should (equal (slothbar-color-parse-string "^1a^9*b^*4c^**d^*e")
                 '((:bg :reset) (:fg 1) "a" (:fg 9) "b"
                   (:bg 4) "c" "d" (:bg :reset) "e"))))

(ert-deftest slothbar-unit-layout-format-wildcard-colors ()
  "Wildcard color codes preserve the foreground style during layout."
  (let* ((style0 (slothbar-text-style-create :weight 'normal))
         (style9 (slothbar-text-style-create :slant 'italic))
         (palette (make-vector 10 nil))
         (layout (fontsloth-layout-create :current-pos 1))
         (calls nil))
    (aset palette 0 style0)
    (aset palette 9 style9)
    (cl-letf (((symbol-function 'slothbar-color-style-palette)
               (lambda (&optional _remapping _frame) palette))
              ((symbol-function 'slothbar-font--style-chain)
               (lambda (fidx style)
                 (push (list fidx style) calls)
                 '("/fake/font")))
              ((symbol-function 'slothbar-font--style-px)
               (lambda (&rest _) 10))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path)))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-scale-horizontal-line-metrics)
               (lambda (&rest _)
                 (fontsloth-line-metrics-create 10 -2 0)))
              ((symbol-function 'slothbar-font--vertical-offset)
               (lambda (&rest _) 0)))
      (let* ((slothbar-font-px-size (make-vector 10 10))
             (slothbar-font-px-delta (make-vector 10 0))
             (slothbar-font-y-delta (make-vector 10 0))
             (layouts (slothbar-module--layout-format "a^*9b^9*c" nil 0))
             (calls (nreverse calls)))
        (should (equal (mapcar #'car calls) '(0 0 0)))
        (should (eq style0 (cadr (nth 0 calls))))
        (should (eq style0 (cadr (nth 1 calls))))
        (should (eq style9 (cadr (nth 2 calls))))
        (should (member '(:bg 9) layouts))
        (should (member '(:fg 9) layouts))))))

(ert-deftest slothbar-unit-text-draw-ops-wildcard-colors ()
  "Wildcard color codes preserve the omitted draw-op color state."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (c (slothbar-unit--glyph ?c 12))
         (d (slothbar-unit--glyph ?d 18))
         (e (slothbar-unit--glyph ?e 24))
         (fg1 (slothbar-color-from-name "#101010"))
         (fg9 (slothbar-color-from-name "#202020"))
         (bg2 (slothbar-color-from-name "#303030"))
         (bg4 (slothbar-color-from-name "#404040"))
         (palette (make-vector 10 nil))
         (bg-palette (make-vector 10 nil))
         (glyphs (list a b c d e))
         (layout (cl-loop for item in
                          (slothbar-color-parse-string
                           "^12a^9*b^*4c^**d^*e")
                          if (stringp item) collect (pop glyphs)
                          else collect item))
         (ops nil))
    (aset palette 1 (slothbar-text-style-create :foreground fg1))
    (aset palette 9 (slothbar-text-style-create :foreground fg9))
    (aset bg-palette 2 (slothbar-text-style-create :background bg2))
    (aset bg-palette 4 (slothbar-text-style-create :background bg4))
    (setq ops (slothbar-text-draw-ops layout palette bg-palette))
    ;; ^** emits no command, so c and d share one draw-op run.
    (should (= 4 (length ops)))
    ;; a: ^12 sets fg 1 and bg 2.
    (should (equal fg1 (slothbar-draw-op-color (nth 0 ops))))
    (should (equal bg2 (slothbar-draw-op-background (nth 0 ops))))
    ;; b: ^9* changes only fg; bg 2 persists.
    (should (equal fg9 (slothbar-draw-op-color (nth 1 ops))))
    (should (equal bg2 (slothbar-draw-op-background (nth 1 ops))))
    ;; c and d: ^*4 changes only bg; fg 9 persists, ^** changes nothing.
    (should (equal fg9 (slothbar-draw-op-color (nth 2 ops))))
    (should (equal bg4 (slothbar-draw-op-background (nth 2 ops))))
    (should (= 2 (length (slothbar-draw-op-glyph-positions (nth 2 ops)))))
    ;; e: ^* resets bg and keeps fg 9.
    (should (equal fg9 (slothbar-draw-op-color (nth 3 ops))))
    (should-not (slothbar-draw-op-background (nth 3 ops)))))

(provide 'slothbar-unit-test)
;;; slothbar-unit-test.el ends here
