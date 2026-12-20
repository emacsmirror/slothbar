;;; slothbar-draw-op.el --- Backend-neutral draw operations  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.2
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

;; GNU Emacs is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; GNU Emacs is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Part of slothbar.
;;
;; A module's text layout is a sequence of glyph positions interleaved with
;; color commands.  This module turns that sequence into a list of
;; `slothbar-draw-op', each carrying the glyphs of one color run.  The result
;; is display-backend neutral; X-specific painting lives in
;; slothbar-render-xcb.el.

;;; Code:

(require 'cl-lib)
(require 'fontsloth-layout)

(require 'slothbar-color)
(require 'slothbar-module)

(cl-defstruct
    (slothbar-draw-rect
     (:constructor slothbar-draw-rect-create)
     (:copier nil))
  "An axis-aligned rectangle in module-local pixels."
  (x 0 :type 'number)
  (y 0 :type 'number)
  (width 0 :type 'number)
  (height 0 :type 'number))

(cl-defstruct
    (slothbar-draw-decoration
     (:constructor slothbar-draw-decoration-create)
     (:copier nil))
  "Geometry and appearance for one text decoration."
  (kind nil :type 'symbol)
  (rect nil :type 'slothbar-draw-rect)
  (color nil :type 'slothbar-color-rgb)
  (style nil)
  (position nil))

(cl-defstruct
    (slothbar-draw-op
     (:constructor slothbar-draw-op-create)
     (:copier nil))
  "A run of glyphs sharing one resolved text style.
STYLE is the resolved `slothbar-text-style' for the run, with effective
foreground/background and inverse-video state.  COLOR is the effective
glyph color and BACKGROUND the effective fill color after any
inverse-video swap.  GEOMETRY is a `slothbar-draw-rect' covering the run,
and DECORATIONS is a list of `slothbar-draw-decoration'."
  (glyph-positions nil :type 'list)
  (style nil)
  (color nil :type 'slothbar-color-rgb)
  (background nil :type 'slothbar-color-rgb)
  (inverse-video nil :type 'boolean)
  (geometry nil :type 'slothbar-draw-rect)
  (decorations nil :type 'list))

(defun slothbar-draw-op--palette-style (palette index)
  "Return a `slothbar-text-style' for INDEX from PALETTE.
PALETTE elements may be `slothbar-text-style' or `slothbar-color-rgb'
values.  When PALETTE is nil, use `slothbar-color-map-fg'."
  (let* ((entry (if palette
                    (and (>= index 0)
                         (< index (length palette))
                         (aref palette index))
                  (and (>= index 0)
                       (< index (length slothbar-color-map-fg))
                       (aref slothbar-color-map-fg index)))))
    (cond
     ((slothbar-text-style-p entry) entry)
     ((slothbar-color-rgb-p entry)
      (slothbar-text-style-create :foreground entry))
     ((null entry)
      (slothbar-text-style-create))
     (t
      (or (slothbar-color-resolve-style entry)
          (slothbar-text-style-create))))))

(defun slothbar-draw-op--effective-style (style foreground background inverse)
  "Return a copy of STYLE with effective text attributes.
FOREGROUND and BACKGROUND are the resolved run colors and INVERSE is the
effective `:inverse-video' state."
  (slothbar-text-style-create
   :foreground foreground
   :background background
   :family (slothbar-text-style-family style)
   :foundry (slothbar-text-style-foundry style)
   :weight (slothbar-text-style-weight style)
   :slant (slothbar-text-style-slant style)
   :width (slothbar-text-style-width style)
   :height (slothbar-text-style-height style)
   :underline (slothbar-text-style-underline style)
   :overline (slothbar-text-style-overline style)
   :strike-through (slothbar-text-style-strike-through style)
   :box (slothbar-text-style-box style)
   :inverse-video inverse))

(defun slothbar-draw-op--run-geometry (positions &optional segment)
  "Return a `slothbar-draw-rect' bounding POSITIONS.
Glyph Y values are negative baseline offsets.  When SEGMENT supplies row
metrics, use its row top and row height for the vertical extent.  Otherwise
fall back to the ink extent of POSITIONS.  The rectangle always covers the
horizontal advance of the run."
  (let ((left nil)
        (right nil)
        (top nil)
        (bottom nil))
    (dolist (pos positions)
      (let* ((x (or (fontsloth-layout-glyph-position-x pos) 0))
             (y (or (fontsloth-layout-glyph-position-y pos) 0))
             (width (or (fontsloth-layout-glyph-position-width pos) 0))
             (height (or (fontsloth-layout-glyph-position-height pos) 0))
             (advance (or (fontsloth-layout-glyph-position-advance pos) 0))
             (glyph-right (+ x (max width advance)))
             (glyph-top (- (- y) height))
             (glyph-bottom (- y)))
        (setq left (if left (min left x) x)
              right (if right (max right glyph-right) glyph-right)
              top (if top (min top glyph-top) glyph-top)
              bottom (if bottom (max bottom glyph-bottom) glyph-bottom))))
    (if (and segment
             (numberp (slothbar-layout-segment-row-top segment))
             (numberp (slothbar-layout-segment-row-height segment))
             (> (slothbar-layout-segment-row-height segment) 0))
        (slothbar-draw-rect-create
         :x (or left 0)
         :y (slothbar-layout-segment-row-top segment)
         :width (max 0 (- (or right 0) (or left 0)))
         :height (slothbar-layout-segment-row-height segment))
      (slothbar-draw-rect-create
       :x (or left 0)
       :y (or top 0)
       :width (max 0 (- (or right 0) (or left 0)))
       :height (max 0 (- (or bottom 0) (or top 0)))))))

(defun slothbar-draw-op--decoration-spec (value default-color)
  "Normalize decoration face attribute VALUE to a plist or nil.
DEFAULT-COLOR is used when VALUE is t or omits a color.  Return a plist
with `:color' and optional `:style' and `:position' entries."
  (cond
   ((null value) nil)
   ((eq value t) (list :color default-color))
   ((stringp value)
    (when-let* ((color (slothbar-color-from-name value)))
      (list :color color)))
   ((listp value)
    (let* ((color-value (plist-get value :color))
           (color (cond
                   ((null color-value) default-color)
                   ((slothbar-color-rgb-p color-value) color-value)
                   ((stringp color-value)
                    (or (slothbar-color-from-name color-value)
                        default-color))
                   (t default-color))))
      (list :color color
            :style (plist-get value :style)
            :position (plist-get value :position))))
   (t (list :color default-color))))

(defun slothbar-draw-op--decorations (style geometry default-color)
  "Return decoration operations for STYLE laid out in GEOMETRY.
DEFAULT-COLOR is used for decorations whose face value is t."
  (let* ((x (slothbar-draw-rect-x geometry))
         (y (slothbar-draw-rect-y geometry))
         (width (slothbar-draw-rect-width geometry))
         (height (slothbar-draw-rect-height geometry))
         (thickness (max 1 (round (/ (max 1 height) 12.0))))
         (strike-y (+ y (max 0 (floor (- height thickness) 2))))
         (entries (list
                   (list 'underline (slothbar-text-style-underline style)
                         (- (+ y height) thickness))
                   (list 'overline (slothbar-text-style-overline style) y)
                   (list 'strike-through
                         (slothbar-text-style-strike-through style)
                         strike-y)))
         (decorations nil))
    (when (> width 0)
      (dolist (entry entries)
        (let ((spec (slothbar-draw-op--decoration-spec
                     (nth 1 entry) default-color)))
          (when spec
            (push (slothbar-draw-decoration-create
                   :kind (nth 0 entry)
                   :rect (slothbar-draw-rect-create
                          :x x :y (nth 2 entry)
                          :width width :height thickness)
                   :color (plist-get spec :color)
                   :style (plist-get spec :style)
                   :position (plist-get spec :position))
                  decorations)))))
    (nreverse decorations)))

(defun slothbar-text-draw-ops
    (text-layout &optional palette bg-palette base-background)
  "Return a list of `slothbar-draw-op' for TEXT-LAYOUT.

TEXT-LAYOUT is a module's text layout: a list of
`fontsloth-layout-glyph-position' objects interspersed with
`slothbar-layout-segment' records and the color commands :push, :pop,
:fg, :bg, :bright, and :reverse.  PALETTE is an optional resolved style
palette vector overriding the foreground colors.  BG-PALETTE is an
optional background style palette vector overriding
`slothbar-color-map-bg-faces'.  BASE-BACKGROUND is the underlying
background color used when inverse video fills a run."
  (let ((ops nil)
        (next nil)
        (segment nil)
        (fgidx 0)
        (bright nil)
        (bgidx nil)
        (reverse :default)
        (stack nil)
        (default-background
         (slothbar-color-face-attribute 'default :background)))
    (cl-labels
        ((effective-bg-style ()
           (when bgidx
             (let ((palette (or bg-palette
                                (slothbar-color-bg-style-palette))))
               (and (>= bgidx 0)
                    (< bgidx (length palette))
                    (aref palette bgidx)))))
         (flush ()
           (when next
             (let* ((positions (nreverse next))
                    (base-style (slothbar-draw-op--palette-style
                                 palette fgidx))
                    (foreground (slothbar-text-style-foreground base-style))
                    (foreground (if (and bright foreground)
                                    (slothbar-color-brighten foreground)
                                  foreground))
                    (bg-style (effective-bg-style))
                    (style-background
                     (slothbar-text-style-background base-style))
                    (run-background
                     (if bgidx
                         (and bg-style
                              (slothbar-text-style-background bg-style))
                       (and style-background
                            (not (equal style-background
                                        default-background))
                            style-background)))
                    (style-inverse
                     (and (slothbar-text-style-inverse-video base-style) t))
                    (inverse (if (eq reverse :default)
                                 style-inverse
                               (and reverse t)))
                    (base-bg (or run-background
                                 base-background
                                 (slothbar-color-find 0 nil)))
                    (paint-color (if inverse base-bg foreground))
                    (paint-background (if inverse foreground run-background))
                    (style (slothbar-draw-op--effective-style
                             base-style foreground run-background inverse))
                    (geometry (slothbar-draw-op--run-geometry positions
                                                              segment)))
               (push (slothbar-draw-op-create
                      :glyph-positions positions
                      :style style
                      :color paint-color
                      :background paint-background
                      :inverse-video inverse
                      :geometry geometry
                      :decorations (slothbar-draw-op--decorations
                                    style geometry paint-color))
                     ops))
             (setq next nil))))
      (dolist (pos text-layout)
        (cond
         ((fontsloth-layout-glyph-position-p pos)
          (push pos next))
         ((slothbar-layout-segment-p pos)
          (flush)
          (setq segment pos))
         ((consp pos)
          (pcase (car pos)
            (:push (push (list fgidx bright bgidx reverse) stack))
            (:pop (flush)
                  (when stack
                    (pcase-let ((`(,fidx ,b ,bg ,rev) (pop stack)))
                      (setq fgidx fidx
                            bright b
                            bgidx bg
                            reverse rev))))
            (:fg (flush)
                 (let ((idx (cadr pos)))
                   (setq fgidx (if (eq idx :reset) 0 idx))))
            (:bg (flush)
                 (let ((idx (cadr pos)))
                   (setq bgidx (if (or (null idx) (eq idx :reset))
                                   nil
                                 idx))))
            (:bright (flush)
                     (setq bright (and (cadr pos) t)))
            (:reverse (flush)
                      (let ((value (cadr pos)))
                        (setq reverse (cond
                                       ((eq value :reset) :default)
                                       (value t)
                                       (t nil)))))))))
      (flush))
    (nreverse ops)))

(provide 'slothbar-draw-op)
;;; slothbar-draw-op.el ends here
