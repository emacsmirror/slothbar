;;; slothbar-module-.el --- Slothbar module lifecycle and display fns  -*- lexical-binding: t -*-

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

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Part of slothbar.

;; This provides a base implementation for slothbar modules to manage display
;; refresh and lifecycle.

;;; Code:

(require 'cl-lib)
(require 'cl-generic)
(require 'fontsloth-layout)
(require 'pcase)

(require 'slothbar-backend)
(require 'slothbar-color)
(require 'slothbar-font)
(require 'slothbar-log)
(require 'slothbar-module)
(require 'slothbar-util)

(cl-defmethod slothbar-module-init ((m slothbar-module))
  "Initialize module M.
This default primary method gives M a cache and asks the active display
backend for the pixel resources it needs to draw."
  (slothbar--log-debug* "slothbar-module-init %s" (slothbar-module-name m))
  (setf (slothbar-module-cache m) (make-hash-table :test 'equal))
  (let ((backend (slothbar-module--backend m)))
    (setf (slothbar-module-backend m) backend)
    (when backend
      (slothbar-backend-add-module backend m))))

(defun slothbar-module--layout-y (font px y-offset)
  "Return the fontsloth layout Y offset for FONT at PX and Y-OFFSET."
  (+ (or y-offset 0)
     (slothbar-font--vertical-offset font px)))

(defun slothbar-module--layout-segment (font px y-offset)
  "Return a `slothbar-layout-segment' for FONT at PX and Y-OFFSET.
The row top and height are derived from the scaled font line metrics,
the layout Y offset, and `slothbar-line-padding'."
  (let* ((line-metrics (fontsloth-scale-horizontal-line-metrics font px))
         (layout-y (slothbar-module--layout-y font px y-offset))
         (padding (slothbar-font--line-padding-pixels))
         (above (car padding))
         (below (cdr padding))
         (base-height (fontsloth-line-metrics-new-line-size line-metrics))
         (row-height (max 1.0 (+ base-height above below))))
    (slothbar-layout-segment-create
     :font font
     :px px
     :line-metrics line-metrics
     :row-top (- (- layout-y) above)
     :row-height row-height)))

(defun slothbar-module--create-layout (text font fidx px x)
  "Create a `fontsloth-layout' for TEXT, FONT, at size PX and offset x.
FIDX is the index into `slothbar-color-map-fg'."
  (let* ((l (fontsloth-layout-create))
         (y-offset (aref slothbar-font-y-delta fidx)))
    (fontsloth-layout-reset
     l (fontsloth-layout-settings-create
        :x x
        :y (slothbar-module--layout-y font px y-offset)))
    (fontsloth-layout-append
     l `(,font) (fontsloth-layout-text-style-create
                 :text text :px px :font-index 0
                 ;; placing the font object directly in user-data would make
                 ;; pretty-printing slothbar-modules too costly
                 :user-data fidx))
    (fontsloth-layout-finalize l)
    l))

(defun slothbar-module--create-layout-from-fonts
    (text primary font-paths px x &optional user-data y-offset)
  "Create a `fontsloth-layout' for TEXT using PRIMARY at PX and offset X.
FONT-PATHS is the font chain; its first element should match PRIMARY
and later elements are per-character fallbacks.  Entries may be font
objects or font specs loaded lazily by `fontsloth-layout-append'.
USER-DATA defaults to t and Y-OFFSET to zero."
  (when-let* ((font-paths (delq nil font-paths))
              (primary primary))
    (let ((layout (fontsloth-layout-create))
          (fonts (cons primary (cdr font-paths))))
      (fontsloth-layout-reset
       layout
       (fontsloth-layout-settings-create
        :x x
        :y (slothbar-module--layout-y primary px y-offset)))
      (fontsloth-layout-append
       layout fonts
       (fontsloth-layout-text-style-create
        :text text
        :px px
        :font-index 0
        :fallback-font-indices
        (number-sequence 1 (1- (length fonts)))
        :user-data (or user-data t)))
      (fontsloth-layout-finalize layout)
      layout)))

(defun slothbar-module--single-line (text)
  "Return TEXT with control characters replaced by spaces.
Module layouts are single-line.  Embedded line breaks would otherwise
create multiline layouts whose reported width does not cover all glyphs."
  (replace-regexp-in-string "[[:cntrl:]]+" " " text))

(defun slothbar-module--layout-format (format spec lpad &optional module)
  "Collect all `fontsloth-layout's necessary to render FORMAT.
SPEC is a `format-spec' spec for the parts of FORMAT that are not color
codes.  LPAD is the module left padding.  MODULE optionally supplies the
style palette context for face font attributes.  Each text segment is
preceded by a `slothbar-layout-segment' recording its font, pixel size,
scaled line metrics, row top, and row height."
  (let ((styles (if module
                    (slothbar-module-style-palette module)
                  (slothbar-color-style-palette))))
    (cl-loop for part in (slothbar-color-parse-string format)
             with fidx = 0 with fgidx = 0 with state-stack = nil with ls = nil
             for prev-x = lpad
             then (if ls (max prev-x (fontsloth-layout-current-pos (car ls)))
                    prev-x) append
             (if (stringp part)
                 (let* ((style (and (>= fgidx 0)
                                    (< fgidx (length styles))
                                    (aref styles fgidx)))
                        (font-paths (slothbar-font--style-chain fidx style)))
                   (if font-paths
                       (let* ((txt (slothbar-module--single-line
                                    (format-spec part spec 'ignore)))
                              (primary (fontsloth-load-font (car font-paths)))
                              (px (slothbar-font--style-px fidx style))
                              (y-offset (aref slothbar-font-y-delta fidx))
                              (l (slothbar-module--create-layout-from-fonts
                                  txt primary font-paths px prev-x
                                  font-paths y-offset)))
                         (when l (push l ls))
                         (if (and l primary)
                             (list (slothbar-module--layout-segment
                                    primary px y-offset)
                                   l)
                           (list l)))
                     (let ((empty-layout (fontsloth-layout-create
                                          :current-pos (1+ prev-x))))
                       (push empty-layout ls) (list empty-layout))))
               (cl-case (car part)
                 (:push (push (list fidx fgidx) state-stack) (list part))
                 (:pop (when state-stack
                         (let ((state (pop state-stack)))
                           (setq fidx (car state)
                                 fgidx (cadr state))))
                       (list part))
                 (:font (setq fidx (cadr part)) (list part))
                 (:fg (let ((idx (cadr part)))
                        (setq fgidx (if (eq idx :reset) 0 idx)))
                      (list part))
                 (t (list part)))))))

(defsubst slothbar-module--collect-layout-output (layouts)
  "Collect all layout output from LAYOUTS interspersed with any color codes.
Segment metadata records in LAYOUTS are preserved in the output list."
  (let ((current-pos))
    `(,(cl-loop for l in layouts
                if (fontsloth-layout-p l)
                nconc (progn
                        (setq current-pos (fontsloth-layout-current-pos l))
                        (fontsloth-layout-output l))
                else collect l)
      ,current-pos)))

(defun slothbar-module--extent-regions (layout)
  "Return marked extents from LAYOUT as (TAG START END) lists.
START and END are the minimum and maximum glyph x coordinates."
  (let ((tag nil)
        (start nil)
        (end nil)
        (regions nil))
    (dolist (item layout)
      (cond
       ((and (consp item) (eq (car item) :mark-extent))
        (setq tag (cadr item)
              start nil
              end nil))
       ((and (consp item) (eq (car item) :end-extent))
        (when (and tag start end)
          (push (list tag start end) regions))
        (setq tag nil))
       ((fontsloth-layout-glyph-position-p item)
        (when tag
          (let ((left (fontsloth-layout-glyph-position-x item))
                (right (+ (fontsloth-layout-glyph-position-x item)
                          (fontsloth-layout-glyph-position-width item))))
            (setq start (if start (min start left) left)
                  end (if end (max end right) right)))))))
    (nreverse regions)))

(cl-defmethod slothbar-module-layout ((m slothbar-module))
  "Give module M a layout.
This default primary method uses a result from fontsloth-layout to set
`slothbar-module-text-layout' and updates the module width accordingly."
  (pcase-let* (((cl-struct
                 slothbar-module format format-fn (format-spec spec) lpad) m)
               (format (if format-fn (funcall format-fn m) format))
               (layouts (slothbar-module--layout-format format spec lpad m)))
    (cl-multiple-value-bind (output current-pos)
        (slothbar-module--collect-layout-output layouts)
      ;; (message "text layout width is %s" current-pos)
      (setf (slothbar-module-width m)
            (+ (slothbar-module-rpad m) (round current-pos))
            (slothbar-module-text-layout m)
            output))))

(cl-defmethod slothbar-module-init :before ((m slothbar-module))
  "Before init update module M's layout."
  ;; (message "super init before")
  (slothbar-module-layout m))

(declare-function cl-type-of "ext:data.c" (object) t)

(defun slothbar-module--update-status-safe (m)
  "Update M, reporting failures instead of signaling from a timer."
  (condition-case err
      (slothbar-module-update-status m)
    (error
     (if (fboundp 'slothbar--report-module-failure)
         (slothbar--report-module-failure m "update" err)
       (slothbar--log-error "Slothbar module %s update failed: %S"
                            (slothbar-module-name m) err)))))

(cl-defmethod slothbar-module-init :after ((m slothbar-module))
  "After init start module M's update timer and draw its text."
  (when (cl-find-method #'slothbar-module-update-status '() `(,(cl-type-of m)))
    (unless (slothbar-module-update-timer m)
      (setf (slothbar-module-update-timer m)
            (run-at-time nil 10 #'slothbar-module--update-status-safe m))))
  (when (slothbar-module-format m)
    (when-let* ((backend (slothbar-module--backend m)))
      (slothbar-backend-draw-module backend m)))
  (setf (slothbar-module-initialized m) t))

(cl-defmethod slothbar-module-refresh :before ((m slothbar-module))
  "Lay out module M when it needs a refresh."
  (when (slothbar-module-needs-refresh? m)
    (slothbar-module-layout m)))

(cl-defmethod slothbar-module-refresh ((m slothbar-module))
  "Refresh module M.
This default primary method redraws M through the display backend."
  (when (slothbar-module-needs-refresh? m)
    (when-let* ((backend (slothbar-module--backend m)))
      (slothbar-backend-draw-module backend m))))

(cl-defmethod slothbar-module-refresh :after ((m slothbar-module))
  "After refresh update M's needs-refresh?."
  (setf (slothbar-module-needs-refresh? m) nil))

(cl-defmethod slothbar-module-reposition ((m slothbar-module) x y)
  "Tell module M about its layout X and Y."
  (ignore m) (ignore x) (ignore y))

(cl-defmethod slothbar-module-exit :before ((m slothbar-module))
  "Cancel the update timer."
  (when (slothbar-module-update-timer m)
    (cancel-timer (slothbar-module-update-timer m)))
  (setf (slothbar-module-update-timer m) nil
        (slothbar-module-initialized m) nil))

(cl-defmethod slothbar-module-exit ((m slothbar-module))
  "Tear down module M."
  (slothbar--log-debug* "slothbar-module-exit %s" (slothbar-module-name m))
  (when-let* ((backend (slothbar-module--backend m)))
    (slothbar-backend-remove-module backend m))
  (setf (slothbar-module-backend m) nil
        (slothbar-module-cache m) nil
        (slothbar-module-text m) nil))

(defvar slothbar--bars)

(defsubst slothbar-module--find-by-name (module-name)
  "Find all instances of modules with names equivalent to MODULE-NAME.

Search every active bar, not just the legacy global module list."
  (let ((modules (if (bound-and-true-p slothbar--bars)
                     (cl-loop for bar in slothbar--bars
                              append (slothbar-module-list bar))
                   slothbar--modules)))
    (cl-remove-if-not
     (lambda (m)
       (equal module-name
              (when (slothbar-module-p m)
                (slothbar-module-name m))))
     modules)))

(defun slothbar-module--find-visible-by-name (name)
  "Find a module by NAME on the output containing `selected-frame'."
  (let* ((modules (slothbar-module--find-by-name name))
         (frame (selected-frame))
         (match
          (cl-find-if
           (lambda (m)
             (let* ((bar (slothbar-module-bar m))
                    (backend (and bar (slothbar-display-backend bar)))
                    (output (and bar (slothbar-output bar))))
               (and backend output
                    (slothbar--frame-visible-on-output-p
                     frame
                     (slothbar-backend-output-name backend output)))))
           modules)))
    ;; Bars without a named output (legacy/X) still have a usable instance.
    (or match (car modules))))

(defun slothbar-module--refresh-all-by-name (module-name)
  "Refresh all instances of modules with names equivalent to MODULE-NAME.

This is intended for refreshing modules on user actions known to change
status."
  (when (slothbar-enabled-p)
    (let ((ms (slothbar-module--find-by-name module-name)))
      (dolist (m ms)
        (slothbar-module--update-status-safe m))
      (slothbar-refresh-modules))))

(provide 'slothbar-module-)

;;; slothbar-module-.el ends here
