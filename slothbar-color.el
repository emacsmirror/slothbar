;;; slothbar-color.el --- Support color code formats similar to stumpwm's -*- lexical-binding: t -*-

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

;; Support color codes in format strings like those in stumpwm.

;;; Code:

(require 'cl-lib)
(require 'pcase)
(require 's)
(require 'seq)

(require 'slothbar-util)
(require 'slothbar-log)

;;; faces

(defface slothbar-default
  '((t :inherit default))
  "Base face for slothbar text and surfaces."
  :group 'slothbar)

(defface slothbar-bar
  '((t :inherit slothbar-default))
  "Face for the slothbar bar background and base foreground."
  :group 'slothbar)

(defface slothbar-module
  '((t :inherit slothbar-default))
  "Default face for slothbar module text and backgrounds."
  :group 'slothbar)

(defface slothbar-fg
  '((t :inherit slothbar-default))
  "Default foreground face for the slothbar palette."
  :group 'slothbar)

(defface slothbar-notice
  '((t :inherit (font-lock-doc-face default)))
  "Face for notice text in the slothbar palette."
  :group 'slothbar)

(defface slothbar-diminish
  '((t :inherit (shadow default)))
  "Face for diminished text in the slothbar palette."
  :group 'slothbar)

(defface slothbar-warning
  '((t :inherit (warning font-lock-warning-face default)))
  "Face for warning text in the slothbar palette."
  :group 'slothbar)

(defface slothbar-critical
  '((t :inherit (error default)))
  "Face for critical text in the slothbar palette."
  :group 'slothbar)

(defface slothbar-blueish
  '((((background light)) :foreground "#265fbf")
    (((background dark)) :foreground "#82aaff"))
  "Face for the blueish slothbar palette color."
  :group 'slothbar)

(defface slothbar-amaranthish
  '((((background light)) :foreground "#e52b50")
    (((background dark)) :foreground "#c792ea"))
  "Face for the amaranthish slothbar palette color."
  :group 'slothbar)

(defface slothbar-pinkish
  '((((background light)) :foreground "#ff6eb4")
    (((background dark)) :foreground "#ff6eb4"))
  "Face for the pinkish slothbar palette color."
  :group 'slothbar)

(defface slothbar-orangeish
  '((((background light)) :foreground "#b21f00")
    (((background dark)) :foreground "#f78c6c"))
  "Face for the orangeish slothbar palette color."
  :group 'slothbar)

(defface slothbar-link
  '((t :inherit (link default)))
  "Face for link text in the slothbar palette."
  :group 'slothbar)

(defface slothbar-bg
  '((t :inherit slothbar-default))
  "Default background face for the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-cursor
  '((t :inherit (cursor slothbar-default)))
  "Face for cursor backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-ffap
  '((t :inherit (ffap slothbar-default)))
  "Face for ffap backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-highlight
  '((t :inherit (highlight slothbar-default)))
  "Face for highlight backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-region
  '((t :inherit (region slothbar-default)))
  "Face for region backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-blueish
  '((((background dark)) :background "#265fbf")
    (((background light)) :background "#82aaff"))
  "Face for blueish backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-amaranthish
  '((((background dark)) :background "#e52b50")
    (((background light)) :background "#c792ea"))
  "Face for amaranthish backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-pinkish
  '((((background dark)) :background "#ff6eb4")
    (((background light)) :background "#ff6eb4"))
  "Face for pinkish backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-orangeish
  '((((background dark)) :background "#b21f00")
    (((background light)) :background "#f78c6c"))
  "Face for orangeish backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-bg-tooltip
  '((t :inherit (tooltip slothbar-default)))
  "Face for tooltip backgrounds in the slothbar background palette."
  :group 'slothbar)

(defface slothbar-popup
  '((t :inherit slothbar-bar))
  "Base face for slothbar popups, menus, and calendars.
The face foreground colors popup text and the background fills popup
surfaces unless a more specific popup face overrides it."
  :group 'slothbar)

(defface slothbar-menu-item-selected
  '((t))
  "Face for the selected row in a slothbar menu.
An explicit `:background' fills the selected row.  An explicit `:foreground'
overrides the row's text color.  Unspecified attributes fall back to the
default selected-row blend."
  :group 'slothbar)

(defface slothbar-menu-item-disabled
  '((t))
  "Face for disabled items in a slothbar menu.
An explicit `:foreground' overrides the disabled item text color.  When
unspecified, a blend of the popup foreground and background is used."
  :group 'slothbar)

(defface slothbar-menu-separator
  '((t))
  "Face for separators in a slothbar menu.
An explicit `:foreground' colors the separator line.  Otherwise the popup
foreground color is used."
  :group 'slothbar)

(defface slothbar-menu-shortcut
  '((t))
  "Face for shortcut labels in a slothbar menu.
An explicit `:foreground' overrides the shortcut text color."
  :group 'slothbar)

(defface slothbar-menu-indicator
  '((t))
  "Face for check and radio indicators in a slothbar menu.
An explicit `:foreground' overrides the indicator text color."
  :group 'slothbar)

(defface slothbar-calendar-title
  '((t))
  "Face for calendar popup titles and navigation arrows.
An explicit `:foreground' overrides the title text color."
  :group 'slothbar)

(defface slothbar-calendar-weekday
  '((t))
  "Face for calendar weekday labels and section headings.
An explicit `:foreground' overrides the heading text color."
  :group 'slothbar)

(defface slothbar-calendar-day
  '((t))
  "Face for calendar day labels.
An explicit `:foreground' overrides the day text color."
  :group 'slothbar)

(defface slothbar-calendar-day-current
  '((t))
  "Face for the current day in a calendar.
An explicit `:background' fills the current day cell.  An explicit
`:foreground' overrides its text color."
  :group 'slothbar)

(defface slothbar-calendar-day-muted
  '((t))
  "Face for muted calendar text and other-month cell backgrounds.
An explicit `:foreground' overrides muted text such as Mayan non-current
entries and footers.  An explicit `:background' fills other-month cells."
  :group 'slothbar)

(defface slothbar-calendar-separator
  '((t))
  "Face for calendar month separator lines.
An explicit `:foreground' colors the separator line."
  :group 'slothbar)

;;; colors

(cl-defstruct
    (slothbar-color-rgb
     (:constructor slothbar-color-rgb-create
                   (&key red green blue (alpha #xffff)))
     (:copier nil))
  "A backend-neutral color with 16-bit channels.
RED, GREEN, BLUE, and ALPHA are integers in the range 0-65535."
  (red 0 :type 'number)
  (green 0 :type 'number)
  (blue 0 :type 'number)
  (alpha #xffff :type 'number))

(cl-defmethod cl-print-object ((color slothbar-color-rgb) stream)
  "Print COLOR compactly to STREAM for use in Help and `cl-prin1'."
  (princ (format "#<slothbar-color #%04x%04x%04x%04x>"
                 (slothbar-color-rgb-red color)
                 (slothbar-color-rgb-green color)
                 (slothbar-color-rgb-blue color)
                 (slothbar-color-rgb-alpha color))
         stream))

(defcustom slothbar-color-bright-factor 1.25
  "Factor used by ^B to brighten a foreground color."
  :type 'float
  :group 'slothbar)

(defun slothbar-color-brighten (color &optional factor)
  "Return COLOR brightened by FACTOR, clamping channels at full scale."
  (when color
    (let ((factor (or factor slothbar-color-bright-factor)))
      (slothbar-color-rgb-create
       :red (min #xffff (round (* (slothbar-color-rgb-red color) factor)))
       :green (min #xffff (round (* (slothbar-color-rgb-green color) factor)))
       :blue (min #xffff (round (* (slothbar-color-rgb-blue color) factor)))
       :alpha (slothbar-color-rgb-alpha color)))))

(defun slothbar-color-luminance (color)
  "Return COLOR's relative luminance in the range 0.0 to 1.0.
Uses weighted luma coefficients (0.299 red, 0.587 green, and 0.114 blue)
on the straight 16-bit RGB channels and ignores alpha."
  (when color
    (/ (+ (* 0.299 (slothbar-color-rgb-red color))
          (* 0.587 (slothbar-color-rgb-green color))
          (* 0.114 (slothbar-color-rgb-blue color)))
       65535.0)))

(defun slothbar-color-from-plist (plist)
  "Return a `slothbar-color-rgb' from PLIST.

PLIST uses :red, :green, :blue, and optional :alpha keys, as in the
`slothbar-color-*' defcustoms."
  (slothbar-color-rgb-create
   :red (or (plist-get plist :red) 0)
   :green (or (plist-get plist :green) 0)
   :blue (or (plist-get plist :blue) 0)
   :alpha (or (plist-get plist :alpha) #xffff)))

(defun slothbar-color-from-name (name)
  "Return a `slothbar-color-rgb' for the color named NAME.
Return nil when NAME is nil or not a known color.  The alpha channel is
opaque."
  (when (stringp name)
    (let ((values (color-values name)))
      (when values
        (slothbar-color-rgb-create
         :red (nth 0 values)
         :green (nth 1 values)
         :blue (nth 2 values))))))

(defconst slothbar-color--attribute-unspecified
  'slothbar-color--attribute-unspecified
  "Sentinel returned when a face attribute is unspecified.")

(defconst slothbar-color--nil-specified-attributes
  '(:underline :overline :strike-through :box :inverse-video)
  "Face attributes for which an explicit nil overrides inherited values.")

(defun slothbar-color--face-attribute-specified-p (value &optional allow-nil)
  "Return non-nil when face attribute VALUE is absolute and specified.
When ALLOW-NIL is non-nil, nil counts as a specified value, as it does for
boolean face attributes such as `:inverse-video' and `:underline'."
  (and (not (eq value slothbar-color--attribute-unspecified))
       (not (eq value 'unspecified))
       (not (and (symbolp value)
                 (string-prefix-p "unspecified" (symbol-name value))))
       (not (and (stringp value)
                 (string-prefix-p "unspecified" value)))
       (or allow-nil value)))

(defun slothbar-color--attribute-inherited
    (face attribute frame remapping allow-nil seen &optional no-default)
  "Return FACE's ATTRIBUTE, following `:inherit' and `default'.
FRAME selects the face context.  REMAPPING is an optional face-remapping
alist applied to faces in the inheritance chain.  ALLOW-NIL non-nil treats
nil as specified.  SEEN avoids inheritance cycles.  NO-DEFAULT non-nil
skips the implicit fallback to the `default' face.  Return
`slothbar-color--attribute-unspecified' when the attribute is not set."
  (let ((face (if remapping
                  (slothbar-color--remap-spec face remapping)
                face)))
    (if (and face (symbolp face) (facep face) (not (memq face seen)))
        (let* ((seen (cons face seen))
               (value (condition-case nil (progn
                        (if frame
                            (face-attribute face attribute frame)
                          (face-attribute face attribute))) (error nil))))
          (if (slothbar-color--face-attribute-specified-p value allow-nil)
              value
            (let ((inherit (condition-case nil (progn
                             (if frame
                                 (face-attribute face :inherit frame)
                               (face-attribute face :inherit))) (error nil)))
                  (resolved slothbar-color--attribute-unspecified))
              (dolist (parent (cond ((null inherit) nil)
                                    ((symbolp inherit) (list inherit))
                                    ((listp inherit) inherit)))
                (when (and (eq resolved slothbar-color--attribute-unspecified)
                           (symbolp parent)
                           (facep parent))
                  (setq resolved
                        (slothbar-color--attribute-inherited
                         parent attribute frame remapping allow-nil seen
                         no-default))))
              (when (and (eq resolved slothbar-color--attribute-unspecified)
                         (not no-default)
                         (not (eq face 'default)))
                (setq resolved
                      (slothbar-color--attribute-inherited
                       'default attribute frame remapping allow-nil seen)))
              resolved)))
      slothbar-color--attribute-unspecified)))

(defun slothbar-color--face-attribute-inherited
    (face attribute &optional frame seen)
  "Resolve FACE's color ATTRIBUTE on FRAME following `:inherit' and `default'.
SEEN is the list of faces already visited, to avoid inheritance cycles."
  (let ((value (slothbar-color--attribute-inherited
                face attribute frame nil nil seen)))
    (unless (eq value slothbar-color--attribute-unspecified)
      value)))

(defun slothbar-color--remap-spec (spec remapping &optional seen)
  "Apply face REMAPPING alist to SPEC.
REMAPPING entries are (FACE . REPLACEMENT).  SEEN tracks visited faces to
avoid inheritance cycles."
  (cond
   ((and remapping (symbolp spec)
         (assq spec remapping)
         (not (memq spec seen)))
    (slothbar-color--remap-spec
     (cdr (assq spec remapping)) remapping (cons spec seen)))
   ((and remapping (consp spec) (eq (car spec) :face))
    (let ((copy (copy-sequence spec))
          (face (plist-get spec :face))
          (fallback (plist-get spec :fallback)))
      (when face
        (plist-put copy :face
                   (slothbar-color--remap-spec face remapping seen)))
      (when fallback
        (plist-put copy :fallback
                   (slothbar-color--remap-spec fallback remapping seen)))
      copy))
   (t spec)))

(defun slothbar-color-resolve (spec &optional attribute frame remapping)
  "Resolve SPEC to a `slothbar-color-rgb', or nil.
SPEC may be a `slothbar-color-rgb', a color string, a color plist, a face
symbol, or a `(:face FACE :attribute ATTRIBUTE :fallback SPEC)' plist.
ATTRIBUTE defaults to `:foreground'.  FRAME selects the face context.
REMAPPING is an optional face-remapping alist."
  (let ((spec (slothbar-color--remap-spec spec remapping)))
    (cond
     ((slothbar-color-rgb-p spec) spec)
     ((and (consp spec) (eq (car spec) :face))
      (let* ((face (plist-get spec :face))
             (attribute (or (plist-get spec :attribute) attribute :foreground))
             (fallback (plist-get spec :fallback)))
        (or (slothbar-color-face-attribute face attribute frame remapping)
            (and fallback
                 (slothbar-color-resolve fallback attribute frame
                                         remapping)))))
     ((and spec (symbolp spec) (facep spec))
      (slothbar-color-face-attribute spec (or attribute :foreground) frame
                                     remapping))
     ((stringp spec)
      (slothbar-color-from-name spec))
     ((listp spec)
      (slothbar-color-from-plist spec))
     (t nil))))

(defun slothbar-color-face-attribute (face attribute &optional frame remapping)
  "Return FACE's color ATTRIBUTE on FRAME as a `slothbar-color-rgb'.
ATTRIBUTE is usually `:foreground' or `:background'.  REMAPPING is an
optional face-remapping alist.  Return nil when the attribute is
unspecified or cannot be resolved to a color."
  (let ((spec (if remapping
                  (slothbar-color--remap-spec face remapping)
                face)))
    (cond
     ((and spec (symbolp spec) (facep spec))
      (let ((value (slothbar-color--attribute-inherited
                    spec attribute frame remapping nil nil)))
        (when (stringp value)
          (slothbar-color-from-name value))))
     ((null spec) nil)
     ((and (symbolp spec) (eq spec face)) nil)
     (t (slothbar-color-resolve spec attribute frame remapping)))))

(defun slothbar-color-face-explicit-attribute
    (face attribute &optional frame remapping)
  "Return FACE's explicit color ATTRIBUTE on FRAME as `slothbar-color-rgb'.
Unlike `slothbar-color-face-attribute', do not fall back to the `default'
face.  Attributes are still resolved through `:inherit' and REMAPPING.
Return nil when the face does not specify ATTRIBUTE."
  (let ((spec (if remapping
                  (slothbar-color--remap-spec face remapping)
                face)))
    (cond
     ((and spec (symbolp spec) (facep spec))
      (let ((value (slothbar-color--attribute-inherited
                    spec attribute frame remapping nil nil t)))
        (when (stringp value)
          (slothbar-color-from-name value))))
     ((null spec) nil)
     ((and (symbolp spec) (eq spec face)) nil)
     (t (slothbar-color-resolve spec attribute frame remapping)))))

(defun slothbar-color-face-attribute-value
    (face attribute &optional frame remapping)
  "Return FACE's resolved value for ATTRIBUTE on FRAME.
Walk `:inherit' and `default', applying REMAPPING to faces in the chain.
Return nil when ATTRIBUTE is unspecified.  For boolean and decoration
attributes such as `:underline' and `:inverse-video', an explicit nil
overrides inherited values."
  (let ((value (slothbar-color--attribute-inherited
                face attribute frame remapping
                (and (memq attribute
                           slothbar-color--nil-specified-attributes)
                     t)
                nil)))
    (unless (eq value slothbar-color--attribute-unspecified)
      value)))

;;; text styles

(cl-defstruct
    (slothbar-text-style
     (:constructor slothbar-text-style-create)
     (:copier nil))
  "Resolved face attributes for slothbar text.
FOREGROUND and BACKGROUND are `slothbar-color-rgb' values.  FAMILY,
FOUNDRY, WEIGHT, SLANT, WIDTH, HEIGHT, UNDERLINE, OVERLINE,
STRIKE-THROUGH, BOX, and INVERSE-VIDEO hold the resolved face attribute
values.  Decoration and box values are preserved as Emacs face attribute
values.  Nil means unspecified or off."
  (foreground nil)
  (background nil)
  (family nil)
  (foundry nil)
  (weight nil)
  (slant nil)
  (width nil)
  (height nil)
  (underline nil)
  (overline nil)
  (strike-through nil)
  (box nil)
  (inverse-video nil))

(cl-defmethod cl-print-object ((style slothbar-text-style) stream)
  "Print STYLE compactly to STREAM for use in Help and `cl-prin1'."
  (princ (format "#<slothbar-text-style fg=%s bg=%s weight=%s slant=%s>"
                 (cl-prin1-to-string
                  (slothbar-text-style-foreground style))
                 (cl-prin1-to-string
                  (slothbar-text-style-background style))
                 (slothbar-text-style-weight style)
                 (slothbar-text-style-slant style))
         stream))

(defun slothbar-color--style-merge (style fallback)
  "Return STYLE with nil attributes filled from FALLBACK style."
  (cond
   ((null style) fallback)
   ((null fallback) style)
   (t
    (slothbar-text-style-create
     :foreground (or (slothbar-text-style-foreground style)
                     (slothbar-text-style-foreground fallback))
     :background (or (slothbar-text-style-background style)
                     (slothbar-text-style-background fallback))
     :family (or (slothbar-text-style-family style)
                 (slothbar-text-style-family fallback))
     :foundry (or (slothbar-text-style-foundry style)
                  (slothbar-text-style-foundry fallback))
     :weight (or (slothbar-text-style-weight style)
                 (slothbar-text-style-weight fallback))
     :slant (or (slothbar-text-style-slant style)
                (slothbar-text-style-slant fallback))
     :width (or (slothbar-text-style-width style)
                (slothbar-text-style-width fallback))
     :height (or (slothbar-text-style-height style)
                 (slothbar-text-style-height fallback))
     :underline (or (slothbar-text-style-underline style)
                    (slothbar-text-style-underline fallback))
     :overline (or (slothbar-text-style-overline style)
                   (slothbar-text-style-overline fallback))
     :strike-through (or (slothbar-text-style-strike-through style)
                         (slothbar-text-style-strike-through fallback))
     :box (or (slothbar-text-style-box style)
              (slothbar-text-style-box fallback))
     :inverse-video (or (slothbar-text-style-inverse-video style)
                        (slothbar-text-style-inverse-video fallback))))))

(defun slothbar-color--face-style (face frame remapping)
  "Return a `slothbar-text-style' for FACE on FRAME with REMAPPING.
FACE is a face symbol already remapped by the caller."
  (slothbar-text-style-create
   :foreground (slothbar-color-face-attribute
                face :foreground frame remapping)
   :background (slothbar-color-face-attribute
                face :background frame remapping)
   :family (slothbar-color-face-attribute-value
            face :family frame remapping)
   :foundry (slothbar-color-face-attribute-value
             face :foundry frame remapping)
   :weight (slothbar-color-face-attribute-value
            face :weight frame remapping)
   :slant (slothbar-color-face-attribute-value
           face :slant frame remapping)
   :width (slothbar-color-face-attribute-value
           face :width frame remapping)
   :height (slothbar-color-face-attribute-value
            face :height frame remapping)
   :underline (slothbar-color-face-attribute-value
               face :underline frame remapping)
   :overline (slothbar-color-face-attribute-value
              face :overline frame remapping)
   :strike-through (slothbar-color-face-attribute-value
                    face :strike-through frame remapping)
   :box (slothbar-color-face-attribute-value
         face :box frame remapping)
   :inverse-video (and (slothbar-color-face-attribute-value
                        face :inverse-video frame remapping)
                       t)))

(defun slothbar-color-resolve-style (spec &optional frame remapping)
  "Resolve SPEC to a `slothbar-text-style' or nil.
SPEC may be a face symbol, a `slothbar-color-rgb', a color string, a color
plist, or a `(:face FACE :fallback SPEC)' plist.  FRAME selects the face
context.  REMAPPING is an optional face-remapping alist."
  (let ((spec (if remapping
                  (slothbar-color--remap-spec spec remapping)
                spec)))
    (cond
     ((null spec) nil)
     ((and (symbolp spec) (facep spec))
      (slothbar-color--face-style spec frame remapping))
     ((and (consp spec) (eq (car spec) :face))
      (let* ((face (plist-get spec :face))
             (fallback (plist-get spec :fallback))
             (style (and face
                         (slothbar-color-resolve-style face frame remapping)))
             (fallback-style
              (and fallback
                   (slothbar-color-resolve-style fallback frame remapping))))
        (slothbar-color--style-merge style fallback-style)))
     ((slothbar-color-rgb-p spec)
      (slothbar-text-style-create :foreground spec))
     ((stringp spec)
      (when-let* ((color (slothbar-color-from-name spec)))
        (slothbar-text-style-create :foreground color)))
     ((listp spec)
      (slothbar-text-style-create :foreground
                                  (slothbar-color-from-plist spec)))
     (t nil))))

(defun slothbar-color-face-style (face &optional frame remapping)
  "Return a `slothbar-text-style' for FACE on FRAME.
Resolve all face attributes through `:inherit' and `default', applying
REMAPPING to faces in the chain.  FACE may also be a color or `:face'
spec accepted by `slothbar-color-resolve-style'."
  (slothbar-color-resolve-style face frame remapping))

(defun slothbar-color-resolve-bg-style (spec &optional frame remapping)
  "Resolve background palette SPEC to a `slothbar-text-style' or nil.
Like `slothbar-color-resolve-style' but color values fill the style's
BACKGROUND attribute.  Face symbols resolve their full face style so
`:background' is available.  FRAME selects the face context.  REMAPPING
is an optional face-remapping alist."
  (let ((spec (if remapping
                  (slothbar-color--remap-spec spec remapping)
                spec)))
    (cond
     ((null spec) nil)
     ((and (symbolp spec) (facep spec))
      (slothbar-color--face-style spec frame remapping))
     ((and (consp spec) (eq (car spec) :face))
      (let* ((face (plist-get spec :face))
             (fallback (plist-get spec :fallback))
             (style (and face
                         (slothbar-color-resolve-bg-style
                          face frame remapping)))
             (fallback-style
              (and fallback
                   (slothbar-color-resolve-bg-style
                    fallback frame remapping))))
        (slothbar-color--style-merge style fallback-style)))
     ((slothbar-color-rgb-p spec)
      (slothbar-text-style-create :background spec))
     ((stringp spec)
      (when-let* ((color (slothbar-color-from-name spec)))
        (slothbar-text-style-create :background color)))
     ((listp spec)
      (slothbar-text-style-create :background
                                  (slothbar-color-from-plist spec)))
     (t nil))))

;;; foreground colors

(defcustom slothbar-color-fg
  '(dark
    (:red #xeeee :green #xffff :blue #xffff :alpha #xeeee)
    light
    (:red #x4f4f :green #x2020 :blue #x4f4f :alpha #xeeee))
  "The default text color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-notice
  '(dark
    (:red #xc3c3 :green #xe8e8 :blue #x8d8d :alpha #xeeee)
    light
    (:red #x0a0a :green #x7a7a :blue #x1a1a :alpha #xeeee))
  "The default notice color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-diminish
  '(dark
    (:red #x6767 :green #x6e6e :blue #x9595 :alpha #xeeee)
    light
    (:red #x6f6f :green #x6868 :blue #x7777 :alpha #xeeee))
  "The default diminish color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-warning
  '(dark
    (:red #xffff :green #xcbcb :blue #x6b6b :alpha #xeeee)
    light
    (:red #xa0a0 :green #x5959 :blue #x0000 :alpha #xeeee))
  "The default warning color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-critical
  '(dark
    (:red #xffff :green #x5353 :blue #x7070 :alpha #xeeee)
    light
    (:red #xa7a7 :green #x3030 :blue #x8080 :alpha #xeeee))
  "The default critical color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-blueish
  '(dark
    (:red #x8282 :green #xaaaa :blue #xffff :alpha #xeeee)
    light
    (:red #x2626 :green #x5f5f :blue #xbfbf :alpha #xeeee))
  "A blueish color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-amaranthish
  '(dark
    (:red #xc7c7 :green #x9292 :blue #xeaea :alpha #xeeee)
    light
    (:red #xe5e5 :green #x2b2b :blue #x5050 :alpha #xeeee))
  "A purplish color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-pinkish
  '(dark
    (:red #xffff :green #x6e6e :blue #xb4b4 :alpha #xeeee)
    light
    (:red #xffff :green #x6e6e :blue #xb4b4 :alpha #xeeee))
  "A pinkish color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-orangeish
  '(dark
    (:red #xf7f7 :green #x8c8c :blue #x6c6c :alpha #xeeee)
    light
    (:red #xb2b2 :green #x1f1f :blue #x0000 :alpha #xeeee))
  "An orangeish color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

(defcustom slothbar-color-link
  '(dark
    (:red #xeeee :green #x8282 :blue #xeeee :alpha #xeeee)
    light
    (:red #x8a8a :green #x2b2b :blue #xe2e2 :alpha #xeeee))
  "The default link color."
  :type '(plist :value-type
                (list symbol natnum symbol natnum symbol natnum symbol natnum))
  :group 'slothbar)

;;; background colors

;; TODO: use this
;; (defcustom slothbar-color-bg
;;   (slothbar-color-from-name
;;    (slothbar-util--find-background-color))
;;   "The default background color.
;; Currently unused."
;;   :type '(sexp :tag "color")
;;   :group 'slothbar)

;;; color maps

(defun slothbar-color--legacy-color-map ()
  "Return the legacy ^0-^9 color map from `slothbar-color-*' variables."
  (let ((color-key (or (frame-parameter nil 'background-mode) 'dark)))
    (cl-loop with colors = (list slothbar-color-fg
                                 slothbar-color-notice
                                 slothbar-color-diminish
                                 slothbar-color-warning
                                 slothbar-color-critical
                                 slothbar-color-blueish
                                 slothbar-color-amaranthish
                                 slothbar-color-pinkish
                                 slothbar-color-orangeish
                                 slothbar-color-link)
             with vec = (make-vector (length colors) nil)
             for i from 0
             for color-map in colors
             do (aset vec i
                      (slothbar-color-from-plist
                       (plist-get color-map color-key)))
             finally return vec)))

(defcustom slothbar-color-map-faces
  (vector 'slothbar-fg 'slothbar-notice 'slothbar-diminish
          'slothbar-warning 'slothbar-critical 'slothbar-blueish
          'slothbar-amaranthish 'slothbar-pinkish 'slothbar-orangeish
          'slothbar-link)
  "Faces or color specs corresponding to color codes ^0-^9.
Each element is resolved with `slothbar-color-resolve'.  A nil element
falls back to the corresponding legacy `slothbar-color-*' value."
  :type '(vector sexp sexp sexp sexp sexp sexp sexp sexp sexp sexp)
  :group 'slothbar)

(defun slothbar-color--gen-style-palette (&optional remapping frame)
  "Generate the ^0-^9 `slothbar-text-style' vector for REMAPPING.
Use `slothbar-color-map-faces' for faces, applying FRAME as the face
context.  When a face does not resolve a foreground color, fall back to
the corresponding legacy `slothbar-color-*' value."
  (let ((fallback (slothbar-color--legacy-color-map))
        (faces slothbar-color-map-faces)
        (vec (make-vector 10 nil)))
    (dotimes (i (length vec))
      (let* ((face (and (< i (length faces)) (aref faces i)))
             (style (and face
                         (slothbar-color-resolve-style
                          face frame remapping))))
        (unless style
          (setq style (slothbar-text-style-create)))
        (unless (slothbar-text-style-foreground style)
          (setf (slothbar-text-style-foreground style)
                (aref fallback i)))
        (aset vec i style)))
    vec))

(defun slothbar-color-style-palette (&optional remapping frame)
  "Return the resolved ^0-^9 `slothbar-text-style' vector for REMAPPING.
FRAME optionally selects the face context."
  (slothbar-color--gen-style-palette remapping frame))

(defun slothbar-color--gen-color-map (&optional remapping frame)
  "Generate the ^0-^9 foreground color map from `slothbar-color-map-faces'.
REMAPPING is an optional face-remapping alist.  FRAME selects the face
context."
  (let* ((styles (slothbar-color--gen-style-palette remapping frame))
         (vec (make-vector 10 nil)))
    (dotimes (i (length vec))
      (aset vec i (slothbar-text-style-foreground (aref styles i))))
    vec))

(defun slothbar-color-palette (&optional remapping frame)
  "Return the resolved ^0-^9 foreground color vector for REMAPPING.
FRAME optionally selects the face context."
  (slothbar-color--gen-color-map remapping frame))

(defcustom slothbar-color-map-bg-faces
  (vector 'slothbar-bg 'slothbar-bg-cursor 'slothbar-bg-ffap
          'slothbar-bg-highlight 'slothbar-bg-region 'slothbar-bg-blueish
          'slothbar-bg-amaranthish 'slothbar-bg-pinkish
          'slothbar-bg-orangeish 'slothbar-bg-tooltip)
  "Faces or background specs corresponding to background codes 0-9.
Each element is resolved with `slothbar-color-resolve-bg-style'.  A nil
element or a face with no explicit background means no background fill
for that code."
  :type '(vector sexp sexp sexp sexp sexp sexp sexp sexp sexp sexp)
  :group 'slothbar)

(defun slothbar-color--gen-bg-style-palette (&optional remapping frame)
  "Generate the 0-9 background `slothbar-text-style' vector for REMAPPING.
Use `slothbar-color-map-bg-faces' and FRAME as the face context."
  (let ((faces slothbar-color-map-bg-faces)
        (vec (make-vector 10 nil)))
    (dotimes (i (length vec))
      (let ((face (and (< i (length faces)) (aref faces i)))
            (style nil))
        (when face
          (setq style (slothbar-color-resolve-bg-style
                       face frame remapping)))
        (aset vec i (or style (slothbar-text-style-create)))))
    vec))

(defun slothbar-color-bg-style-palette (&optional remapping frame)
  "Return the resolved 0-9 background `slothbar-text-style' vector.
REMAPPING is an optional face-remapping alist.  FRAME optionally selects
the face context."
  (slothbar-color--gen-bg-style-palette remapping frame))

(defcustom slothbar-color-map-fg (slothbar-color--gen-color-map)
  "The resolved foreground color map corresponding to color codes ^0-^9.
Generated from `slothbar-color-map-faces', falling back to legacy
`slothbar-color-*' values when a face color is unavailable."
  :type '(vector sexp sexp sexp sexp sexp sexp sexp sexp sexp sexp)
  :group 'slothbar)

(defcustom slothbar-color-zone-crit "^4"
  "A color for critical zone.
See `slothbar-color-zone'"
  :type 'string
  :group 'slothbar)

(defcustom slothbar-color-zone-hi "^3"
  "A color for hi zone.
See `slothbar-color-zone'"
  :type 'string
  :group 'slothbar)

(defcustom slothbar-color-zone-med "^5"
  "A color for med zone.
See `slothbar-color-zone'"
  :type 'string
  :group 'slothbar)

(defsubst slothbar-color-find (color-index fg &optional frame palette)
  "Find a color given COLOR-INDEX.
Return a `slothbar-color-rgb'.
FG t if a foreground color, nil if a background color.
FRAME optionally selects the face context for background colors.
PALETTE optionally overrides the global foreground palette vector."
  (if fg
      (if palette
          (aref palette color-index)
        (aref slothbar-color-map-fg color-index))
    (or (slothbar-color-face-attribute 'slothbar-bar :background frame)
        (slothbar-color-from-name
         (slothbar-util--find-background-color)))))

;; TODO change these to keyword params
(cl-defun slothbar-color-zone
    (amount &optional (med 20) (hi 50) (crit 90) reverse? local?)
  "Return a color command based on the magnitude of the AMOUNT, an integer.

If the limits MED, HI, and CRIT for the levels aren't specified, they
default to sensible values for a percentage.  See
`slothbar-color-zone-med', `slothbar-color-zone-hi', and
`slothbar-color-zone-crit' to customize these defaults.

With REVERSE? t, lower numbers are more critical.  With LOCAL? t, the
color code is made local."
  (cl-flet ((past (n) (funcall (if reverse? #'<= #'>=) amount n)))
    (let ((zone (cond ((past crit) slothbar-color-zone-crit)
                      ((past hi) slothbar-color-zone-hi)
                      ((past med) slothbar-color-zone-med)
                      (t ""))))
      (if (and (not (seq-empty-p zone)) local?) (s-append "~" zone)
        zone))))

(cl-defun slothbar-color-progress-bar
    (percent increment colorize
             &key (fill ?—) (blank ? ) (right ?\]) (left ?\[))
  "Given PERCENT and INCREMENT return a string of RIGHT FILL* BLANK* LEFT.
If RIGHT or LEFT are nil, they are respectively excluded.
COLORIZE t to use default zone color codes, nil for no color
codes, or a list of arguments excluding amount to pass to
`slothbar-color-zone'"
  (let* ((progress (/ percent increment))
         (steps (/ 100 increment))
         (bar (when left `(,left)))
         (zone-color
          (apply #'slothbar-color-zone percent
                 (when (consp colorize) colorize)))
         (has-zone? (and colorize (not (seq-empty-p zone-color)))))
    (when has-zone?
      (push ?^ bar) (push ?\[ bar)
      (cl-loop for c across zone-color do (push c bar)))
    (cl-loop with end-zone? = nil
             for should-end-zone? = (and has-zone? (not end-zone?))
             repeat steps do
             (if (< 0 progress)
                 (progn (cl-decf progress) (push fill bar))
               (progn (when should-end-zone?
                        (push ?^ bar) (push ?\] bar)
                        (setq end-zone? t))
                      (push blank bar)))
             finally (when should-end-zone?
                       (push ?^ bar) (push ?\] bar)))
    (when right (push right bar))
    (apply #'string (nreverse bar))))

(defsubst slothbar-color-choose-icon (val icons)
  "Return first (cdr icon) for which (< VAL (car icon)) is t.

ICONS is an alist of the form ((ival1 . icon1) ... (ivaln . iconn)).
ivals are expected to be in ascending order."
  (cdr (seq-find (pcase-lambda (`(,p . ,_)) (< val p)) icons)))

(defvar slothbar-color--pattern
  "\\^[][nrRbB>^;]\\|\\^[0-9*]\\{1,2\\}~?\\|\\^f[0-9]\\|\\^M;\\|\\^M[^ ;]"
  "This is the color-code pattern for non-parenthesized codes.
Parenthesized forms are read with `read-from-string' so nested lists work.")

(defun slothbar-color-parse (color)
  "Parse a possible colorcode into a list of the appropriate modifiers.
If COLOR isn't a colorcode a list containing COLOR is returned."
  (if (and (> (length color) 1)
           (= (elt color 0) ?^))
      (let* ((foreground (elt color 1))
             (background-char (and (> (length color) 2)
                                   (elt color 2)))
             (background (if (and background-char
                                  (not (eq background-char ?~)))
                             background-char
                           :reset))
             (till-next (if (> (length color) 3)
                            (elt color 3)
                          (and (eq background-char ?~)
                               background-char))))
        (cl-case foreground
          ;; Normalize colors
          (?n '((:bg :reset)
                 (:fg :reset)
                 (:reverse nil)))
          (?R '((:reverse t)))
          (?r '((:reverse nil)))
          (?B '((:bright t)))
          (?b '((:bright nil)))
          (?\[ '((:push)))
          (?\] '((:pop)))
          (?> '((:>)))
          (?f `((:font ,(string-to-number (string background)))))
          (?M
           (cond
            ((and (> (length color) 2) (= (elt color 2) ?\;))
             '((:end-extent)))
            ((and (> (length color) 2)
                  (not (or (= (elt color 2) ?\s)
                           (= (elt color 2) ?\;))))
             (list (list :mark-extent (elt color 2))))
            (t
             (list color))))
          (?^ '("^"))
          (?\; nil)
          (?\( (list (car (read-from-string color 1))))
          ((?0 ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9 ?*)
           `(,@(when till-next '((:~)))
             ,@(unless (eq ?* background)
                 `((:bg ,(if (characterp background)
                             (string-to-number (string background))
                           :reset))))
             ,@(unless (eq ?* foreground)
                 `((:fg ,(string-to-number (string foreground)))))))))
    (list color)))

(defun slothbar-color--next-code (string pos)
  "Return (START . END) for the next color code at or after POS in STRING.
Parenthesized codes are read as complete Lisp forms.  Other codes use
`slothbar-color--pattern'."
  (let ((paren (string-match "\\^(" string pos))
        (other (string-match slothbar-color--pattern string pos)))
    (cond
     ((and paren (or (null other) (< paren other)))
      (let* ((read (condition-case nil
                       (read-from-string string (1+ paren))
                     (error nil)))
             (end (and read (cdr read))))
        ;; On malformed input, consume only the caret and let the rest
        ;; remain literal text rather than looping forever.
        (cons paren (or end (1+ paren)))))
     (other
      (cons other (match-end 0)))
     (t nil))))

(defun slothbar-color-parse-string (string)
  "Parse a color-coded STRING into strings and layout modifiers.

The result preserves text and splices in the forms returned by
`slothbar-color-parse'.  `^M<TAG>' produces `(:mark-extent TAG)' and
`^M;' produces `(:end-extent)'."
  (if (zerop (length string))
      (list "")
    (let ((substrings nil)
          (pos 0))
      (while (let ((match (slothbar-color--next-code string pos)))
               (when match
                 (let ((start (car match))
                       (end (cdr match)))
                   (when (< pos start)
                     (push (substring string pos start) substrings))
                   (push (substring string start end) substrings)
                   (setq pos end))
                 t)))
      (when (< pos (length string))
        (push (substring string pos) substrings))
      (cl-loop for substring in (nreverse substrings)
               with resolve~? = nil append
               (let ((p (slothbar-color-parse substring)))
                 (if (stringp (car p)) p
                   (if (eq :~ (caar p))
                       (progn (setq resolve~? t) (cons '(:push) (cdr p)))
                     (if resolve~?
                         (progn (setq resolve~? nil) (cons '(:pop) p))
                       p))))))))

(provide 'slothbar-color)
;;; slothbar-color.el ends here
