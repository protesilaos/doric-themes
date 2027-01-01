;;; doric-walnut-theme.el --- Minimalist theme with dark background and green+brown hues -*- lexical-binding:t -*-

;; Copyright (C) 2025-2027  Free Software Foundation, Inc.

;; Author: Protesilaos <info@protesilaos.com>
;; Maintainer: Protesilaos <info@protesilaos.com>
;; URL: https://github.com/protesilaos/doric-themes
;; Keywords: faces, theme, accessibility

;; This file is NOT part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; A collection of highly legible, minimalist themes.  If you want
;; something more colourful, use my `ef-themes'.  For a "good default"
;; theme, try my `modus-themes'.
;;
;; The backronym of the `doric-themes' is: Doric Only Really
;; Intensifies Conservatively ... themes.

;;; Code:

(require 'doric-themes)

(defconst doric-walnut-palette-partial
  '((cursor "#d3b18e")
    (bg-main "#153227")
    (fg-main "#b9d3b0")
    (border "#596c5e")

    (bg-dim "#303931")
    (fg-dim "#9ba3a2")

    (bg-inactive "#3d4543")
    (fg-inactive "#afc2be")

    (bg-alt "#0c512c")
    (fg-alt "#63c789")

    (bg-accent-primary "#42342f")
    (fg-accent-primary "#aea084")

    (bg-accent-secondary "#606961")
    (fg-accent-secondary "#cbd3d2")

    (red "#e8a27f")
    (green "#82cc7f")
    (yellow "#c4b980")
    (blue "#8fbae5")
    (magenta "#e9a6bf")
    (cyan "#8fbac5")

    (bg-red-subtle "#623f2c")
    (bg-green-subtle "#395c2d")
    (bg-yellow-subtle "#595432")
    (bg-blue-subtle "#384070")
    (bg-magenta-subtle "#52313f")
    (bg-cyan-subtle "#2a496f")

    (bg-red-intense "#7b4f37")
    (bg-green-intense "#487539")
    (bg-yellow-intense "#716a3f")
    (bg-blue-intense "#434d87")
    (bg-magenta-intense "#6a3f51")
    (bg-cyan-intense "#345a89"))
  "Partial palette of `doric-walnut' theme.")

(defconst doric-walnut-palette
  (modus-themes-generate-palette
   doric-walnut-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-walnut' theme.")

(defcustom doric-walnut-palette-user nil
  "User-defined palette entries for `doric-walnut'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-walnut-palette-overrides nil
  "Palette overrides for `doric-walnut'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-walnut
 'doric-themes
 "Minimalist theme with dark background and green+brown hues"
 'dark
 'doric-walnut-palette
 'doric-walnut-palette-user
 'doric-walnut-palette-overrides)

(provide 'doric-walnut-theme)
;;; doric-walnut-theme.el ends here
