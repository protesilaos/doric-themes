;;; doric-meadow-theme.el --- Minimalist theme with light background and green+yellow hues -*- lexical-binding:t -*-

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

(defconst doric-meadow-palette-partial
  '((cursor "#705060")
    (bg-main "#eaf0cd")
    (fg-main "#023f2d")
    (border "#8f9373")

    (bg-dim "#e0e2be")
    (fg-dim "#60504a")

    (bg-inactive "#d0d2b0")
    (fg-inactive "#53402f")

    (bg-alt "#b8e0a7")
    (fg-alt "#206502")

    (bg-accent-primary "#ecdb9f")
    (fg-accent-primary "#753100")

    (bg-accent-secondary "#b0b28e")
    (fg-accent-secondary "#30201a")

    (red "#982500")
    (green "#226700")
    (yellow "#595000")
    (blue "#103077")
    (magenta "#700054")
    (cyan "#005460")

    (bg-red-subtle "#d9b590")
    (bg-green-subtle "#b3d69c")
    (bg-yellow-subtle "#d0c780")
    (bg-blue-subtle "#c0c2d0")
    (bg-magenta-subtle "#cdbad0")
    (bg-cyan-subtle "#bedad0")

    (bg-red-intense "#d0a375")
    (bg-green-intense "#9fcb82")
    (bg-yellow-intense "#c7bc67")
    (bg-blue-intense "#a9acbf")
    (bg-magenta-intense "#bca3c0")
    (bg-cyan-intense "#a4cbbd"))
  "Partial palette of `doric-meadow' theme.")

(defconst doric-meadow-palette
  (modus-themes-generate-palette
   doric-meadow-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-meadow' theme.")

(defcustom doric-meadow-palette-user nil
  "User-defined palette entries for `doric-meadow'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-meadow-palette-overrides nil
  "Palette overrides for `doric-meadow'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-meadow
 'doric-themes
 "Minimalist theme with light background and green+yellow hues"
 'light
 'doric-meadow-palette
 'doric-meadow-palette-user
 'doric-meadow-palette-overrides)

(provide 'doric-meadow-theme)
;;; doric-meadow-theme.el ends here
