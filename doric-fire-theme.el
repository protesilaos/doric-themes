;;; doric-fire-theme.el --- Minimalist theme with dark background and orange hues -*- lexical-binding:t -*-

;; Copyright (C) 2025-2026  Free Software Foundation, Inc.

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

(defconst doric-fire-palette-partial
  '((cursor "#ef7839")
    (bg-main "#282420")
    (fg-main "#f5ceb0")
    (border "#706061")

    (bg-dim "#40332b")
    (fg-dim "#afa497")

    (bg-inactive "#4f4542")
    (fg-inactive "#d9cfbe")

    (bg-alt "#7c362c")
    (fg-alt "#f3ac6f")

    (bg-accent-primary "#56452f")
    (fg-accent-primary "#d6b577")

    (bg-accent-secondary "#70635b")
    (fg-accent-secondary "#dfd4c7")

    (red "#eca27f")
    (green "#b9d08a")
    (yellow "#ceba80")
    (blue "#a6b9e7")
    (magenta "#e9acbf")
    (cyan "#a0c0c0")

    (bg-red-subtle "#67331f")
    (bg-green-subtle "#40522f")
    (bg-yellow-subtle "#574f30")
    (bg-blue-subtle "#363457")
    (bg-magenta-subtle "#5a2f40")
    (bg-cyan-subtle "#2f4954")

    (bg-red-intense "#844127")
    (bg-green-intense "#536a3d")
    (bg-yellow-intense "#6f653d")
    (bg-blue-intense "#44426e")
    (bg-magenta-intense "#723c51")
    (bg-cyan-intense "#3c5e6c"))
  "Partial palette of `doric-fire' theme.")

(defconst doric-fire-palette
  (modus-themes-generate-palette
   doric-fire-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-fire' theme.")

(defcustom doric-fire-palette-user nil
  "User-defined palette entries for `doric-fire'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-fire-palette-overrides nil
  "Palette overrides for `doric-fire'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-fire
 'doric-themes
 "Minimalist theme with dark background and orange hues"
 'dark
 'doric-fire-palette
 'doric-fire-palette-user
 'doric-fire-palette-overrides)

(provide 'doric-fire-theme)
;;; doric-fire-theme.el ends here
