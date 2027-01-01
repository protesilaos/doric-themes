;;; doric-magma-theme.el --- Minimalist theme with dark background and red hues -*- lexical-binding:t -*-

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

(defconst doric-magma-palette-partial
  '((cursor "#ef3839")
    (bg-main "#351b10")
    (fg-main "#e0baa0")
    (border "#706061")

    (bg-dim "#48332b")
    (fg-dim "#a0a196")

    (bg-inactive "#5f4743")
    (fg-inactive "#cfbbb0")

    (bg-alt "#7c301c")
    (fg-alt "#ff9d7e")

    (bg-accent-primary "#5a2914")
    (fg-accent-primary "#f65f47")

    (bg-accent-secondary "#60635b")
    (fg-accent-secondary "#d0d1c6")

    (red "#fc826f")
    (green "#b9c06a")
    (yellow "#cfa030")
    (blue "#7fafc7")
    (magenta "#df70af")
    (cyan "#70a0c0")

    (bg-red-subtle "#69290f")
    (bg-green-subtle "#384b0f")
    (bg-yellow-subtle "#554600")
    (bg-blue-subtle "#3f2457")
    (bg-magenta-subtle "#5a2f40")
    (bg-cyan-subtle "#334750")

    (bg-red-intense "#8b3613")
    (bg-green-intense "#526e16")
    (bg-yellow-intense "#7f6900")
    (bg-blue-intense "#532f72")
    (bg-magenta-intense "#723c51")
    (bg-cyan-intense "#425b67"))
  "Partial palette of `doric-magma' theme.")

(defconst doric-magma-palette
  (modus-themes-generate-palette
   doric-magma-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-magma' theme.")

(defcustom doric-magma-palette-user nil
  "User-defined palette entries for `doric-magma'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-magma-palette-overrides nil
  "Palette overrides for `doric-magma'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-magma
 'doric-themes
 "Minimalist theme with dark background and red hues"
 'dark
 'doric-magma-palette
 'doric-magma-palette-user
 'doric-magma-palette-overrides)

(provide 'doric-magma-theme)
;;; doric-magma-theme.el ends here
