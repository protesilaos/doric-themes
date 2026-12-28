;;; doric-dark-theme.el --- Minimalist theme with dark background and cool hues -*- lexical-binding:t -*-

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

(defconst doric-dark-palette-partial
  '((cursor "#ccaaee")
    (bg-main "#000000")
    (fg-main "#ffffff")
    (border "#707070")

    (bg-dim "#332d38")
    (fg-dim "#a2a0b2")

    (bg-inactive "#43404c")
    (fg-inactive "#c5c7d4")

    (bg-alt "#50447f")
    (fg-alt "#cfcff8")

    (bg-accent-primary "#521e40")
    (fg-accent-primary "#cda4df")

    (bg-accent-secondary "#706c2e")
    (fg-accent-secondary "#f2e0af")

    (red "#eca28f")
    (green "#b9d0aa")
    (yellow "#c0b080")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#5e1f20")
    (bg-green-subtle "#1f472e")
    (bg-yellow-subtle "#504432")
    (bg-blue-subtle "#223567")
    (bg-magenta-subtle "#603254")
    (bg-cyan-subtle "#2f4f54")

    (bg-red-intense "#7b282a")
    (bg-green-intense "#2b6340")
    (bg-yellow-intense "#675840")
    (bg-blue-intense "#2b4383")
    (bg-magenta-intense "#783e69")
    (bg-cyan-intense "#3c666c"))
  "Partial palette of `doric-dark' theme.")

(defconst doric-dark-palette
  (modus-themes-generate-palette
   doric-dark-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-dark' theme.")

(defcustom doric-dark-palette-user nil
  "User-defined palette entries for `doric-dark'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-dark-palette-overrides nil
  "Palette overrides for `doric-dark'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-dark
 'doric-themes
 "Minimalist theme with dark background and cool hues"
 'dark
 'doric-dark-palette
 'doric-dark-palette-user
 'doric-dark-palette-overrides)

(provide 'doric-dark-theme)
;;; doric-dark-theme.el ends here
