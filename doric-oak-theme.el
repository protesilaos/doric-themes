;;; doric-oak-theme.el --- Minimalist theme with light background and woody+earthly hues -*- lexical-binding:t -*-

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

(defconst doric-oak-palette-partial
  '((cursor "#497020")
    (bg-main "#e0d8c7")
    (fg-main "#3a2018")
    (border "#8f9373")

    (bg-dim "#d5c9b5")
    (fg-dim "#6b5225")

    (bg-inactive "#c2b19e")
    (fg-inactive "#53402f")

    (bg-alt "#b1bf88")
    (fg-alt "#3f5000")

    (bg-accent-primary "#b7d2b7")
    (fg-accent-primary "#0f5420")

    (bg-accent-secondary "#af9985")
    (fg-accent-secondary "#4b2205")

    (red "#982500")
    (green "#226700")
    (yellow "#595000")
    (blue "#103077")
    (magenta "#700054")
    (cyan "#005460")

    (bg-red-subtle "#e2b094")
    (bg-green-subtle "#aac094")
    (bg-yellow-subtle "#ccbf74")
    (bg-blue-subtle "#c4c8dd")
    (bg-magenta-subtle "#d8bade")
    (bg-cyan-subtle "#bee0db")

    (bg-red-intense "#da9a77")
    (bg-green-intense "#99b47f")
    (bg-yellow-intense "#c4b45c")
    (bg-blue-intense "#aab0ce")
    (bg-magenta-intense "#c99fd1")
    (bg-cyan-intense "#a2d3cc"))
  "Partial palette of `doric-oak' theme.")

(defconst doric-oak-palette
  (modus-themes-generate-palette
   doric-oak-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-oak' theme.")

(defcustom doric-oak-palette-user nil
  "User-defined palette entries for `doric-oak'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-oak-palette-overrides nil
  "Palette overrides for `doric-oak'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-oak
 'doric-themes
 "Minimalist theme with light background and woody+earthly hues"
 'light
 'doric-oak-palette
 'doric-oak-palette-user
 'doric-oak-palette-overrides)

(provide 'doric-oak-theme)
;;; doric-oak-theme.el ends here
