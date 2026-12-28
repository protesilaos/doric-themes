;;; doric-beach-theme.el --- Minimalist theme with light background and gold+teal hues -*- lexical-binding:t -*-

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

(defconst doric-beach-palette-partial
  '((cursor "#3f8cab")
    (bg-main "#eae3d8")
    (fg-main "#213937")
    (border "#b4afb0")

    (bg-dim "#ded4c0")
    (fg-dim "#605d48")

    (bg-inactive "#d4c2ab")
    (fg-inactive "#504533")

    (bg-alt "#abd2c9")
    (fg-alt "#045e53")

    (bg-accent-primary "#efd0a9")
    (fg-accent-primary "#834328")

    (bg-accent-secondary "#aea490")
    (fg-accent-secondary "#302d18")

    (red "#902000")
    (green "#006000")
    (yellow "#595000")
    (blue "#103077")
    (magenta "#700054")
    (cyan "#005460")

    (bg-red-subtle "#e0b6a5")
    (bg-green-subtle "#b6c8a8")
    (bg-yellow-subtle "#d5cc98")
    (bg-blue-subtle "#c4c8dd")
    (bg-magenta-subtle "#d8bade")
    (bg-cyan-subtle "#bee0db")

    (bg-red-intense "#d69f88")
    (bg-green-intense "#a3ba92")
    (bg-yellow-intense "#cbbf7e")
    (bg-blue-intense "#aab0ce")
    (bg-magenta-intense "#c99fd1")
    (bg-cyan-intense "#a2d3cc"))
  "Partial palette of `doric-beach' theme.")

(defconst doric-beach-palette
  (modus-themes-generate-palette
   doric-beach-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-beach' theme.")

(defcustom doric-beach-palette-user nil
  "User-defined palette entries for `doric-beach'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-beach-palette-overrides nil
  "Palette overrides for `doric-beach'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-beach
 'doric-themes
 "Minimalist theme with light background and gold+teal hues"
 'light
 'doric-beach-palette
 'doric-beach-palette-user
 'doric-beach-palette-overrides)

(provide 'doric-beach-theme)
;;; doric-beach-theme.el ends here
