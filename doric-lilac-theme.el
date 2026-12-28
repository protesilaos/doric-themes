;;; doric-lilac-theme.el --- Minimalist theme with light background and green+purple hues -*- lexical-binding:t -*-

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

(defconst doric-lilac-palette-partial
  '((cursor "#906f20")
    (bg-main "#f2f0e7")
    (fg-main "#1a3530")
    (border "#8f9373")

    (bg-dim "#e7e2d7")
    (fg-dim "#6e522a")

    (bg-inactive "#d5cbc7")
    (fg-inactive "#53402f")

    (bg-alt "#c7c0e4")
    (fg-alt "#5b4295")

    (bg-accent-primary "#cfe4c7")
    (fg-accent-primary "#435a00")

    (bg-accent-secondary "#d7af97")
    (fg-accent-secondary "#5e220a")

    (red "#982500")
    (green "#005700")
    (yellow "#595000")
    (blue "#103077")
    (magenta "#700054")
    (cyan "#005460")

    (bg-red-subtle "#e3b2af")
    (bg-green-subtle "#b8caa0")
    (bg-yellow-subtle "#d0c685")
    (bg-blue-subtle "#c4c8dd")
    (bg-magenta-subtle "#d8bade")
    (bg-cyan-subtle "#bee0db")

    (bg-red-intense "#d99591")
    (bg-green-intense "#a7bd89")
    (bg-yellow-intense "#c7bb6c")
    (bg-blue-intense "#aab0ce")
    (bg-magenta-intense "#c99fd1")
    (bg-cyan-intense "#a2d3cc"))
  "Partial palette of `doric-lilac' theme.")

(defconst doric-lilac-palette
  (modus-themes-generate-palette
   doric-lilac-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-lilac' theme.")

(defcustom doric-lilac-palette-user nil
  "User-defined palette entries for `doric-lilac'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-lilac-palette-overrides nil
  "Palette overrides for `doric-lilac'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-lilac
 'doric-themes
 "Minimalist theme with light background and green+purple hues"
 'light
 'doric-lilac-palette
 'doric-lilac-palette-user
 'doric-lilac-palette-overrides)

(provide 'doric-lilac-theme)
;;; doric-lilac-theme.el ends here
