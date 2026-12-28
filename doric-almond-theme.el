;;; doric-almond-theme.el --- Minimalist theme with light background and green+magenta hues -*- lexical-binding:t -*-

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

(defconst doric-almond-palette-partial
  '((cursor "#902728")
    (bg-main "#fef8ed")
    (fg-main "#40282e")
    (border "#c9a3b4")

    (bg-dim "#efe4e6")
    (fg-dim "#6a6098")

    (bg-inactive "#dfd9de")
    (fg-inactive "#4e4053")

    (bg-alt "#cce7b4")
    (fg-alt "#206038")

    (bg-accent-primary "#fee1ce")
    (fg-accent-primary "#880058")

    (bg-accent-secondary "#bfb4b6")
    (fg-accent-secondary "#3a3068")

    (red "#a00040")
    (green "#006730")
    (yellow "#704000")
    (blue "#203080")
    (magenta "#800060")
    (cyan "#005560")

    (bg-red-subtle "#f4bbc7")
    (bg-green-subtle "#aeddd4")
    (bg-yellow-subtle "#e2daa0")
    (bg-blue-subtle "#bbcce8")
    (bg-magenta-subtle "#e0c0e7")
    (bg-cyan-subtle "#c2e7f8")

    (bg-red-intense "#ee96a9")
    (bg-green-intense "#92d2c6")
    (bg-yellow-intense "#d9cf82")
    (bg-blue-intense "#9cb5de")
    (bg-magenta-intense "#d1a1dc")
    (bg-cyan-intense "#9ad8f4"))
  "Partial palette of `doric-almond' theme.")

(defconst doric-almond-palette
  (modus-themes-generate-palette
   doric-almond-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-almond' theme.")

(defcustom doric-almond-palette-user nil
  "User-defined palette entries for `doric-almond'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-almond-palette-overrides nil
  "Palette overrides for `doric-almond'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-almond
 'doric-themes
 "Minimalist theme with light background and green+magenta hues"
 'light
 'doric-almond-palette
 'doric-almond-palette-user
 'doric-almond-palette-overrides)

(provide 'doric-almond-theme)
;;; doric-almond-theme.el ends here
