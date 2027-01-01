;;; doric-borage-theme.el --- Minimalist theme with dark background and orange+green hues -*- lexical-binding:t -*-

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

(defconst doric-borage-palette-partial
  '((cursor "#b079ff")
    (bg-main "#3a2e3f")
    (fg-main "#eed0c7")
    (border "#6a647e")

    (bg-dim "#42394c")
    (fg-dim "#a690c9")

    (bg-inactive "#4c4760")
    (fg-inactive "#c8c4d7")

    (bg-alt "#425639")
    (fg-alt "#afc487")

    (bg-accent-primary "#583d49")
    (fg-accent-primary "#dfa487")

    (bg-accent-secondary "#72697c")
    (fg-accent-secondary "#d6c0f9")

    (red "#ffabaf")
    (green "#a1cb96")
    (yellow "#c0b060")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#61332f")
    (bg-green-subtle "#3a5130")
    (bg-yellow-subtle "#614a2f")
    (bg-blue-subtle "#373f5d")
    (bg-magenta-subtle "#5a2f4f")
    (bg-cyan-subtle "#1f475f")

    (bg-red-intense "#7a403b")
    (bg-green-intense "#4b693e")
    (bg-yellow-intense "#7a5d3b")
    (bg-blue-intense "#444e74")
    (bg-magenta-intense "#723c64")
    (bg-cyan-intense "#285c7c"))
  "Partial palette of `doric-borage' theme.")

(defconst doric-borage-palette
  (modus-themes-generate-palette
   doric-borage-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-borage' theme.")

(defcustom doric-borage-palette-user nil
  "User-defined palette entries for `doric-borage'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-borage-palette-overrides nil
  "Palette overrides for `doric-borage'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-borage
 'doric-themes
 "Minimalist theme with dark background and orange+green hues"
 'dark
 'doric-borage-palette
 'doric-borage-palette-user
 'doric-borage-palette-overrides)

(provide 'doric-borage-theme)
;;; doric-borage-theme.el ends here
