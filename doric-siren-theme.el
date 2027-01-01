;;; doric-siren-theme.el --- Minimalist theme with light blue-grey background and marine hues -*- lexical-binding:t -*-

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

(defconst doric-siren-palette-partial
  '((cursor "#2040a0")
    (bg-main "#d9e0ed")
    (fg-main "#001020")
    (border "#9a9aba")

    (bg-dim "#c2d1df")
    (fg-dim "#3f5569")

    (bg-inactive "#b0c0cd")
    (fg-inactive "#3a434a")

    (bg-alt "#90b0e0")
    (fg-alt "#00498b")

    (bg-accent-primary "#dfc1d2")
    (fg-accent-primary "#68203b")

    (bg-accent-secondary "#a2b17f")
    (fg-accent-secondary "#2f4519")

    (red "#a01010")
    (green "#106710")
    (yellow "#60400f")
    (blue "#103077")
    (magenta "#700d50")
    (cyan "#005355")

    (bg-red-subtle "#e0b3cf")
    (bg-green-subtle "#9ad4d1")
    (bg-yellow-subtle "#d6c0aa")
    (bg-blue-subtle "#bcd0ff")
    (bg-magenta-subtle "#d6c2ef")
    (bg-cyan-subtle "#a7d7ee")

    (bg-red-intense "#d596bd")
    (bg-green-intense "#80c9c6")
    (bg-yellow-intense "#caad90")
    (bg-blue-intense "#90b1ff")
    (bg-magenta-intense "#bfa0e6")
    (bg-cyan-intense "#85c8e8"))
  "Partial palette of `doric-siren' theme.")

(defconst doric-siren-palette
  (modus-themes-generate-palette
   doric-siren-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-siren' theme.")

(defcustom doric-siren-palette-user nil
  "User-defined palette entries for `doric-siren'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-siren-palette-overrides nil
  "Palette overrides for `doric-siren'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-siren
 'doric-themes
 "Minimalist theme with light blue-grey background and marine hues"
 'light
 'doric-siren-palette
 'doric-siren-palette-user
 'doric-siren-palette-overrides)

(provide 'doric-siren-theme)
;;; doric-siren-theme.el ends here
