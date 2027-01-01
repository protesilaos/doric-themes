;;; doric-marble-theme.el --- Minimalist theme with light grey background and rocky hues -*- lexical-binding:t -*-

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

(defconst doric-marble-palette-partial
  '((cursor "#403030")
    (bg-main "#ededed")
    (fg-main "#202020")
    (border "#9a9a9a")

    (bg-dim "#dfdfdf")
    (fg-dim "#595959")

    (bg-inactive "#cdcdcd")
    (fg-inactive "#4a4a4a")

    (bg-alt "#b0b0b0")
    (fg-alt "#404040")

    (bg-accent-primary "#e5d7c5")
    (fg-accent-primary "#603d3a")

    (bg-accent-secondary "#d0a0af")
    (fg-accent-secondary "#592323")

    (red "#a01010")
    (green "#106710")
    (yellow "#60400f")
    (blue "#103077")
    (magenta "#700d50")
    (cyan "#005355")

    (bg-red-subtle "#e3bebc")
    (bg-green-subtle "#b3dec2")
    (bg-yellow-subtle "#e6d490")
    (bg-blue-subtle "#c4cfe8")
    (bg-magenta-subtle "#e2c2ef")
    (bg-cyan-subtle "#c1ebe4")

    (bg-red-intense "#d7a29f")
    (bg-green-intense "#97d2ac")
    (bg-yellow-intense "#dfc871")
    (bg-blue-intense "#a5b6dc")
    (bg-magenta-intense "#d2a0e6")
    (bg-cyan-intense "#a1e1d6"))
  "Partial palette of `doric-marble' theme.")

(defconst doric-marble-palette
  (modus-themes-generate-palette
   doric-marble-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-marble' theme.")

(defcustom doric-marble-palette-user nil
  "User-defined palette entries for `doric-marble'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-marble-palette-overrides nil
  "Palette overrides for `doric-marble'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-marble
 'doric-themes
 "Minimalist theme with light grey background and rocky hues"
 'light
 'doric-marble-palette
 'doric-marble-palette-user
 'doric-marble-palette-overrides)

(provide 'doric-marble-theme)
;;; doric-marble-theme.el ends here
