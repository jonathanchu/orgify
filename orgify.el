;;; orgify.el --- Turn loosely typed notes into proper Org -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;; Author: Jonathan Chu <me@jonathanchu.is>
;; URL: https://github.com/jonathanchu/orgify
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines text convenience

;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Orgify cleans up notes that were typed quickly and not quite in Org
;; syntax -- Markdown habits, mostly -- and rewrites them as proper Org.
;;
;; Run `orgify' in an Org buffer.  With an active region it converts the
;; region, otherwise the whole buffer.  The conversion is a single undo
;; step.
;;
;; Each conversion is a rule: a function in `orgify-rules', called with
;; the buffer narrowed to the text being converted.  Rules leave source,
;; example, and export blocks alone.

;;; Code:

(require 'org)
(require 'org-element)

(defgroup orgify nil
  "Turn loosely typed notes into proper Org."
  :group 'org
  :prefix "orgify-")

(defcustom orgify-rules nil
  "Functions that convert text to Org, run in order.
Each is called with no arguments, point at the beginning of the
buffer, and the buffer narrowed to the text being converted."
  :type '(repeat function))

(defun orgify--protected-p ()
  "Return non-nil if point is inside a block whose text is literal."
  (memq (org-element-type (org-element-at-point))
        '(src-block example-block export-block fixed-width)))

(defun orgify--replace-all (regexp replacement)
  "Replace each unprotected match of REGEXP with REPLACEMENT.
REPLACEMENT is a string for `replace-match' or a function of no
arguments returning one, called with the match data set."
  (goto-char (point-min))
  (while (re-search-forward regexp nil t)
    (unless (save-match-data
              (save-excursion
                (goto-char (match-beginning 0))
                (orgify--protected-p)))
      (replace-match (if (functionp replacement)
                         (funcall replacement)
                       replacement)
                     t))))

;;;###autoload
(defun orgify (beg end)
  "Convert the text between BEG and END to Org.
Interactively, use the active region or else the whole buffer."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (unless (derived-mode-p 'org-mode)
    (user-error "Orgify only works in Org buffers"))
  (with-undo-amalgamate
    (save-excursion
      (save-restriction
        (narrow-to-region beg end)
        (dolist (rule orgify-rules)
          (goto-char (point-min))
          (funcall rule))))))

(provide 'orgify)

;;; orgify.el ends here
