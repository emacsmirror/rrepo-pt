;;; rrepo-pt.el --- Grid-Select fun functions  -*- lexical-binding:t -*-

;; Author: Erica Lina Qi (Zenie) <EricaLinaQi@posteo.com>
;; Copyright (C) 2025 Erica Lina Qi <EricaLinaQi@posteo.com>
;;
;; Package-Requires: ((emacs "29.1") (grid-select "0.9") (persp-topics "0.1") (rrepo "1.24"))
;; Keywords: convenience
;; URL: https://codeberg.org/ZeniesQis/rrepo-pt.git.el
;; Version: 0.6
;; SPDX-License-Identifier: GPL-2.0-or-later
;; Separator: -

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:
;; This is an integration between Rrepo and persp-topics. It makes it
;; easy to create perspectives using persp-topics directly from Rrepo,
;; or through a grid-select menu.
;;
;; There are only two functions, both will use persp-topics-quick-topic
;; to create a perspective. Both search the persp-topic definitions for
;; a topic that matches the installation directory of the repo. If found
;; that topic will be used. If not, the category of the repo will be
;; used for another lookup to find a persp-topics template. In any
;; case persp-topics-quick-topic is called with the information found.
;;
;; rrepo will use that Topic. If it doesn't find a matching topic it
;; uses the Quick Topic, Filling in the name and path with the repo's
;; install-id and path. It is only necessary to choose a spawn-template.
;;
;; rrepo-pt-select-and-go is a good candidate for the select topics action
;; list. It provides a list of known installed repositories managed by
;; Rrepo that do not have topics defined for them. When selected they
;; take the quick-topic path and create a new perspective on that repo.
;; It's also nice bound to a key.
;;
;;
;; To add it to the action list do this.
;;
;; (setq persp-topics-action-list
;;       (append persp-topics-action-list
;;         '(Repos! . rrepo-pt-perspective)))
;;
;; All the buffer select code has gone to make a new home.
;; https://codeberg.org/ZeniesQis/gs-buf.git
;;
;; The functions:
;;
;;  - rrepo-pt-perspective - Select from installed Rrepos that don't have
;;                           topics and create new perspectives.
;;  - rrepo-pt-persp-this    - for the Rrepo-installed-mode keymap
;;
;;; Code:

(defvar rrepo-pt-select-by-category t
  "Select repositories narrowed by their groups.")

(defvar rrepo-pt-perspective-prefix "o"
  "The letter to put `rrepo-pt-perspective' in the `perspective-map'.")

(require 'grid-select)
(require 'rrepo)
(require 'persp-topics)

(defvar rrepo-pt-category-templates '((Elisp . elisp-dev)
                              (Emacs . readme-dired)
                              (Emacsn . readme-dired)
                              (Sys . dired-eshell-v)
                              (Documents . dired-eshell)
                              (Play . readme-dired)))

;; Add the rrepo perspective action to gs-repos and persp-topics.
(when (package-installed-p 'gs-rrepo)
  (require 'gs-rrepo)
  (gs-rrepo-ensure-action (cons 'persp #'rrepo-pt-perspective)))

(persp-topics-ensure-action (cons 'Repos! #'rrepo-pt-perspective))

;; Add persp-this to the rrepo-installed-mode-map
(keymap-set rrepo-installed-mode-map "t" #'rrepo-pt-persp-this)

;; Add the Repos perspective function to the persp-topics map.
(keymap-set persp-topics-map "r" #'rrepo-pt-perspective)

;; Add Repos perspective function to the rrepo map.
(keymap-set rrepo-map "p" #'rrepo-pt-perspective)

(if rrepo-pt-perspective-prefix
    (keymap-set perspective-map
                rrepo-pt-perspective-prefix #'rrepo-pt-perspective))

(defun rrepo-pt-persp-this (&optional install-id)
  "Open a perspective on the current rrepo installation record.
Searches the known `persp-topics' using the installation path.
If it finds a match it uses that topic. If there is no match
it creates a quick topic using the INSTALL-ID and path."
  (interactive)
  (let* ((install-id (rrepo-get-id install-id)))
    (rrepo-pt-quick-topic install-id)))

(defun rrepo-pt-perspective ()
  "Give a grid select of Rrepo installs that do not have topics.
When chosen, create a new perspective using a Quick topic.
Uses the name and directory of the install so only a template
choice is needed.

When selecting by category all repos are given even if they do
have topics."
  (interactive)
  (let* ((repos
          (rrepo-pt-installed-repos-sans-topics))
         (repo-names (rrepo-pt-repo-names repos))
         (action-fn #'rrepo-pt-quick-topic))

    (if rrepo-pt-select-by-category
        (rrepo-pt-action-by-category action-fn)
      (rrepo-pt-grid-select :items repo-names :action action-fn))))

(cl-defun rrepo-pt-grid-select (&key items action)
  "Give a `grid-select' of ITEMS with the `persp-topics' faces.
Uses the given ACTION when an item is selected."

  (grid-select :items items :action action
               :current-face persp-topics-ts-current-face
               :grid-face persp-topics-ts-grid-face
               :empty-face persp-topics-ts-empty-face))

(defun rrepo-pt-action-by-category (final-action)
  "A grid select to choose a repo by category.
Passes FINAL-ACTION on to the next `grid-select'."
  (rrepo-pt-grid-select
   :items (rrepo-pt-installed-repo-category-names-sans-persp)
   :action (apply-partially
            'rrepo-pt-action-in-category final-action)))

(defun rrepo-pt-action-in-category (action category)
  "A grid select of the installed repos without perspectives in CATEGORY.
The function given in ACTION is used for the `grid-select' action."
  (rrepo-pt-grid-select
   :items   (rrepo-pt-repos-sans-persp
             (rrepo-installations-in-category category))
   :action action))

;;----------------------------------------------------------
;; helpers: Rrepo installations and installation categories.
;;----------------------------------------------------------
;; A lot of this is making sure the category and repo name lists
;; are for installations that don't already have a perspective.

(defun rrepo-pt-installed-repos-sans-topics ()
  "Returns a list of installed repo installs.
Only gives repos that don't have topics defined for their locations."

  (thread-last rrepo-installations
               (mapcar (lambda (repo)
                         (if (persp-topics-find :dir (cadddr repo))
                             nil repo)))
               (delete nil)
               rrepo-pt-repos-sans-persp))

(defun rrepo-pt-installed-repo-category-names-sans-persp ()
  "Return a list of installed Rrepo categories without perspectives."
  (rrepo-pt-installed-repo-categories
   (rrepo-pt-rrepo-installs-sans-persp)))

(defun rrepo-pt-rrepo-installs-sans-persp ()
  "Filter rrepo-installations against the perspective names.
Returns a list of installation records that do not have perspectives."
  (let ((persp-names (persp-names)))
    (cl-remove-if (lambda (repo-install)
                    (cl-some (lambda (persp-name)
                               (eq (car repo-install) persp-name))
                             persp-names))
                  rrepo-installations)))

(defun rrepo-pt-repos-sans-persp (repos)
  "Filter REPOS against the perspective names.
Return a list of REPOS names without perspectives."
  (let ((persp-names (persp-names)))
    (cl-remove-if (lambda (repo-name)
                    (cl-some (lambda (persp-name)
                               (eq repo-name persp-name))
                             persp-names))
                  repos)))

(defun rrepo-pt-installed-repo-categories (repo-installations)
  "Return  list of categories from a list of REPO-INSTALLATIONS.
Return all categories regardless of perspectives."
  (delete-dups (mapcar 'caddr repo-installations)))

;;-----------------------------------------------------------
;; Quick topics and topic templates
;;-----------------------------------------------------------

(defun rrepo-pt-quick-topic (name)
  "Open a topic or Quick topic for an installed repo.
NAME is Rrepo's installation record ID used for installed-mode.

Try to find an existing persp-topic with the same path as the repo.
If found, use that topic.

Look for a `persp-topics' template for the category of the repo.
If found call `persp-topics-quick-topic' with the name, install-path and
topic template."

  (let* ((category (rrepo-get-installation-category name))
         (install-path (rrepo-installation-path name))
         (topic (persp-topics-find :dir install-path))
         (topic-template (rrepo-pt-get-topic-template category)))
    (message "quick-topic cat: %s  path: %s  topic: %s  template: %s"
             category install-path topic topic-template)
    (if topic
        (persp-topics-goto topic)
      (persp-topics-quick-topic name install-path topic-template))))

(defun rrepo-pt-get-topic-template (category)
  "Get the topic template for the configuration with CATEGORY."
  (cdr (seq-find #'(lambda (c) (eq (car c) category))
                 rrepo-pt-category-templates)))

(defun rrepo-pt-repo-names (repos)
"Give a list of repo install names that don't have topics.
Also omits any active perspectives of the same name.
REPOS should be a list of rrepo installation records."
(persp-topics-inactive-or-all (mapcar #'car repos) nil))


(provide 'rrepo-pt)
;;; rrepo-pt.el ends here.
