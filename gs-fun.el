;;; gs-fun.el --- Grid-Select fun functions  -*- lexical-binding:t -*-

;; Author: Erica Lina Qi (Zenie) <EricaLinaQi@posteo.com>
;; Copyright (C) 2025 Erica Lina Qi <EricaLinaQi@posteo.com>
;;
;; Package-Requires: ((emacs "29.1") (perspective "2.20") (popper "0.4.8") (f "0.21.0"))
;; Keywords: convenience
;; URL: https://codeberg.org/ZeniesQis/gs-fun.git.el
;; Version: 0.1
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
;; Grid-Select functions for fun or Grid-select fun functions. Useful
;; simple functions that leverage grid select to make nice interfaces.
;;
;; The windows grid-select is fun, and gave the impetus to change the
;; the name of this to gs-fun., gs-fun-windows is a small
;; select grid for balance, split-right, split-below, delete and
;; delete-others.  It was an easy experiment and it's actually nice.
;; This function has grown further as a tester of grid-select.
;; Grid select  now has `continue' which is an internal recursion for
;; grid-selects that do repeatable actions like `gs-fun-windows'.
;; It also now has `auto-select' and 4 new choices which are:
;; Up!, Right!, Down! Left!.  Typing ! completely changes the
;; the grid to one for moving.
;;
;; If you have Rrepo installed then there is an additional function for
;; rrepo that allows rrepo to use Topics. It will try to look up a
;; topic with the path to the repo's install path. If it finds it,
;; rrepo will use that Topic. If it doesn't find a matching topic it
;; uses the Quick Topic, Filling in the name and path with the repo's
;; install-id and path. It is only necessary to choose a spawn-template.
;;
;; gs-fun-repo-select-and-go is a good candidate for the select topics action
;; list. It provides a list of known installed repositories managed by
;; Rrepo that do not have topics defined for them. When selected they
;; take the quick-topic path and create a new perspective on that repo.
;;
;; To add it to the action list do this.
;;
;; (setq persp-topics-action-list
;;       (append persp-topics-action-list
;;         '(Repos! . gs-fun-repo-select-and-go)))
;;
;; Everything here uses grid-select.  There are also a few nice
;; faces that work well with Grid-Select
;;
;; All the buffer select code has gone to make a new home.
;; https://codeberg.org/ZeniesQis/gs-buf.git
;;
;; The functions:
;;
;;  - gs-fun-windows
;;  - gs-fun-window-actions - the same as the gs-fun-windows function but
;;     uses grid-select-actions instead of a cond.

;;  - gs-fun-repo-select-and-go  - Select from installed Rrepos that don't have
;;                           topics.
;;  - :rrepo-persp-this    - for the Rrepo-installed-mode keymap
;;
;;; Code:

(require 'grid-select)
(require 'consult)
(require 'f)

(defvar gs-fun-rrepo-templates '((Elisp . elisp-dev)
                           (Emacs . readme-dired)
                           (Emacsn . readme-dired)
                           (Sys . dired-eshell-v)
                           (Documents . dired-eshell)
                           (Play . readme-dired)))

;; Screenshots and screen capture settings.

(defvar gs-fun-ffmpeg-capture-dir "~/Documents/Pictures"
  "Default directory to put video captures.")

(defvar gs-fun-ffmpeg-capture-buffer "*gs-fun-ffmpeg-capture*"
  "The buffer name to run ffmpeg in when capturing the screen.")

(defvar gs-fun-screenshot-buffer "*gs-fun-screenshot*"
  "The buffer name to run the screenshot command.")

(defvar gs-fun-video-screen-size "1920x1080"
  "The size of your video screen for ffmpeg.")

(defvar gs-fun-ffmpeg-capture-process nil
  "The process of the ffmpeg capture.
This is so we can send it
a Stop and delete it.")

(defvar gs-fun-screenshot-dir "~/Documents/Pictures"
  "The default directory for screenshots.")

(defvar gs-fun-screenshot-delay 10
  "The default delay time before taking a screenshot.")

(defvar gs-fun-screen-capture-delay 0
  "The delay to wait before starting ffmpeg for a screen capture.")

(defvar gs-fun-default-screenshot-fn 'gs-fun-image-magick-scrot
  "The default screen shot function for `gs-fun-lazy-scrot'.")

(defvar gs-fun-default-image-extension ".png"
  "The defult image extension to use for screen shots.")

(defvar gs-fun-default-video-extension ".mp4"
  "The defult file extension to use for screen capture.")

(defvar gs-fun-default-screenshot-type :fullscreen
  "The default screenshot type.")

(defvar gs-fun-screenshot-types '(:fullscreen :current-window :select-window)
  "The types of screenshots currently available.")

(defvar gs-fun-active-window-buffer "*gs-fun-active-windows*"
  "The buffer to use when running wmctrl to get active windows.")

(defvar gs-fun-ffmpeg-buffer "*gs-fun-ffmpeg*"
  "The buffer to use when running ffmpeg.")

;;----------------------------------------------------------------
;; Miscellaneous interactive functions.
;;----------------------------------------------------------------

(defun gs-fun-windows ()
  "A `grid-select' to split, balance and delete windows.
Actions are named for single letter selection. The options,
:auto-select and :continue are turned on."
  (interactive)
  (let ((action-list '((|Balance| . balance-windows)
                       (|split-Right| . split-window-right)
                       (|split-beLow| . split-window-below)
                       (|delete-Others| . delete-other-windows)
                       (|Delete| . delete-window)
                       (Up! . windmove-up)
                       (Right! . windmove-right)
                       (Down! . windmove-down)
                       (Left! . windmove-left))))
    
    (grid-select :action-list action-list
                 :auto-select 1
                 :continue 1
                 :grid-face 'grid-select-grid-faceL
                 :current-face 'grid-select-current-faceL
                 :empty-face'grid-select-empty-faceL)))

;;-----------------------------------------------------------
;; Persp-topics and Rrepo together.
;;-----------------------------------------------------------

(require 'rrepo)
(require 'persp-topics)

;; if rrepo is installed create this nice function.
;; Assign it to p in Rrepos mode-maps.

(defun gs-fun-rrepo-persp-this (&optional install-id)
  "Open a perspective on the current rrepo installation record.
Searches the known `persp-topics' using the installation path.
If it finds a match it uses that topic. If there is no match
it creates a quick topic using the INSTALL-ID and path."
  (interactive)
  (let* ((install-id (rrepo-get-id install-id))
         (install-path (rrepo-installation-path install-id))
         (topic (persp-topics-find :dir install-path)))
    (if topic
        (persp-topics-goto topic)
      (persp-topics-quick-topic  install-id install-path))))

;; A grid select for topic-less repos.

(defun gs-fun-installed-rrepos-sans-topics ()
  "Returns a list of installed repo installs.
Only gives repos that don't have topics defined for their locations."
  
  (thread-last rrepo-installations
               (mapcar (lambda (repo)
                         (if (persp-topics-find :dir (cadddr repo))
                             nil repo)))
               (delete nil)))

(defun gs-fun-repo-quick-topic (repos name)
  "Open a Quick topic for an installed repo.
Given a list of Rrepo installed REPOS and a NAME create a
perspective a Quick topic on that directory with that name."
  (let* ((repo
          (thread-last repos
                       (mapcar (lambda (repo) (when (equal (car repo) name) repo)))
                       (delete nil)
                       car))
         (category (caddr repo))
         (install-dir (cadddr repo))
         (topic-template (gs-fun-get-topic-template category)))
    (persp-topics-quick-topic name install-dir topic-template)))

(defun gs-fun-get-topic-template (name)
  "Get the topic template for the configuration with NAME."
  (cdr (seq-find #'(lambda (c) (eq (car c) name))
                 gs-fun-rrepo-templates)))

(defun gs-fun-repo-names (repos)
  "Give a list of repo install names that don't have topics.
Also omits any active perspectives of the same name.
REPOS should be a list of rrepo installation records."
  (persp-topics-inactive-or-all (mapcar #'car repos) nil))

(defun gs-fun-rrepo-select-and-go ()
  "Give a grid select of Rrepo installs that do not have topics.
When chosen, create a new perspective using a Quick topic.
Uses the name and directory of the install so only a template
choice is needed."
  (interactive)
  (let* ((repos
          (gs-fun-installed-rrepos-sans-topics))
         (repo-names (gs-fun-repo-names repos))
         (action-fn (apply-partially
                     #'gs-fun-repo-quick-topic
                     repos)))
    
    (grid-select :items repo-names :action action-fn
                 :current-face persp-topics-ts-current-face
                 :grid-face persp-topics-ts-grid-face
                 :empty-face persp-topics-ts-empty-face)))



;;-----------------------------------------------------------
;;Consult sources, maybe preview someday.
;;-----------------------------------------------------------

;; Working on using consult sources to present lists.
;; The collection at this point has the entire collection
;; That consult provides from it's sources.
;; There are then additional mechanisms
;; to narrow that selection to display the desired selection list.
;; Its all entwined with preview, completing read and the mini-buffer,
;; Because that's what Consult is.

;; I think I need to somehow feed the minibuffer-with-setup-hook
;; with a variation of this... Still more to figure out.

;; Basically I need to use completing read or emulate completing read.
;; Or just build it up from scratch. I don't need completing read,
;; and preview functionality could be easier without it.
;; but consult's candidate filtering is entwined with completing read.

;; (:append (lambda ()
;;            (add-hook 'after-change-functions
;;                      #'consult--tofu-hide-in-minibuffer nil 'local)
;;            (consult--setup-keymap keymap
;;                                   (consult--async-p table)
;;                                   narrow preview-key)
;;            (when initial-narrow (consult-narrow initial-narrow))
;;            (setq-local minibuffer-default-add-function
;;                        (apply-partially #'consult--add-history
;;                                         (consult--async-p table)
;;                                         add-history)
;;                        kill-transform-function #'consult--tofu-strip)))

;; I think grid-select should have a current-value changed hook,
;; and I could do something there. Whether I put the value in the
;; mini-buffer or trigger a function to do a preview directly,
;; I don't know.  Consult preview just hooks into the minibuffer
;; and grabs changes and values from there.
;;
;; what is here is a combination of
;; consult-buffer -> consult--multi -> consult--read-1 ->
;;                   consult--with-preview-f
;;
;; still a bit further to unwind before it might work.
;;
;; It would be better if I could just wrap some code --with-preview and
;; feed values to the minibuffer. But I don't understand it all just yet.
;;

;; (defun gs-fun-consult-buffers (&optional sources)
;;   (let* ((sources (or sources consult-buffer-sources))
;;          (sources (consult--multi-enabled-sources sources))
;;          (collection (consult--multi-collection sources))
;;          (history 'consult--buffer-history)
;;
;; (category    'multi-category)
;; (predicate   (apply-partially #'consult--multi-predicate sources))
;; (annotate    (apply-partially #'consult--multi-annotate sources))
;; (group       (apply-partially #'consult--multi-group sources))
;; (lookup      (apply-partially #'consult--multi-lookup sources))
;; (preview-key (consult--multi-preview-key sources))
;; (narrow      (consult--multi-narrow sources))
;; (transform (lambda (narrow input cand)
;;              (funcall lookup cand
;;                       (funcall table nil) input narrow)))
;; (candidate  (apply-partially #'run-hook-with-args-until-success
;;                              'consult--completion-candidate-hook))
;;
;;
;; (select (grid-select collection)))
;;
;; (When-let (history (plist-get (cdr selected) :history))
;;           (add-to-history history selected)))
;;
;; )

;;----------------------------------------------------------------
;; Other interactive functions.
;;----------------------------------------------------------------

;;----------------------------------------------------------------
;; Screenshots, screen capture. etc.  scr-capt-ot
;;----------------------------------------------------------------

;; These functions require external command line utilities be installed
;; on your system.
;;
;; - ffmpeg   - screen video capture.
;; - image-magick - screenshots
;; - scrot    - screenshots
;; - wmctrl   - to get active window list.
;;
;; Screenshots can be taken with image-magick or scrot.

(add-to-list 'display-buffer-alist
             (cons (rx-to-string gs-fun-screenshot-buffer)
                   (cons 'display-buffer-no-window
                         '((allow-no-window . t)))))

(add-to-list 'display-buffer-alist
             (cons (rx-to-string  gs-fun-ffmpeg-capture-buffer)
                   (cons 'display-buffer-no-window
                         '((allow-no-window . t)))))

(defun gs-fun-check-scrot-ffmpeg-execs ()
  "Check to ensure that executables are available.
These functions need ffmpeg, image-magick, scrot and wmctrl."
  (interactive)
  (if (not (and (executable-find "ffmpeg")
                (executable-find "import")
                (executable-find "scrot")
                (executable-find "wmctrl")))
      (message
       "GS-fun: Screenshots and screen capture need the following
executables: ffmpeg, image-magick/import, scrot, and wmctrl.")))

(defun gs-fun-scr-capt-ot ()
  "A grid select for screen capture and screenshots.
Uses ffmpeg, image-magick/import or scrot."
  (interactive)

  (let ((action-list
         (list ;;'("Stop!" . gs-fun-ffmpeg-capture-stop)
          '("Kill!" . gs-fun-ffmpeg-capture-kill)
          '("Scrot FS!" . gs-fun-lazy-fs)
          '("Capture!" . gs-fun-ffmpeg-capture)
          '("Scrot Select!" . gs-fun-lazy-select-window)
          (cons (format "shot Delay %s" gs-fun-screenshot-delay) #'gs-fun-set-screenshot-delay)
          (cons (format "capt Delay %s" gs-fun-screen-capture-delay) #'gs-fun-set-capture-delay)
          '("Dired shots" . gs-fun-dired-scrots)
          '("Dired capts" . gs-fun-dired-capts)
          '("Trim End" . gs-fun-ffmpeg-trim-end))))
    
    (grid-select :action-list action-list
                 :grid-face 'grid-select-grid-faceL
                 :current-face 'grid-select-current-faceL
                 :empty-face 'grid-select-empty-faceL)))

(defun gs-fun-dired-scrots ()
  "Dired on the default screenshot directory."
  (interactive)
  (dired gs-fun-screenshot-dir))

(defun gs-fun-dired-capts ()
  "Dired on the default screenshot directory."
  (interactive)
  (dired gs-fun-ffmpeg-capture-dir))

(defun gs-fun-lazy-fs ()
  "An even lazier fullscreen shot."
  (interactive)
  (gs-fun-lazy-scrot :screenshot-type :fullscreen))

(defun gs-fun-lazy-select-window ()
  "An even lazier `selected-window' shot."
  (interactive)
  (gs-fun-lazy-scrot :screenshot-type :select-window))

(defun gs-fun-set-capture-delay ()
  "A simple prompt to set the ffmpeg capture delay."
  (interactive)
  (setq gs-fun-screen-capture-delay
        (read-number "ffmpeg capture delay: "
                     gs-fun-screen-capture-delay)))

(defun gs-fun-set-screenshot-delay ()
  "A simple prompt to set the screenshot delay."
  (interactive)
  (setq gs-fun-screenshot-delay
        (read-number "Screenshot delay: "
                     gs-fun-screenshot-delay)))

;;-----------------------------------------------------------
;; FFmpeg to capture video.
;;-----------------------------------------------------------

(defun gs-fun-ffmpeg-capture (&optional filename delay)
  "Capture fullscreen video using ffmpeg.

FILENAME is the file to save to.
DELAY is how many seconds to wait before starting the capture.

This one works from a terminal but not as a process from Emacs.

ffmpeg -video_size 1920x1080 -framerate 25 -f x11grab -i :0.0+0,0 output.mp4

This is very weird. ffmpeg does not work if `start-process' or
`start-process-shell-command' start it. I've tried both. The resulting
video is not viewable.

This same ffmeg command works fine from the command line in a terminal.

Ican also call a shell command to start the process. that worked once and
never again. It is driving my cpu really really hard.

Be sure to set your screen size in `gs-fun-video-screen-size'."
  (interactive
   (list
    (read-file-name "File for screen capture: " gs-fun-ffmpeg-capture-dir)
    (read-number "Delay start in seconds: " gs-fun-screen-capture-delay)))
  
  (let* ((command-fmt "ffmpeg -video_size %s -framerate 25 -f x11grab -i :0.0+0,0 %s")
         (file-path (gs-fun-get-simple-filename filename gs-fun-default-video-extension))
         (file? (gs-fun-check-destination-file file-path))
         (command (format command-fmt gs-fun-video-screen-size file-path))
         (delay (or delay gs-fun-screen-capture-delay))
         (command (if (> 0 delay)
                      (format "sleep %s; %s" delay command)
                    command)))

    (if (executable-find "ffmpeg")
        (when (not file?)
          (progn
            (message "GS-fun: Starting ffmpeg screen capture: %s" command)
            (setq gs-fun-ffmpeg-capture-process
                  (start-process-shell-command "ffmpeg-capture"
                                               gs-fun-ffmpeg-capture-buffer
                                               command))))
      (message "GS-fun: The executable: ffmpeg is needed for this function."))))

(defun gs-fun-get-simple-filename (filename extension)
  "Insure there is a FILENAME with a good EXTENSION and path."
  (let* ((fname (or filename
                    (read-no-blanks-input
                     "Image/video simple file name: ")))
         (file-has-ext (file-name-extension fname))
         (file-has-dir (file-name-directory fname))
         (fname (if file-has-ext fname (concat fname extension))))
    (if file-has-dir fname (file-name-concat gs-fun-screenshot-dir fname))))

(defun gs-fun-check-destination-file (filename)
  "Check to see if the FILENAME exists and ask to delete it.
Returns if the file still exists. t or nil."
  (when (f-file? filename)
    (if (yes-or-no-p (format "%s file exists, delete it? " filename))
        (delete-file filename)
      (message "Move the file or choose another and try again.")))
  (f-file? filename))

(defun gs-fun-ffmpeg-capture-kill ()
  "The brute force method, Tell ffmpeg to quit.
This until `start-process' works."
  (interactive)
  (shell-command "killall ffmpeg"))

(defun gs-fun-ffmpeg-capture-stop ()
  "Tell ffmpeg to quit.
When `start-process' starts working."
  (interactive)
  (when gs-fun-ffmpeg-capture-process
    (message "GS-fun: Stopping ffmpeg screen capture: %s"
             gs-fun-ffmpeg-capture-process)
    
    (signal-process gs-fun-ffmpeg-capture-process 'STOP)
    (delete-process gs-fun-ffmpeg-capture-process)
    (setq gs-fun-ffmpeg-capture-process nil)))

(defun gs-fun-ffmpeg-trim-end (input-file output-file seconds)
  "Trim the end of the INPUT-FILE by SECONDS into the OUTPUT-FILE."
  (interactive
   (list
    (read-file-name "Input video: ")
    (read-file-name "Output video: ")
    (read-number "Number of seconds to trim: " 10)))
  
  (if (executable-find "ffmpeg")
      (let* ((input-file (or input-file
                             (read-file-name "Input video: ")))
             (output-file (or output-file
                              (read-file-name "Output video: ")))
             (seconds (or seconds
                          (read-number "Number of seconds to trim: "
                                       10)))
             (command (format "ffmpeg -sseof -%s -i %s -c copy %s"
                              seconds input-file output-file) ))
        (message "GS-fun: Trimming the end of a video: %s" command)
        (async-shell-command command))
    (message
     "GS-fun: The executable: ffmpeg is needed for this function.")))

;;---------------------------------------------------------------------
;; Image-magick for screenshots
;;---------------------------------------------------------------------

(defun gs-fun-image-magick-scrot (filename &optional screenshot-type delay)
  "Take a screenshot with image-magick.
FILENAME is the file to save to.
SCREENSHOT-TYPE is fullscreen, current-window or `select-window'.
Note that :current-window is not directly supported. Image-magick
can take window ID's or titles, but that is an extra step.

DELAY is how many seconds to wait before taking the screenshot.
For image-magick that is a sleep command just before the
call to import. The command is an sync-shell-command so
that means it will be sleeping there instead of in Emacs.

Everything except FILENAME has defaults it can fall back to.

Example CLI commands:
To get a selection...
import image.png

To get the whole screen.
import -window root image.png.

Capture an open window with its ID or title.
$ import -window \"Calculator\" image.png."

  (interactive
   (list
    (read-file-name "File for screen shot: " gs-fun-screenshot-dir)
    (completing-read "full-screen or window: " gs-fun-screenshot-types)
    (read-number "Delay shot in seconds: " gs-fun-screenshot-delay)))

  (if (executable-find "import")
      (let* ((command (gs-fun-format-image-magick-cmd
                       screenshot-type filename delay)))
        (message "GS-fun: Taking image-magick screenshot: %s" command)
        (async-shell-command command gs-fun-screenshot-buffer))))

(defun gs-fun-format-image-magick-cmd (screenshot-type filename delay)
  "Format the commandline for an image-magick screenshot.
Using the SCREENSHOT-TYPE, FILENAME, and DELAY."
  (let* ((screenshot-type (or screenshot-type gs-fun-default-screenshot-type))
         (delay (or delay gs-fun-screenshot-delay))
         ;; magick only knows window ids and titles.
         ;; select-window is the default.
         (window-title (when (equal screenshot-type :current-window)
                         (gs-fun-select-window-title)))
         
         (first-arg (cond
                     ((equal screenshot-type :fullscreen)
                      "-window root")
                     
                     ((equal screenshot-type :current-window)
                      (format "-window \"%s\"" window-title))
                     
                     (t "")))
         
         (command-fmt "import %s %s")
         (command-fmt (if (< 0 delay)
                          (format "sleep %s; %s" delay command-fmt)
                        command-fmt)))
    
    (format command-fmt first-arg filename)))

;;---------------------------------------------------------------------
;; Scrot for screenshots
;;---------------------------------------------------------------------

(defun gs-fun-scrot-scrot (filename &optional screenshot-type delay)
  "Take a screenshot with scrot.
FILENAME is the file to save to.
SCREENSHOT-TYPE is fullscreen, current-window or `select-window'.
DELAY is how many seconds to wait before taking the screenshot.

Everything except FILENAME has defaults it can fall back to.

Example CLI commands:
scrot -u   -- current window.
scrot -s   -- selection.
scrot -d 10  -- delay 10 seconds.
scrot image.jpg -- save to file."
  
  (interactive
   (list
    (read-file-name "File for screen shot:" gs-fun-screenshot-dir)
    (completing-read "full-screen or window" gs-fun-screenshot-types)
    (read-number "Delay for screenshot" gs-fun-screenshot-delay)))
  
  (if (executable-find "scrot")
      (let* ((command (gs-fun-format-scrot-cmd screenshot-type filename delay)))
        
        (message "GS-fun: Taking scrot screenshot: %s" command)
        (async-shell-command command gs-fun-screenshot-buffer))
    
    (message "GS-fun: The executable: scrot is needed for this function.")))

(defun gs-fun-format-scrot-cmd (screenshot-type filename delay)
  "Format the commandline for an image-magick screenshot.
Using the SCREENSHOT-TYPE, FILENAME, and DELAY."
  (let* ((screenshot-type (or screenshot-type gs-fun-default-screenshot-type))
         (delay (or delay gs-fun-screenshot-delay))
         
         (args (cond
                ((equal screenshot-type :full-screen) "")
                ((equal screenshot-type :current-window) "-u")
                ((equal screenshot-type :select-window) "-s")
                (t "")))
         
         (args (if (< 0 delay)
                   (format "%s -d %s" args delay)
                 args))
         
         (command-fmt "scrot %s %s"))
    
    (format command-fmt args filename)))

(cl-defun gs-fun-lazy-scrot (&key file func screenshot-type)
  "Take a screenshot without too many questions.

FILE can have an extension or not. If not it will take the one in
`gs-fun-default-image-extension'. The name will be prompted for if not
given,interactively or programatically.

FUNC is the function to use for screen shots.The function should
take a filename and type where type is one of the values in
`gs-fun-screenshot-types'. The gs-fun functions that do that are
`gs-fun-scrot-scrot'and gs-fun-magick-scrot. Either can be set as the default in
`gs-fun-default-screenshot-fn'.

SCREENSHOT-TYPE is one of the values from `gs-fun-screenshot-types'.
Note that gs-fun-magick-scrot does not support :current-window."
  (interactive
   (list
    (read-no-blanks-input "Image file name" "foo")))
  
  (let* (
         (file-path (gs-fun-get-simple-filename file gs-fun-default-image-extension))
         (func (or func gs-fun-default-screenshot-fn))
         (type (or screenshot-type gs-fun-default-screenshot-type)))

    (funcall func file-path type)))

;;---------------------------------------------------------------------
;; Active windows list.  Uses the shell command wmctrl.
;;---------------------------------------------------------------------

(defun gs-fun-window-cons (window-line)
  "Split a line from wmctrl and create a cons.
The cons will have the window ID and title. Argument WINDOW-LINE The
line identifying a window with it's ID and title."
  (let* ((split-line (split-string window-line " "))
         (id (car split-line))
         (title (string-join
                 (delete ""
                         (cddr (cddr split-line)))
                 " ")))
    
    (when (and (< 0 (length id))
               (< 0 (length title)))
      (cons id title))))


(defun gs-fun-active-windows ()
  "Use wmctrl -lx to create a list of window id's with their titles."
  (if (executable-find "wmctrl")
      (progn
        (with-current-buffer (get-buffer-create gs-fun-active-window-buffer))
        (shell-command "wmctrl -lx" gs-fun-active-window-buffer)

        (with-current-buffer "wmctrl-windows"
          (delete nil
                  (mapcar 'gs-fun-window-cons
                          (split-string (buffer-string) "\n")))))
    (message "GS-fun: The executable: wmctrl is needed for this function.")))

(defun gs-fun-active-window-titles ()
  "Return a list of active window titles."
  (mapcar #'cdr (gs-fun-active-windows)))

(defun gs-fun-select-window-title ()
  "Select a window title from the list of active windows."
  (completing-read "Select Window: " (gs-fun-active-window-titles)))

(provide 'gs-fun)
;;; gs-fun.el ends here.
