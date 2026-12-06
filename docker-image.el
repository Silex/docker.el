;;; docker-image.el --- Interface to docker-image  -*- lexical-binding: t -*-

;; Author: Philippe Vaucher <philippe.vaucher@gmail.com>

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;;; Code:
(require 's)
(require 'aio)
(require 'dash)
(require 'json)
(require 'tablist)
(require 'transient)

(require 'docker-core)
(require 'docker-faces)
(require 'docker-utils)

(defgroup docker-image nil
  "Docker images customization group."
  :group 'docker)

(defconst docker-image-id-template
  "[{{ json .Repository }},{{ json .Tag }},{{ json .ID }}]"
  "This Go template defines what will be passed to transient commands.

This value is processed by `docker-image-make-id'.")

(defcustom docker-image-default-sort-key '("Repository" . nil)
  "Sort key for docker images.

This should be a cons cell (NAME . FLIP) where
NAME is a string matching one of the column names
and FLIP is a boolean to specify the sort order."
  :group 'docker-image
  :type '(cons (string :tag "Column Name"
                       :validate (lambda (widget)
                                   (unless (--any-p (equal (plist-get it :name) (widget-value widget)) docker-image-columns)
                                     (widget-put widget :error "Default Sort Key must match a column name")
                                     widget)))
               (choice (const :tag "Ascending" nil)
                       (const :tag "Descending" t))))

(defcustom docker-image-columns
  '((:name "Repository" :width nil :template "{{ json .Repository }}" :sort nil :format nil)
    (:name "Tag" :width nil :template "{{ json .Tag }}" :sort nil :format nil)
    (:name "Id" :width nil :template "{{ json .ID }}" :sort nil :format nil)
    (:name "Created" :width nil :template "{{ json .CreatedAt }}" :sort nil :format (lambda (x) (format-time-string "%F %T" (date-to-time x))))
    (:name "Size" :width nil :template "{{ json .Size }}" :sort docker-utils-human-size-predicate :format nil))
  "Column specification for docker images.

The order of entries defines the displayed column order.  Width is a number of
characters, or nil to fit the contents.  Template is the Go template passed to
`docker-image-ls' to create the column data; it should return a string
delimited with double quotes.  Sort function is a binary predicate returning
non-nil when the first argument sorts before the second.  Format function
transforms the displayed value from string to string."
  :group 'docker-image
  :set 'docker-utils-columns-setter
  :get 'docker-utils-columns-getter
  :type '(repeat (list :tag "Column"
                       (string :tag "Name")
                       (choice :tag "Width"
                               (const :tag "Fit contents" nil)
                               (integer :tag "Fixed"))
                       (string :tag "Template")
                       (sexp :tag "Sort function")
                       (sexp :tag "Format function"))))

(defconst docker-image-history-id-template
  "{{ json .ID }}"
  "This Go template extracts the history entry id.")

(defcustom docker-image-history-default-sort-key '("Created" . t)
  "Sort key for docker image history.

This should be a cons cell (NAME . FLIP) where
NAME is a string matching one of the column names
and FLIP is a boolean to specify the sort order."
  :group 'docker-image
  :type '(cons (string :tag "Column Name"
                       :validate (lambda (widget)
                                   (unless (--any-p (equal (plist-get it :name) (widget-value widget)) docker-image-history-columns)
                                     (widget-put widget :error "Default Sort Key must match a column name")
                                     widget)))
               (choice (const :tag "Ascending" nil)
                       (const :tag "Descending" t))))

(defcustom docker-image-history-columns
  '((:name "Id" :width nil :template "{{ json .ID }}" :sort nil :format nil)
    (:name "Created" :width nil :template "{{ json .CreatedAt }}" :sort nil :format (lambda (x) (format-time-string "%F %T" (date-to-time x))))
    (:name "CreatedBy" :width nil :template "{{ json .CreatedBy }}" :sort nil :format nil)
    (:name "Size" :width nil :template "{{ json .Size }}" :sort docker-utils-human-size-predicate :format nil)
    (:name "Comment" :width nil :template "{{ json .Comment }}" :sort nil :format nil))
  "Column specification for docker image history.

The order of entries defines the displayed column order.  Width is a number of
characters, or nil to fit the contents.  Template is the Go template passed to
`docker-image-history' to create the column data; it should return a string
delimited with double quotes.  Sort function is a binary predicate returning
non-nil when the first argument sorts before the second.  Format function
transforms the displayed value from string to string."
  :group 'docker-image
  :set 'docker-utils-columns-setter
  :get 'docker-utils-columns-getter
  :type '(repeat (list :tag "Column"
                       (string :tag "Name")
                       (choice :tag "Width"
                               (const :tag "Fit contents" nil)
                               (integer :tag "Fixed"))
                       (string :tag "Template")
                       (sexp :tag "Sort function")
                       (sexp :tag "Format function"))))

(defcustom docker-image-run-default-args
  '("-i" "-t" "--rm")
  "Default infix args used when docker run is invoked.

Note this can be overriden for specific images using
`docker-image-run-custom-args'."
  :group 'docker-image
  :type '(repeat string))

(defcustom docker-image-run-custom-args
  nil
  "List which can be used to customize the default arguments for docker run.

Its elements should be of the form (REGEX ARGS) where
REGEX is a (string) regular expression and ARGS is a list of strings
corresponding to arguments.

Note that they are ignored unless `docker-image-run-default-args' is also
set."
  :group 'docker-image
  :type '(repeat (list string (repeat string))))

(defalias 'docker-image-inspect 'docker-inspect)

(defun docker-image-make-id (parsed-line)
  "Fix the id string of the entry and return the fixed entry.

PARSED-LINE is the output of `docker-utils-parse', the car is expected to
be the list (repository tag id).  See `docker-image-id-template'.

An image whose repository and tag are both <none> is dangling: the id is
propertized so that `docker-image-dangling-p' is non-nil for it."
  ;; This could be written as a complex go template,
  ;; however the literal '<none>' causes havoc in the windows shell.
  (-let* ((([repo tag id] rest) parsed-line)
          (new-id (cond
                   ((and (equal repo "<none>") (equal tag "<none>"))
                    (propertize id 'docker-image-dangling t))
                   ((or (equal repo "<none>") (equal tag "<none>")) id)
                   (t (format "%s:%s" repo tag)))))
    (list new-id rest)))

(aio-defun docker-image-entries (&rest args)
  "Return the docker images data for `tabulated-list-entries'."
  (let* ((fmt (docker-utils-make-format-string docker-image-id-template docker-image-columns))
         (data (aio-await (docker-run-docker-async "image" "ls" args (format "--format=\"%s\"" fmt))))
         (lines (s-split "\n" data t)))
    (--map (docker-image-make-id (docker-utils-parse docker-image-columns it)) lines)))

(aio-defun docker-image-entries-propertized (&rest args)
  "Return the propertized docker images data for `tabulated-list-entries'.

The dangling images are told apart by their row alone, see
`docker-image-make-id'."
  (let ((entries (aio-await (docker-image-entries args))))
    (--map-when (docker-image-dangling-p (car it)) (docker-image-entry-set-dangling it) entries)))

(defun docker-image-dangling-p (entry-id)
  "Return non-nil when ENTRY-ID is dangling.

For example (docker-image-dangling-p (tabulated-list-get-id)) is non-nil when
the entry under point is dangling."
  (get-text-property 0 'docker-image-dangling entry-id))

(defun docker-image-entry-set-dangling (entry)
  "Mark ENTRY (output of `docker-image-entries') as dangling.

The tabulated list id is propertized with the docker-image-dangling property
and the entry is fontified with the docker-face-dangling face."
  (docker-utils-entry-set-property entry 'docker-image-dangling 'docker-face-dangling))

(aio-defun docker-image-update-status-async ()
  "Write the status to `docker-status-strings'."
  (plist-put docker-status-strings :images "Images")
  (when (or (eq docker-show-status t) (and (eq docker-show-status 'local-only) (not (file-remote-p default-directory))))
    (let* ((entries (aio-await (docker-image-entries-propertized (docker-image-ls-arguments))))
           (dangling (--filter (docker-image-dangling-p (car it)) entries)))
      (plist-put docker-status-strings
                 :images
                 (format "Images (%s total, %s dangling)"
                         (number-to-string (length entries))
                         (propertize (number-to-string (length dangling)) 'face 'docker-face-dangling)))
      (transient--redisplay))))

(add-hook 'docker-open-hook #'docker-image-update-status-async)

(aio-defun docker-image-refresh ()
  "Refresh the images list."
  (docker-utils-refresh-entries
   (docker-image-entries-propertized (docker-image-ls-arguments))))

(defun docker-image-read-name ()
  "Read an image name."
  (docker-utils-completing-read "Image: " (-map #'car (aio-wait-for (docker-image-entries))) 'docker-image-name))

(defvar-local docker-image-history-image nil
  "Image name used by the current history buffer.")

(defvar-local docker-image-history-args nil
  "Arguments used by the current history buffer.")

(aio-defun docker-image-history-entries (image &rest args)
  "Return the docker image history data for `tabulated-list-entries'."
  (let* ((fmt (docker-utils-make-format-string docker-image-history-id-template docker-image-history-columns))
         (data (aio-await (docker-run-docker-async "image" "history" args (format "--format=\"%s\"" fmt) image)))
         (lines (s-split "\n" data t)))
    (-map (-partial #'docker-utils-parse docker-image-history-columns) lines)))

(aio-defun docker-image-history-refresh ()
  "Refresh the image history list."
  (docker-utils-refresh-entries
   (apply #'docker-image-history-entries docker-image-history-image docker-image-history-args)))

(defun docker-image-history-show (image &optional args)
  "Display the history of IMAGE, passing ARGS to \"docker image history\"."
  (let ((buffer (docker-utils-generate-new-buffer "docker-image-history" image)))
    (with-current-buffer buffer
      (docker-image-history-mode)
      (setq docker-image-history-image image)
      (setq docker-image-history-args args)
      (tablist-revert))
    (pop-to-buffer buffer)))

(defun docker-image-history-selection ()
  "Show image history for the selection."
  (interactive)
  (docker-utils-ensure-items)
  (let ((args (transient-args 'docker-image-history)))
    (--each (docker-utils-get-marked-items-ids)
      (docker-image-history-show it args))))

;;;###autoload (autoload 'docker-image-pull-one "docker-image" nil t)
(aio-defun docker-image-pull-one (name &optional all)
  "Pull the image named NAME.  If ALL is set, use \"-a\"."
  (interactive (list (docker-image-read-name) current-prefix-arg))
  (aio-await (docker-run-docker-async "pull" (when all "-a") name))
  (tablist-revert))

(defun docker-image-run-selection (command)
  "Run \"docker image run\" with COMMAND on the images selection."
  (interactive (list (docker-utils-read-string "Command: " 'docker-container-command)))
  (docker-utils-ensure-items)
  (--each (docker-utils-get-marked-items-ids)
    (docker-run-docker-async-with-buffer-interactive "container" "run" (transient-args 'docker-image-run) it command)))

(aio-defun docker-image-tag-selection ()
  "Tag images."
  (interactive)
  (docker-utils-ensure-items)
  (let* ((ids (docker-utils-get-marked-items-ids))
         (promises (--map (docker-run-docker-async "tag" it (docker-utils-read-string (format "Tag for %s: " it) 'docker-image-tag)) ids)))
    (aio-await (aio-all promises))
    (tablist-revert)))

(defun docker-image-read-dockerfile (prompt initial-input _history)
  "Read a Dockerfile with PROMPT and INITIAL-INPUT and return its local name.

Docker runs on the host of the file, where the tramp prefix means nothing.
INITIAL-INPUT is such a local name, on the host of `default-directory'."
  (let ((initial-input (and initial-input (concat (file-remote-p default-directory) initial-input))))
    (file-local-name (expand-file-name (read-file-name prompt nil nil t initial-input)))))

(defun docker-image-build-dockerfile (file)
  "Return the local name of FILE when it is named like a Dockerfile.

That is Dockerfile or Containerfile, with or without a suffix such as
Dockerfile.dev, or NAME.dockerfile, in any case."
  (let ((case-fold-search t))
    (when (string-match-p "\\`\\(?:\\(?:docker\\|container\\)file\\(?:\\..*\\)?\\|.+\\.dockerfile\\)\\'"
                          (file-name-nondirectory file))
      (file-local-name file))))

(defun docker-image-build-directory (directory args)
  "Run \"docker image build\" with ARGS on the context DIRECTORY.

The output streams into a buffer.  Docker runs on the host of DIRECTORY."
  (interactive (list (read-directory-name "Build context: " nil nil t)
                     (transient-args 'docker-image-build)))
  ;; Docker reads the files from disk, so offer to save them like `compile'.
  (save-some-buffers)
  (let ((default-directory (file-name-as-directory (expand-file-name directory))))
    (docker-run-docker-async-with-buffer-noninteractive "image" "build" args ".")))

(defun docker-image-mark-dangling ()
  "Mark only the dangling images listed in the current buffer."
  (interactive)
  (unless (derived-mode-p 'docker-image-mode)
    (user-error "Not in a docker images buffer"))
  (docker-utils-mark-dangling #'docker-image-dangling-p))

(aio-defun docker-image-default-runtime ()
  "Return a promise with the default runtime reported by docker."
  (s-trim (aio-await (docker-run-docker-async "info" "-f" "{{.DefaultRuntime}}"))))

(aio-defun docker-image-runtimes ()
  "Return a promise with the available runtimes, the default one first."
  (let ((default (aio-await (docker-image-default-runtime))))
    (--> (docker-run-docker-async "info" "-f" "'{{range $name, $_ := .Runtimes}}{{println $name}}{{end}}'")
         aio-await
         (s-split "\n" it t)
         ;; Remove alias for runc.
         (-remove (-partial #'s-starts-with-p "io.containerd") it)
         ;; Ensure that default is first.
         (remove default it)
         (cons default it))))

(defun docker-image-read-runtime (prompt initial-input history)
  "Read a docker runtime using PROMPT, INITIAL-INPUT and HISTORY."
  (completing-read prompt
                   (let ((runtimes (aio-wait-for (docker-image-runtimes))))
                     ;; Complete with the runtimes in the order given by
                     ;; `docker-image-runtimes' don't re-sort them. Some
                     ;; completion frameworks don't change the order but some
                     ;; (e.g. vertico) do by default. See
                     ;; [[info:elisp#Programmed Completion][Programmed
                     ;; Completion]].
                     (lambda (string predicate action)
                       (if (eq action 'metadata)
                           '(metadata
                             (display-sort-function . identity)
                             (cycle-sort-function . identity))
                         (complete-with-action action runtimes string predicate))))
                   nil
                   t
                   initial-input
                   history))

(docker-utils-define-transient-arguments docker-image-ls)

(transient-define-prefix docker-image-ls ()
  "Transient for listing images."
  :man-page "docker-image-ls"
  :value '("--all")
  ["Arguments"
   ("a" "All" "--all")
   ("d" "Dangling" "--filter=dangling=true")
   ("f" "Filter" "--filter " :class docker-option :multi-value repeat :history-key docker-image-filter)
   ("n" "Don't truncate" "--no-trunc")]
  ["Actions"
   ("l" "List" tablist-revert)])

(docker-utils-transient-define-prefix docker-image-history ()
  "Transient for showing image history."
  :man-page "docker-history"
  ["Arguments"
   ("n" "Don't truncate" "--no-trunc")
   ("r" "Raw sizes" "--human=false")]
  [:description docker-generic-action-description
   ("H" "History" docker-image-history-selection)])

(defclass docker-image-build-prefix (transient-prefix) nil)

(cl-defmethod transient-init-value ((obj docker-image-build-prefix))
  "Set the OBJ value, with the Dockerfile the current buffer visits."
  (cl-call-next-method)
  (-when-let (file (and buffer-file-name (docker-image-build-dockerfile buffer-file-name)))
    (oset obj value (cons (concat "--file " file)
                          (--remove (string-prefix-p "--file " it) (oref obj value))))))

;;;###autoload (autoload 'docker-image-build "docker-image" nil t)
(transient-define-prefix docker-image-build ()
  "Transient for building images."
  :man-page "docker-image-build"
  :class 'docker-image-build-prefix
  ;; Docker writes to a pty, so without plain progress BuildKit redraws its
  ;; progress with cursor moves, which a buffer that only appends cannot follow.
  :value '("--progress=plain")
  ["Arguments"
   ("P" "Plain progress" "--progress=plain")
   ("T" "Target" "--target " :class docker-option :history-key docker-image-build-target)
   ("b" "Build argument" "--build-arg " :class docker-option :multi-value repeat :history-key docker-image-build-arg)
   ("f" "File" "--file " docker-image-read-dockerfile :class docker-option)
   ("n" "No cache" "--no-cache")
   ("p" "Pull" "--pull")
   ("t" "Tag" "--tag " :class docker-option :multi-value repeat :history-key docker-image-tag)]
  ["Actions"
   ("B" "Build" docker-image-build-directory)])

(transient-define-prefix docker-image-pull ()
  "Transient for pulling images."
  :man-page "docker-image-pull"
  ["Arguments"
   ("a" "All" "-a")]
  [:description docker-generic-action-description
   ("F" "Pull selection" docker-generic-action)
   ("N" "Pull a new image" docker-image-pull-one)])

(docker-utils-transient-define-prefix docker-image-push ()
  "Transient for pushing images."
  :man-page "docker-image-push"
  [:description docker-generic-action-description
   ("P" "Push" docker-generic-action)])

(docker-utils-transient-define-prefix docker-image-rm ()
  "Transient for removing images."
  :man-page "docker-image-rm"
  ["Arguments"
   ("f" "Force" "-f")
   ("n" "Don't prune" "--no-prune")]
  [:description docker-generic-action-description
   ("D" "Remove" docker-generic-action-multiple-ids)])

(defclass docker-image-run-prefix (transient-prefix) nil)

(cl-defmethod transient-init-value ((obj docker-image-run-prefix))
  "Set the OBJ value from the docker run arguments.

See `docker-image-run-default-args' and `docker-image-run-custom-args'."
  (oset obj value
        (docker-utils-compute-args docker-image-run-default-args docker-image-run-custom-args)))

(docker-utils-transient-define-prefix docker-image-run ()
  "Transient for running images."
  :man-page "docker-image-run"
  :class 'docker-image-run-prefix
  ["Arguments"
   ("D" "With display" "-v=/tmp/.X11-unix:/tmp/.X11-unix -e DISPLAY")
   ("M" "Mount volume" "--mount " :class docker-option :multi-value repeat :history-key docker-container-mount)
   ("N" "Network" "--network " :class docker-option :multi-value repeat :history-key docker-container-network)
   ("P" "Privileged" "--privileged")
   ("T" "Synchronize time" "-v=/etc/localtime:/etc/localtime:ro")
   ("W" "Web ports" "-p=80:80 -p=443:443 -p=8080:8080")
   ("d" "Detach" "-d")
   ("e" docker-option-env)
   ("f" "Platform" "--platform " :class docker-option :history-key docker-container-platform)
   ("i" "Interactive" "-i")
   ("l" "Link" "--link " :class docker-option :multi-value repeat :history-key docker-container-link)
   ("m" docker-option-name)
   ("n" docker-option-entrypoint)
   ("o" "Read only" "--read-only")
   ("p" "Port" "-p " :class docker-option :multi-value repeat :history-key docker-container-port)
   ("r" "Remove container when it exits" "--rm")
   ("t" "TTY" "-t")
   ("u" docker-option-user)
   ("v" "Volume" "-v " :class docker-option :multi-value repeat :history-key docker-container-volume)
   ("w" docker-option-workdir)
   ("x" "Runtime" "--runtime " docker-image-read-runtime :class docker-option :history-key docker-container-runtime)]
  [:description docker-generic-action-description
   ("R" "Run" docker-image-run-selection)])

(transient-define-prefix docker-image-help ()
  "Help transient for docker images."
  ["Docker images help"
   ("B" "Build"         docker-image-build)
   ("D" "Remove"        docker-image-rm)
   ("F" "Pull"          docker-image-pull)
   ("H" "History"       docker-image-history)
   ("I" "Inspect"       docker-image-inspect)
   ("P" "Push"          docker-image-push)
   ("R" "Run"           docker-image-run)
   ("T" "Tag"           docker-image-tag-selection)
   ("d" "Mark Dangling" docker-image-mark-dangling)
   ("l" "List"          docker-image-ls)])

(defvar docker-image-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "?" 'docker-image-help)
    (define-key map "B" 'docker-image-build)
    (define-key map "D" 'docker-image-rm)
    (define-key map "F" 'docker-image-pull)
    (define-key map "H" 'docker-image-history)
    (define-key map "I" 'docker-image-inspect)
    (define-key map "P" 'docker-image-push)
    (define-key map "R" 'docker-image-run)
    (define-key map "T" 'docker-image-tag-selection)
    (define-key map "d" 'docker-image-mark-dangling)
    (define-key map "l" 'docker-image-ls)
    map)
  "Keymap for `docker-image-mode'.")

;;;###autoload (autoload 'docker-images "docker-image" nil t)
(defun docker-images ()
  "List docker images."
  (interactive)
  (docker-utils-pop-to-buffer "*docker-images*")
  (docker-image-mode)
  (tablist-revert))

(define-derived-mode docker-image-mode tabulated-list-mode "Images Menu"
  "Major mode for handling a list of docker images."
  (setq tabulated-list-format (docker-utils-columns-list-format docker-image-columns))
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key docker-image-default-sort-key)
  (add-hook 'tabulated-list-revert-hook 'docker-image-refresh nil t)
  (docker-utils-fit-columns)
  (tablist-minor-mode))

(define-derived-mode docker-image-history-mode tabulated-list-mode "Image History"
  "Major mode for handling docker image history."
  (setq tabulated-list-format (docker-utils-columns-list-format docker-image-history-columns))
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key docker-image-history-default-sort-key)
  (add-hook 'tabulated-list-revert-hook 'docker-image-history-refresh nil t)
  (docker-utils-fit-columns)
  (tablist-minor-mode))

(provide 'docker-image)

;;; docker-image.el ends here
