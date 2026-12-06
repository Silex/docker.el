;;; docker-compose.el --- Interface to docker-compose  -*- lexical-binding: t -*-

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
(require 'crm)
(require 's)
(require 'aio)
(require 'dash)
(require 'json)
(require 'tablist)
(require 'transient)

(require 'docker-core)
(require 'docker-faces)
(require 'docker-group)
(require 'docker-utils)
(require 'docker-process)

(defgroup docker-compose nil
  "Docker compose customization group."
  :group 'docker)

(defcustom docker-compose-command "docker compose"
  "The `docker-compose' binary."
  :group 'docker-compose
  :type 'string)

(defun docker-compose-run-docker-compose-async (action &rest args)
  "Execute \"`docker-compose-command' ACTION ARGS\".

Return a promise with the results."
  (apply #'docker-run-async docker-compose-command (docker-compose-arguments) action args))

(defun docker-compose-run-docker-compose-async-with-buffer (action &rest args)
  "Execute \"`docker-compose-command' ACTION ARGS\".

Display the output in a new buffer."
  (apply #'docker-run-async-with-buffer-interactive docker-compose-command (docker-compose-arguments) action args))

(aio-defun docker-compose-services ()
  "Return the list of services."
  (s-split "\n" (aio-await (docker-compose-run-docker-compose-async "config" "--services")) t))

(aio-defun docker-compose-read-services-names ()
  "Read the services names."
  (completing-read-multiple "Services: " (aio-await (docker-compose-services))))

(aio-defun docker-compose-read-service-name ()
  "Read one service name."
  (completing-read "Service: " (aio-await (docker-compose-services))))

(defun docker-compose-read-project (prompt &optional initial-input history)
  "Read the `docker-compose' project with PROMPT, INITIAL-INPUT and HISTORY."
  (completing-read
   prompt
   ;; in docker compose v2, we can obtain the list of
   ;; projects with 'ls' argument
   (if (string-match-p "\\bdocker\\s-+compose\\b" docker-compose-command)
       (split-string
        (shell-command-to-string
         (concat docker-compose-command " ls" " --all" " -q"))
        "\n"
        t))
   nil nil initial-input history))

(defun docker-compose-read-log-level (prompt &optional initial-input history)
  "Read the `docker-compose' log level with PROMPT, INITIAL-INPUT and HISTORY."
  (completing-read prompt '(DEBUG INFO WARNING ERROR CRITICAL) nil nil initial-input history))

(defun docker-compose-read-directory (prompt &optional initial-input _history)
  "Wrapper around `read-directory-name' forwarding PROMPT and INITIAL-INPUT."
  (read-directory-name prompt nil nil t initial-input))

(defun docker-compose-read-files (prompt initial-input history &optional predicate)
  "Read file names separated by \"|\" with PROMPT, INITIAL-INPUT and HISTORY.
Only complete files matching PREDICATE, if non-nil."
  (let ((crm-separator docker-option-separator-regexp))
    (completing-read-multiple prompt #'read-file-name-internal predicate nil initial-input history)))

(defun docker-compose-read-environment-files (prompt &optional initial-input history)
  "Read environment files with PROMPT, INITIAL-INPUT and HISTORY."
  (docker-compose-read-files prompt initial-input history))

(defun docker-compose-read-compose-files (prompt &optional initial-input history)
  "Read compose files with PROMPT, INITIAL-INPUT and HISTORY."
  (docker-compose-read-files prompt initial-input history
                             (lambda (file) (or (directory-name-p file) (string-match-p "\\.ya?ml\\'" file)))))

(aio-defun docker-compose-run-action-for-services (action args services)
  "Run \"docker-compose ACTION ARGS SERVICES\".

SERVICES is read from the user when it is nil."
  (interactive (list
                (-last-item (s-split "-" (symbol-name transient-current-command)))
                (transient-args transient-current-command)
                nil))
  (let ((services (or services (aio-await (docker-compose-read-services-names)))))
    (docker-compose-run-docker-compose-async-with-buffer action args services)))

(define-obsolete-function-alias 'docker-compose-run-action-for-one-service
  'docker-compose-run-action-for-services "2.6.0")

(defun docker-compose-run-action-for-all-services (action args)
  "Run \"docker-compose ACTION ARGS\"."
  (interactive (list
                (-last-item (s-split "-" (symbol-name transient-current-command)))
                (transient-args transient-current-command)))
  (docker-compose-run-docker-compose-async-with-buffer action args))

(aio-defun docker-compose-run-action-with-command (action args service command)
  "Run \"docker-compose ACTION ARGS SERVICE COMMAND\".

SERVICE is read from the user when it is nil."
  (interactive (list
                (-last-item (s-split "-" (symbol-name transient-current-command)))
                (transient-args transient-current-command)
                nil
                (docker-utils-read-string "Command: " 'docker-container-command)))
  (let ((service (or service (aio-await (docker-compose-read-service-name)))))
    (docker-compose-run-docker-compose-async-with-buffer action args service command)))

(transient-define-prefix docker-compose-build ()
  "Transient for \"docker-compose build\"."
  :man-page "docker-compose build"
  ["Arguments"
   ("b" "Build argument" "--build-arg " :class docker-option :multi-value repeat :history-key docker-compose-build-arg)
   ("c" "Compress build context" "--compress")
   ("f" "Always remove intermediate containers" "--force-rm")
   ("m" "Memory limit" "--memory " transient-read-number-N0 :class docker-option)
   ("n" "Do not use cache" "--no-cache")
   ("p" "Attempt to pull a newer version of the image" "--pull")
   ("r" "Build images in parallel" "--parallel")]
  ["Actions"
   ("B" "Build" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-config ()
  "Transient for \"docker-compose config\"."
  :man-page "docker-compose config"
  ["Arguments"

   ("r" "Pin image tags to digests" "--resolve-image-digests")
   ("s" "Print the service names" "--services")
   ("v" "Print the volume names" "--volumes")]
  ["Actions"
   ("V" "Config" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-create ()
  "Transient for \"docker-compose create\"."
  :man-page "docker-compose create"
  ["Arguments"
   ("b" "Build" "--build")
   ("f" "Force recreate" "--force-recreate")
   ("n" "No recreate" "--no-recreate")]
  ["Actions"
   ("C" "Create" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-down ()
  "Transient for \"docker-compose down\"."
  :man-page "docker-compose down"
  ["Arguments"
   ("o" "Remove orphans" "--remove-orphans")
   ("t" docker-option-timeout)
   ("v" "Remove volumes" "--volumes")]
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("W" "Down" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("W" "Down" docker-compose-run-action-for-projects)])

(transient-define-prefix docker-compose-exec ()
  "Transient for \"docker-compose exec\"."
  :man-page "docker-compose exec"
  ["Arguments"
   ("P" "Privileged" "--privileged")
   ("T" "Disable pseudo-tty" "-T")
   ("d" "Detach" "-d")
   ("e" docker-option-env)
   ("u" docker-option-user)
   ("w" docker-option-workdir)]
  ["Actions"
   ("E" "Exec" docker-compose-run-action-with-command)])

(transient-define-prefix docker-compose-logs ()
  "Transient for \"docker-compose logs\"."
  :man-page "docker-compose logs"
  ["Arguments"
   ("T" docker-option-tail)
   ("f" "Follow" "--follow")
   ("n" "No color" "--no-color")
   ("t" "Timestamps" "--timestamps")]
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("L" "Logs" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("L" "Logs" docker-compose-run-action-with-buffer-for-projects)])

(transient-define-prefix docker-compose-pull ()
  "Transient for \"docker-compose pull\"."
  :man-page "docker-compose pull"
  ["Arguments"
   ("d" "Include dependencies" "--include-deps")
   ("i" "Ignore pull failures" "--ignore-pull-failures")
   ("n" "No parallel" "--no-parallel")]
  ["Actions"
   ("F" "Pull" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-push ()
  "Transient for \"docker-compose push\"."
  :man-page "docker-compose push"
  ["Arguments"
   ("i" "Ignore push failures" "--ignore-push-failures")]
  ["Actions"
   ("P" "Push" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-restart ()
  "Transient for \"docker-compose restart\"."
  :man-page "docker-compose restart"
  ["Arguments"
   ("t" docker-option-timeout)]
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("T" "Restart" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("T" "Restart" docker-compose-run-action-for-projects)])

(transient-define-prefix docker-compose-rm ()
  "Transient for \"docker-compose rm\"."
  :man-page "docker-compose rm"
  ["Arguments"
   ("f" "Force" "--force")
   ("s" "Stop" "--stop")
   ("v" "Remove anonymous volumes" "-v")]
  ["Actions"
   ("D" "Remove" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-run ()
  "Transient for \"docker-compose run\"."
  :man-page "docker-compose run"
  :value '("--rm")
  ["Arguments"
   ("E" docker-option-entrypoint)
   ("N" docker-option-name)
   ("T" "Disable pseudo-tty" "-T")
   ("d" "Detach" "-d")
   ("e" docker-option-env)
   ("l" "Label" "--label " :class docker-option :multi-value repeat :history-key docker-container-label)
   ("n" "No deps" "--no-deps")
   ("r" "Remove container when it exits" "--rm")
   ("s" "Enable services ports" "--service-ports")
   ("u" docker-option-user)
   ("w" docker-option-workdir)]
  ["Actions"
   ("R" "Run" docker-compose-run-action-with-command)])

(transient-define-prefix docker-compose-start ()
  "Transient for \"docker-compose start\"."
  :man-page "docker-compose start"
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("S" "Start" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("S" "Start" docker-compose-run-action-for-projects)])

(transient-define-prefix docker-compose-stop ()
  "Transient for \"docker-compose stop\"."
  :man-page "docker-compose stop"
  ["Arguments"
   ("t" docker-option-timeout)]
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("O" "Stop" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("O" "Stop" docker-compose-run-action-for-projects)])

(transient-define-prefix docker-compose-up ()
  "Transient for \"docker-compose up\"."
  :man-page "docker-compose up"
  ["Arguments"
   ("b" "Build" "--build")
   ("c" "Scale SERVICE=NUM" "--scale " :class docker-option :multi-value repeat :history-key docker-compose-scale)
   ("d" "Detach" "-d")
   ("f" "Force recreate" "--force-recreate")
   ("n" "No deps" "--no-deps")
   ("q" "Quiet pull" "--quiet-pull")
   ("r" "Remove orphans" "--remove-orphans")
   ("t" docker-option-timeout)]
  ["Actions"
   ("U" "Up" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)])

(transient-define-prefix docker-compose-pause ()
  "Transient for \"docker-compose pause\"."
  :man-page "docker-compose pause"
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("Z" "Pause" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("Z" "Pause" docker-compose-run-action-for-projects)])

(transient-define-prefix docker-compose-unpause ()
  "Transient for \"docker-compose unpause\"."
  :man-page "docker-compose unpause"
  ["Actions"
   :if-not-derived docker-compose-project-mode
   ("N" "Unpause" docker-compose-run-action-for-services)
   ("A" "All services" docker-compose-run-action-for-all-services)]
  [:description docker-generic-action-description
   :if-derived docker-compose-project-mode
   ("N" "Unpause" docker-compose-run-action-for-projects)])

(docker-utils-define-transient-arguments docker-compose)

;;;###autoload (autoload 'docker-compose "docker-compose" nil t)
(transient-define-prefix docker-compose ()
  "Transient for docker-compose."
  :man-page "docker-compose"
  ["Arguments"
   ("a" "No ANSI" "--no-ansi")
   ("c" "Compatibility" "--compatibility")
   ("d" "Project directory" "--project-directory " docker-compose-read-directory :class docker-option)
   ("e" "Environment file" "--env-file " docker-compose-read-environment-files :class docker-option :multi-value repeat)
   ("f" "Compose file" "--file " docker-compose-read-compose-files :class docker-option :multi-value repeat)
   ("h" docker-option-host)
   ("l" "Log level" "--log-level " docker-compose-read-log-level :class docker-option)
   ("p" "Project name" "--project-name " docker-compose-read-project :class docker-option)
   ("r" "Profile" "--profile " :class docker-option :multi-value repeat :history-key docker-compose-profile)
   ("v" "Verbose" "--verbose")]
  [["Images"
    ("B" "Build"      docker-compose-build)
    ("F" "Pull"       docker-compose-pull)
    ("P" "Push"       docker-compose-push)]
   ["Containers"
    ("C" "Create"     docker-compose-create)
    ("D" "Remove"     docker-compose-rm)
    ("Z" "Pause"      docker-compose-pause)
    ("N" "Unpause"    docker-compose-unpause)
    ("U" "Up"         docker-compose-up)
    ("W" "Down"       docker-compose-down)]
   ["State"
    ("O" "Stop"       docker-compose-stop)
    ("S" "Start"      docker-compose-start)
    ("T" "Restart"    docker-compose-restart)]
   ["Other"
    ("E" "Exec"       docker-compose-exec)
    ("L" "Logs"       docker-compose-logs)
    ("R" "Run"        docker-compose-run)
    ("V" "Config"     docker-compose-config)]])

;;; Projects

(defconst docker-compose-project-columns
  '((:name "Name" :width nil :sort nil)
    (:name "Status" :width nil :sort nil)
    (:name "Config files" :width nil :sort nil))
  "Column specification for compose projects.

\"docker compose ls\" takes no Go template, so the columns are fixed.")

(defun docker-compose-project-status-face (status)
  "Return the face of a project STATUS, such as \"exited(1), running(2)\".

A project with a running container is up, one whose containers all exited is
down."
  (cond
   ((s-contains-p "running" status) 'docker-face-status-up)
   ((string-match-p "\\`exited([0-9]+)\\'" status) 'docker-face-status-down)
   (t 'docker-face-status-other)))

(aio-defun docker-compose-project-entries (&rest args)
  "Return the compose projects data for `tabulated-list-entries'.

ARGS are passed to \"docker compose ls\"."
  (let ((data (aio-await (docker-compose-run-docker-compose-async "ls" args "--format" "json"))))
    (--map (let-alist it
             (list .Name (vector .Name
                                 (propertize .Status 'font-lock-face (docker-compose-project-status-face .Status))
                                 .ConfigFiles)))
           (json-read-from-string data))))

(aio-defun docker-compose-project-update-status-async ()
  "Write the status to `docker-status-strings'."
  (plist-put docker-status-strings :compose-projects "Projects")
  (when (or (eq docker-show-status t) (and (eq docker-show-status 'local-only) (not (file-remote-p default-directory))))
    (let* ((entries (aio-await (docker-compose-project-entries (docker-compose-project-ls-arguments))))
           (running (--count (eq (docker-compose-project-status-face (aref (cadr it) 1)) 'docker-face-status-up)
                             entries)))
      (plist-put docker-status-strings
                 :compose-projects
                 (format "Projects (%s total, %s running)"
                         (length entries)
                         (propertize (number-to-string running) 'face 'docker-face-status-up)))
      (transient--redisplay))))

(add-hook 'docker-open-hook #'docker-compose-project-update-status-async)

(aio-defun docker-compose-project-refresh ()
  "Refresh the compose projects list."
  (docker-utils-refresh-entries
   (docker-compose-project-entries (docker-compose-project-ls-arguments))))

(docker-utils-define-transient-arguments docker-compose-project-ls)

(transient-define-prefix docker-compose-project-ls ()
  "Transient for listing compose projects."
  :man-page "docker-compose ls"
  :value '("--all")
  ["Arguments"
   ("a" "All" "--all")
   ("f" "Filter" "--filter " :class docker-option :multi-value repeat :history-key docker-compose-project-filter)]
  ["Actions"
   ("l" "List" tablist-revert)])

(defconst docker-compose-project-selecting-arguments
  '("--file " "--project-name " "--project-directory " "--env-file " "--profile ")
  "Arguments of the `docker-compose' transient that choose the project.

The actions on listed projects choose it with \"--project-name\" instead.")

(defun docker-compose-project-arguments ()
  "Return the `docker-compose' arguments that do not choose the project."
  (-remove (lambda (arg)
             (--some (string-prefix-p it arg) docker-compose-project-selecting-arguments))
           (docker-compose-arguments)))

(defun docker-compose-project-run (runner action args)
  "Run \"`docker-compose-command' ACTION ARGS\" on each marked project.

RUNNER is `docker-run-async' or one of its variants.  Return the list of
its results."
  (--map (funcall runner docker-compose-command (docker-compose-project-arguments)
                  "--project-name" it action args)
         (docker-utils-get-marked-items-ids)))

(defun docker-compose-project-read-action ()
  "Return the action of the current transient and its arguments, as a list.

Signal an error when no project is listed."
  ;; Checked here rather than in the async command, where the error would
  ;; only reject a promise that nobody reads.
  (docker-utils-ensure-items)
  (list (-last-item (s-split "-" (symbol-name transient-current-command)))
        (transient-args transient-current-command)))

(aio-defun docker-compose-run-action-for-projects (action args)
  "Run \"`docker-compose-command' ACTION ARGS\" on the marked projects.

The list is refreshed once every project is done."
  (interactive (docker-compose-project-read-action))
  (let ((buffer (current-buffer)))
    (aio-await (aio-all (docker-compose-project-run #'docker-run-async action args)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tablist-revert)))))

(defun docker-compose-run-action-with-buffer-for-projects (action args)
  "Run \"`docker-compose-command' ACTION ARGS\" on the marked projects.

Each project gets its own interactive buffer."
  (interactive (docker-compose-project-read-action))
  (docker-compose-project-run #'docker-run-async-with-buffer-interactive action args))

(transient-define-prefix docker-compose-project-help ()
  "Help transient for compose projects."
  ["Compose projects help"
   ("L" "Logs"    docker-compose-logs)
   ("N" "Unpause" docker-compose-unpause)
   ("O" "Stop"    docker-compose-stop)
   ("S" "Start"   docker-compose-start)
   ("T" "Restart" docker-compose-restart)
   ("W" "Down"    docker-compose-down)
   ("Z" "Pause"   docker-compose-pause)
   ("l" "List"    docker-compose-project-ls)])

(defvar docker-compose-project-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "?" 'docker-compose-project-help)
    (define-key map "L" 'docker-compose-logs)
    (define-key map "N" 'docker-compose-unpause)
    (define-key map "O" 'docker-compose-stop)
    (define-key map "S" 'docker-compose-start)
    (define-key map "T" 'docker-compose-restart)
    (define-key map "W" 'docker-compose-down)
    (define-key map "Z" 'docker-compose-pause)
    (define-key map "l" 'docker-compose-project-ls)
    map)
  "Keymap for `docker-compose-project-mode'.")

;;;###autoload (autoload 'docker-compose-projects "docker-compose" nil t)
(defun docker-compose-projects ()
  "List compose projects."
  (interactive)
  (docker-utils-pop-to-buffer "*docker-compose-projects*")
  (docker-compose-project-mode)
  (tablist-revert))

(define-derived-mode docker-compose-project-mode tabulated-list-mode "Compose Projects Menu"
  "Major mode for handling a list of compose projects."
  (setq tabulated-list-format (docker-utils-columns-list-format docker-compose-project-columns))
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Name" . nil))
  (add-hook 'tabulated-list-revert-hook 'docker-compose-project-refresh nil t)
  (docker-utils-fit-columns)
  (tablist-minor-mode))

(provide 'docker-compose)

;;; docker-compose.el ends here
