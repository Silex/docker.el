;;; docker-test-helpers.el --- Helpers shared by the docker.el tests  -*- lexical-binding: t -*-

;;; Commentary:

;; Helpers used by more than one test file.

;;; Code:
(require 'aio)
(require 'cl-lib)
(require 'dash)
(require 'ert)
(require 'tablist)
(require 'tramp)

(defun docker-test-resolved (value)
  "Return a promise already resolved with VALUE."
  (let ((promise (aio-promise)))
    (aio-resolve promise (lambda () value))
    promise))

(defmacro docker-test-with-docker (reply calls &rest body)
  "Run BODY with `docker-run-docker-async' stubbed.

The stub flattens the arguments of each call, pushes them onto the list
variable CALLS and resolves to the string the function REPLY returns for
them."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'docker-run-docker-async)
              (lambda (&rest args)
                (let ((flat (-flatten args)))
                  (push flat ,calls)
                  (docker-test-resolved (funcall ,reply flat))))))
     ,@body))

(defun docker-test-should-be-behind-hop (file hop name)
  "Check that FILE is the tramp file NAME reached through the ad-hoc HOP.

HOP is a single hop such as \"/ssh:myhost|\" and NAME a file name such as
\"/sudo:root@myhost:/srv/\".  Tramp 2.6.0, in Emacs 29.1, leaves ad-hoc hops
out of file names and routes through them with `tramp-default-proxies-alist',
so there FILE must be NAME and HOP must be registered as a proxy."
  (if (string-prefix-p "2.6.0." tramp-version)
      (progn
        (should (equal file name))
        (should (member (concat (substring hop 0 -1) ":") (mapcar #'caddr tramp-default-proxies-alist))))
    (should (equal file (concat hop (substring name 1))))))

;; Marks are read from the buffer, since `tablist-get-marked-items' returns the
;; entry at point when nothing is marked.
(defun docker-test-marked-ids ()
  "Return the ids of the entries marked in the current list buffer."
  (save-excursion
    (goto-char (point-min))
    (let (ids)
      (while (not (eobp))
        (when (eq (char-after) tablist-marker-char)
          (push (tabulated-list-get-id) ids))
        (forward-line))
      (nreverse ids))))

(provide 'docker-test-helpers)

;;; docker-test-helpers.el ends here
