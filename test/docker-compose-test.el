;;; docker-compose-test.el --- Tests for docker-compose  -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for the action helpers in `docker-compose'.

;;; Code:
(require 'ert)
(require 'docker-compose)

(defun docker-compose-test-resolved (value)
  "Return a promise already resolved with VALUE."
  (let ((promise (aio-promise)))
    (aio-resolve promise (lambda () value))
    promise))

(ert-deftest docker-compose-test-run-action-uses-the-given-services ()
  (let (ran prompted)
    (cl-letf (((symbol-function 'docker-compose-read-services-names)
               (lambda () (setq prompted t) (docker-compose-test-resolved '("db"))))
              ((symbol-function 'docker-compose-run-docker-compose-async-with-buffer)
               (lambda (&rest args) (setq ran args))))
      (aio-wait-for (docker-compose-run-action-for-services "up" '("-d") '("web"))))
    (should (equal ran '("up" ("-d") ("web"))))
    (should-not prompted)))

(ert-deftest docker-compose-test-run-action-reads-the-services-when-absent ()
  (let (ran)
    (cl-letf (((symbol-function 'docker-compose-read-services-names)
               (lambda () (docker-compose-test-resolved '("db"))))
              ((symbol-function 'docker-compose-run-docker-compose-async-with-buffer)
               (lambda (&rest args) (setq ran args))))
      (aio-wait-for (docker-compose-run-action-for-services "up" '("-d") nil)))
    (should (equal ran '("up" ("-d") ("db"))))))

(ert-deftest docker-compose-test-run-action-with-command-uses-the-given-service ()
  (let (ran prompted)
    (cl-letf (((symbol-function 'docker-compose-read-service-name)
               (lambda () (setq prompted t) (docker-compose-test-resolved "db")))
              ((symbol-function 'docker-compose-run-docker-compose-async-with-buffer)
               (lambda (&rest args) (setq ran args))))
      (aio-wait-for (docker-compose-run-action-with-command "run" nil "web" "ls")))
    (should (equal ran '("run" nil "web" "ls")))
    (should-not prompted)))

(ert-deftest docker-compose-test-one-service-alias-is-obsolete ()
  (should (eq (indirect-function 'docker-compose-run-action-for-one-service)
              (indirect-function 'docker-compose-run-action-for-services)))
  (should (get 'docker-compose-run-action-for-one-service 'byte-obsolete-info)))

(ert-deftest docker-compose-test-services-do-not-discard-stderr ()
  (let (args)
    (cl-letf (((symbol-function 'docker-compose-run-docker-compose-async)
               (lambda (&rest rest)
                 (setq args rest)
                 (docker-compose-test-resolved "web\ndb\n"))))
      (should (equal (aio-wait-for (docker-compose-services)) '("web" "db"))))
    (should (equal args '("config" "--services")))))

(ert-deftest docker-compose-test-success-warnings-are-not-services ()
  (let ((docker-compose-command
         "sh -c 'printf \"WARN unset HELLO\\n\" >&2; printf \"web\\ndb\\n\"' --")
        (docker-show-messages nil))
    (should (equal (aio-wait-for (docker-compose-services)) '("web" "db")))))

(ert-deftest docker-compose-test-project-entries ()
  (let (args)
    (cl-letf (((symbol-function 'docker-compose-run-docker-compose-async)
               (lambda (&rest rest)
                 (setq args rest)
                 (docker-compose-test-resolved
                  "[{\"Name\":\"web\",\"Status\":\"running(2)\",\"ConfigFiles\":\"/srv/web/compose.yml\"},{\"Name\":\"db\",\"Status\":\"exited(1)\",\"ConfigFiles\":\"/srv/db/a.yml,/srv/db/b.yml\"}]\n"))))
      (should (equal (aio-wait-for (docker-compose-project-entries "--all"))
                     '(("web" ["web" "running(2)" "/srv/web/compose.yml"])
                       ("db" ["db" "exited(1)" "/srv/db/a.yml,/srv/db/b.yml"])))))
    (should (equal args '("ls" ("--all") "--format" "json")))))

(ert-deftest docker-compose-test-project-entries-color-the-status ()
  (cl-letf (((symbol-function 'docker-compose-run-docker-compose-async)
             (lambda (&rest _)
               (docker-compose-test-resolved
                "[{\"Name\":\"web\",\"Status\":\"exited(1), running(1)\"},{\"Name\":\"db\",\"Status\":\"exited(2)\"},{\"Name\":\"api\",\"Status\":\"paused(1)\"}]\n"))))
    (should (equal (--map (get-text-property 0 'font-lock-face (aref (cadr it) 1))
                          (aio-wait-for (docker-compose-project-entries)))
                   '(docker-face-status-up docker-face-status-down docker-face-status-other)))))

(ert-deftest docker-compose-test-project-entries-when-none ()
  (cl-letf (((symbol-function 'docker-compose-run-docker-compose-async)
             (lambda (&rest _) (docker-compose-test-resolved "[]\n"))))
    (should-not (aio-wait-for (docker-compose-project-entries)))))

(ert-deftest docker-compose-test-project-status ()
  (let ((docker-show-status t)
        (docker-status-strings (list :compose-projects "")))
    (cl-letf (((symbol-function 'docker-compose-project-ls-arguments) (lambda () '("--all")))
              ((symbol-function 'transient--redisplay) #'ignore)
              ((symbol-function 'docker-compose-run-docker-compose-async)
               (lambda (&rest _)
                 (docker-compose-test-resolved
                  "[{\"Name\":\"web\",\"Status\":\"running(2)\"},{\"Name\":\"api\",\"Status\":\"exited(1), running(1)\"},{\"Name\":\"db\",\"Status\":\"exited(1)\"}]"))))
      (aio-wait-for (docker-compose-project-update-status-async)))
    (should (equal (plist-get docker-status-strings :compose-projects) "Projects (3 total, 2 running)"))))

(ert-deftest docker-compose-test-project-status-colors-the-running-count ()
  (let ((docker-show-status t)
        (docker-status-strings (list :compose-projects "")))
    (cl-letf (((symbol-function 'docker-compose-project-ls-arguments) (lambda () '("--all")))
              ((symbol-function 'transient--redisplay) #'ignore)
              ((symbol-function 'docker-compose-run-docker-compose-async)
               (lambda (&rest _) (docker-compose-test-resolved "[{\"Name\":\"web\",\"Status\":\"running(2)\"}]"))))
      (aio-wait-for (docker-compose-project-update-status-async)))
    (let ((status (plist-get docker-status-strings :compose-projects)))
      (should (eq (get-text-property (string-match "[0-9]+ running" status) 'face status)
                  'docker-face-status-up)))))

(ert-deftest docker-compose-test-project-arguments-drop-the-project-choice ()
  (cl-letf (((symbol-function 'docker-compose-arguments)
             (lambda () '("--file a.yml" "--file b.yml" "--host tcp://box:2375" "--project-name web"
                          "--project-directory /srv/web" "--env-file .env" "--profile debug" "--verbose"))))
    (should (equal (docker-compose-project-arguments) '("--host tcp://box:2375" "--verbose")))))

(ert-deftest docker-compose-test-run-action-for-projects ()
  (let (ran reverted-in)
    (with-temp-buffer
      (let ((buffer (current-buffer)))
        (cl-letf (((symbol-function 'docker-utils-get-marked-items-ids) (lambda () '("web" "db")))
                  ((symbol-function 'docker-compose-arguments) (lambda () '("--file a.yml" "--verbose")))
                  ((symbol-function 'docker-run-async)
                   (lambda (&rest args) (push args ran) (docker-compose-test-resolved "")))
                  ((symbol-function 'tablist-revert) (lambda () (setq reverted-in (current-buffer)))))
          (aio-wait-for (docker-compose-run-action-for-projects "stop" '("-t 5"))))
        (should (eq reverted-in buffer))))
    (should (equal (reverse ran)
                   `((,docker-compose-command ("--verbose") "--project-name" "web" "stop" ("-t 5"))
                     (,docker-compose-command ("--verbose") "--project-name" "db" "stop" ("-t 5")))))))

(ert-deftest docker-compose-test-run-action-with-buffer-for-projects ()
  (let (ran)
    (cl-letf (((symbol-function 'docker-utils-get-marked-items-ids) (lambda () '("web" "db")))
              ((symbol-function 'docker-compose-arguments) (lambda () nil))
              ((symbol-function 'docker-run-async-with-buffer-interactive)
               (lambda (&rest args) (push args ran))))
      (docker-compose-run-action-with-buffer-for-projects "logs" '("--follow")))
    (should (equal (reverse ran)
                   `((,docker-compose-command nil "--project-name" "web" "logs" ("--follow"))
                     (,docker-compose-command nil "--project-name" "db" "logs" ("--follow")))))))

(ert-deftest docker-compose-test-project-action-needs-a-project ()
  (cl-letf (((symbol-function 'docker-utils-get-marked-items-ids) #'ignore))
    (should-error (docker-compose-project-read-action) :type 'user-error)))

(provide 'docker-compose-test)

;;; docker-compose-test.el ends here
