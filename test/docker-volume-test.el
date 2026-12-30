;;; docker-volume-test.el --- Tests for docker-volume  -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for opening volumes.

;;; Code:
(require 'ert)
(require 'docker-volume)
(require 'docker-test-helpers (expand-file-name "docker-test-helpers" (file-name-directory (or load-file-name buffer-file-name))))

(defun docker-volume-test-dired (directory)
  "Return the directory `docker-volume-dired' opens when called from DIRECTORY."
  (let (calls opened promise)
    (cl-letf (((symbol-function 'dired) (lambda (name) (setq opened name))))
      (docker-test-with-docker (lambda (_) "/var/lib/docker/volumes/data/_data\n") calls
        ;; The caller's binding has ended by the time the await resumes.
        (let ((default-directory directory))
          (setq promise (docker-volume-dired "data")))
        (aio-wait-for promise)))
    opened))

(ert-deftest docker-volume-test-dired-opens-a-local-volume-as-root ()
  (should (equal (docker-volume-test-dired "/tmp/") "/sudo::/var/lib/docker/volumes/data/_data")))

(ert-deftest docker-volume-test-dired-stays-on-the-remote-host ()
  (let ((tramp-default-proxies-alist nil))
    (docker-test-should-be-behind-hop (docker-volume-test-dired "/ssh:myhost:/srv/")
                                      "/ssh:myhost|" "/sudo:root@myhost:/var/lib/docker/volumes/data/_data")))

(provide 'docker-volume-test)

;;; docker-volume-test.el ends here
