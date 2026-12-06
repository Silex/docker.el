;;; docker-image-test.el --- Tests for docker-image  -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for building images.

;;; Code:
(require 'ert)
(require 'docker-image)

(defun docker-image-test-build (directory)
  "Build DIRECTORY with stubbed docker and return (DEFAULT-DIRECTORY . ARGS)."
  (let (captured)
    (cl-letf (((symbol-function 'save-some-buffers) #'ignore)
              ((symbol-function 'docker-run-docker-async-with-buffer-noninteractive)
               (lambda (&rest args) (setq captured (cons default-directory args)))))
      (docker-image-build-directory directory '("--tag app" "--progress=plain")))
    captured))

(ert-deftest docker-image-test-build-runs-in-the-context ()
  (let ((default-directory "/srv/"))
    (should (equal (docker-image-test-build "app")
                   '("/srv/app/" "image" "build" ("--tag app" "--progress=plain") ".")))))

(ert-deftest docker-image-test-build-runs-on-the-host-of-the-context ()
  (let ((default-directory "/tmp/"))
    (should (equal (car (docker-image-test-build "/ssh:host:/srv/app/"))
                   "/ssh:host:/srv/app/"))))

(ert-deftest docker-image-test-read-dockerfile-returns-the-local-name ()
  (let ((default-directory "/ssh:host:/srv/app/")
        initial)
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (_prompt _dir _default _mustmatch input)
                 (setq initial input)
                 "/ssh:host:/srv/app/Dockerfile.dev")))
      (should (equal (docker-image-read-dockerfile "File: " "/srv/app/Dockerfile" nil)
                     "/srv/app/Dockerfile.dev"))
      (should (equal initial "/ssh:host:/srv/app/Dockerfile")))))

;;; docker-image-test.el ends here
