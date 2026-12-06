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

(ert-deftest docker-image-test-build-dockerfile-names ()
  (dolist (name '("Dockerfile" "Dockerfile.dev" "Containerfile" "app.dockerfile" "app.Dockerfile" "dockerfile"))
    (should (equal (docker-image-build-dockerfile (concat "/srv/app/" name)) (concat "/srv/app/" name))))
  (dolist (name '("main.el" "Dockerfiles" "dockerfile-mode.el" ".dockerfile"))
    (should-not (docker-image-build-dockerfile (concat "/srv/app/" name)))))

(ert-deftest docker-image-test-build-dockerfile-is-the-local-name ()
  (should (equal (docker-image-build-dockerfile "/ssh:host:/srv/app/Dockerfile") "/srv/app/Dockerfile")))

(defun docker-image-test-build-value (file)
  "Return the initial value of the build transient in a buffer visiting FILE."
  (let ((transient-values nil)
        (prefix (clone (get 'docker-image-build 'transient--prefix))))
    (with-temp-buffer
      (setq buffer-file-name file)
      (transient-init-value prefix)
      (set-buffer-modified-p nil))
    (oref prefix value)))

(ert-deftest docker-image-test-build-presets-the-visited-dockerfile ()
  (should (equal (docker-image-test-build-value "/srv/app/Dockerfile.dev")
                 '("--file /srv/app/Dockerfile.dev" "--progress=plain"))))

(ert-deftest docker-image-test-build-leaves-other-buffers-alone ()
  (should (equal (docker-image-test-build-value "/srv/app/main.el") '("--progress=plain")))
  (should (equal (docker-image-test-build-value nil) '("--progress=plain"))))

;;; docker-image-test.el ends here
