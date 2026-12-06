;;; docker-image-test.el --- Tests for docker-image  -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for listing and building images.

;;; Code:
(require 'ert)
(require 'docker-image)
(require 'docker-test-helpers (expand-file-name "docker-test-helpers" (file-name-directory (or load-file-name buffer-file-name))))

(defconst docker-image-test-rows
  (concat "[[\"<none>\",\"<none>\",\"aaa\"],\"<none>\",\"<none>\"]\n"
          "[[\"app\",\"<none>\",\"bbb\"],\"app\",\"<none>\"]\n"
          "[[\"app\",\"1.0\",\"ccc\"],\"app\",\"1.0\"]\n")
  "Rows of `docker image ls': dangling, kept by its digest, tagged.")

(defun docker-image-test-list (&rest args)
  "List images with ARGS from stubbed rows; return (ENTRIES . CALLS)."
  (let ((docker-image-columns
         '((:name "Repository" :width nil :template "{{ json .Repository }}" :sort nil :format nil)
           (:name "Tag" :width nil :template "{{ json .Tag }}" :sort nil :format nil)))
        calls)
    (docker-test-with-docker (lambda (_) docker-image-test-rows) calls
      (cons (aio-wait-for (docker-image-entries-propertized args)) calls))))

(ert-deftest docker-image-test-list-runs-one-query ()
  (should (= (length (cdr (docker-image-test-list))) 1)))

(ert-deftest docker-image-test-status-counts-the-default-list-of-every-image ()
  (let ((docker-show-status t)
        (docker-status-strings (list :images nil))
        (transient-history nil)
        (docker-image-columns
         '((:name "Repository" :width nil :template "{{ json .Repository }}" :sort nil :format nil)))
        calls)
    (cl-letf (((symbol-function 'transient--redisplay) #'ignore))
      (docker-test-with-docker (lambda (_) docker-image-test-rows) calls
        (aio-wait-for (docker-image-update-status-async))))
    (should (equal (length calls) 1))
    (should (member "--all" (car calls)))
    (should (equal (substring-no-properties (plist-get docker-status-strings :images))
                   "Images (3 total, 1 dangling)"))))

(ert-deftest docker-image-test-list-marks-images-without-name-or-tag ()
  (let ((entries (car (docker-image-test-list))))
    (should (equal (-map #'car entries) '("aaa" "bbb" "app:1.0")))
    (should (equal (--map (and (docker-image-dangling-p (car it)) t) entries) '(t nil nil)))
    (should (eq (get-text-property 0 'font-lock-face (aref (cadr (car entries)) 0))
                'docker-face-dangling))))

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
