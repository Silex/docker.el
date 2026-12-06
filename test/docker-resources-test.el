;;; docker-resources-test.el --- Tests for the resource entry helpers  -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for the dangling and active markers each resource puts on its entries.

;;; Code:
(require 'ert)
(require 'docker-compose)
(require 'docker-container)
(require 'docker-context)
(require 'docker-image)
(require 'docker-network)
(require 'docker-volume)
(require 'docker-test-helpers (expand-file-name "docker-test-helpers" (file-name-directory (or load-file-name buffer-file-name))))

(defun docker-resources-test-entry ()
  "Return a fresh unpropertized entry."
  (list "abcdef" (vector "alpine" "latest")))

(ert-deftest docker-resources-test-set-dangling-marks-the-id ()
  (dolist (entry '((docker-image-entry-set-dangling . docker-image-dangling)
                   (docker-network-entry-set-dangling . docker-network-dangling)
                   (docker-volume-entry-set-dangling . docker-volume-dangling)))
    (let ((marked (funcall (car entry) (docker-resources-test-entry))))
      (should (get-text-property 0 (cdr entry) (car marked))))))

(ert-deftest docker-resources-test-set-dangling-fontifies-the-columns ()
  (dolist (setter '(docker-image-entry-set-dangling
                    docker-network-entry-set-dangling
                    docker-volume-entry-set-dangling))
    (let ((marked (funcall setter (docker-resources-test-entry))))
      (should (equal (get-text-property 0 'font-lock-face (aref (cadr marked) 0))
                     'docker-face-dangling))
      (should (equal (get-text-property 0 'font-lock-face (aref (cadr marked) 1))
                     'docker-face-dangling)))))

(ert-deftest docker-resources-test-dangling-p ()
  (dolist (entry '((docker-image-entry-set-dangling . docker-image-dangling-p)
                   (docker-network-entry-set-dangling . docker-network-dangling-p)
                   (docker-volume-entry-set-dangling . docker-volume-dangling-p)))
    (should (funcall (cdr entry) (car (funcall (car entry) (docker-resources-test-entry)))))
    (should-not (funcall (cdr entry) "abcdef"))))

(ert-deftest docker-resources-test-context-set-active ()
  (let ((marked (docker-context-entry-set-active (docker-resources-test-entry))))
    (should (get-text-property 0 'docker-context-active (car marked)))
    (should (equal (get-text-property 0 'font-lock-face (aref (cadr marked) 0))
                   'docker-face-active))))

(ert-deftest docker-resources-test-context-list-reads-the-active-one-from-its-row ()
  (let ((docker-context-columns
         '((:name "Name" :width nil :template "{{ json .Name }}" :sort nil :format nil)))
        calls entries)
    (docker-test-with-docker
        (lambda (_) "[[\"default\",false],\"default\"]\n[[\"remote\",true],\"remote\"]\n")
        calls
      (setq entries (aio-wait-for (docker-context-entries-propertized))))
    (should (= (length calls) 1))
    (should (equal (-map #'car entries) '("default" "remote")))
    (should (equal (--map (and (get-text-property 0 'docker-context-active (car it)) t) entries)
                   '(nil t)))
    (should (eq (get-text-property 0 'font-lock-face (aref (cadr (nth 1 entries)) 0))
                'docker-face-active))))

(ert-deftest docker-resources-test-dangling-query-runs-alongside-the-list ()
  (dolist (entry '((docker-network-entries-propertized . docker-network-dangling-p)
                   (docker-volume-entries-propertized . docker-volume-dangling-p)))
    (let (calls entries)
      (cl-letf (((symbol-function 'docker-run-docker-async)
                 (lambda (&rest args)
                   (let ((promise (aio-promise)))
                     (push (cons (-flatten args) promise) calls)
                     promise))))
        (setq entries (funcall (car entry)))
        ;; Both queries started before either answered.
        (should (= (length calls) 2))
        (pcase-dolist (`(,args . ,promise) calls)
          (let ((rows (if (member "--filter dangling=true" args)
                          "[\"b\",\"b\",\"b\",\"b\",\"b\"]\n"
                        "[\"a\",\"a\",\"a\",\"a\",\"a\"]\n[\"b\",\"b\",\"b\",\"b\",\"b\"]\n")))
            (aio-resolve promise (lambda () rows))))
        (setq entries (aio-wait-for entries)))
      (should (equal (--map (and (funcall (cdr entry) (car it)) t) entries) '(nil t))))))

(ert-deftest docker-resources-test-mark-dangling-stays-in-the-current-buffer ()
  (dolist (entry '((docker-image-mark-dangling "*docker-images*" docker-image-mode)
                   (docker-network-mark-dangling "*docker-networks*" docker-network-mode)
                   (docker-volume-mark-dangling "*docker-volumes*" docker-volume-mode)))
    (unwind-protect
        (with-temp-buffer
          (let ((buffer (current-buffer))
                (major-mode (nth 2 entry)))
            (cl-letf (((symbol-function 'tablist-unmark-all-marks) #'ignore)
                      ((symbol-function 'tablist-put-mark) #'ignore)
                      ((symbol-function 'tabulated-list-get-id) #'ignore))
              (funcall (car entry)))
            (should (eq (current-buffer) buffer))
            (should-not (get-buffer (nth 1 entry)))))
      (when (get-buffer (nth 1 entry)) (kill-buffer (nth 1 entry))))))

(ert-deftest docker-resources-test-mark-dangling-refuses-other-buffers ()
  (dolist (command '(docker-image-mark-dangling
                     docker-network-mark-dangling
                     docker-volume-mark-dangling))
    (with-temp-buffer
      (let (unmarked)
        (cl-letf (((symbol-function 'tablist-unmark-all-marks)
                   (lambda () (setq unmarked t))))
          (should-error (funcall command) :type 'user-error))
        (should-not unmarked)))))

(ert-deftest docker-resources-test-list-transient-is-bound ()
  (dolist (entry '((docker-compose-project-mode-map . docker-compose-project-ls)
                   (docker-container-mode-map . docker-container-ls)
                   (docker-context-mode-map . docker-context-ls)
                   (docker-image-mode-map . docker-image-ls)
                   (docker-network-mode-map . docker-network-ls)
                   (docker-volume-mode-map . docker-volume-ls)))
    (should (equal (lookup-key (symbol-value (car entry)) "l") (cdr entry)))))

(ert-deftest docker-resources-test-modes-fit-the-entries-already-listed ()
  ;; Running a list command again enables the mode over the entries of the
  ;; previous run, which are printed until docker answers.
  (pcase-dolist (`(,mode . ,columns) '((docker-compose-project-mode . docker-compose-project-columns)
                                       (docker-container-mode . docker-container-columns)
                                       (docker-context-mode . docker-context-columns)
                                       (docker-image-mode . docker-image-columns)
                                       (docker-image-history-mode . docker-image-history-columns)
                                       (docker-network-mode . docker-network-columns)
                                       (docker-volume-mode . docker-volume-columns)))
    (let ((count (length (symbol-value columns))))
      (with-temp-buffer
        (funcall mode)
        (setq tabulated-list-entries (list (list "id" (make-vector count (make-string 40 ?x)))))
        (funcall mode)
        (should (equal (--map (nth 1 it) (append tabulated-list-format nil))
                       (make-list count 40)))))))

(ert-deftest docker-resources-test-modes-accept-entries-with-fewer-columns ()
  ;; The entries predate a column added to the columns variable.
  (with-temp-buffer
    (docker-volume-mode)
    (setq tabulated-list-entries '(("id" ["local"])))
    (docker-volume-mode)
    (should (equal (--map (nth 1 it) (append tabulated-list-format nil)) '(8 6)))))

(provide 'docker-resources-test)

;;; docker-resources-test.el ends here
