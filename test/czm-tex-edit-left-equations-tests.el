;;; -*- lexical-binding: t; -*-
;;; czm-tex-edit-left-equations-tests.el --- Equation alignment tests

(require 'ert)
(require 'cl-lib)
(require 'foldout)
(require 'czm-tex-edit)

(ert-deftest czm-tex-edit-toggle-left-equations-preserves-foldout-zoom ()
  (with-temp-buffer
    (LaTeX-mode)
    (setq-local preview-auto-mode nil)
    (let* ((body (concat "\\begin{document}\n"
                         "\\section{First}\n$x$\n"
                         "\\section{Second}\n$y$\n\\end{document}\n"))
           (original (concat "\\documentclass[11pt]{article}\n" body))
           (left-aligned
            (concat "\\documentclass[11pt,fleqn]{article}\n"
                    "\\AtBeginDocument{\\setlength{\\mathindent}{0pt}}\n"
                    body)))
      (insert original)
      (syntax-propertize (point-max))
      (goto-char (point-min))
      (search-forward "\\section{First}")
      (beginning-of-line)
      (outline-minor-mode 1)
      (foldout-zoom-subtree 0)
      (search-forward "$x")
      (let ((position (point-marker))
            (visible (buffer-string))
            (folds foldout-fold-list)
            messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (when format-string
                       (push (apply #'format-message format-string args)
                             messages)))))
          (dolist (expected (list left-aligned original))
            (czm-tex-edit-toggle-left-equations)
            ;; Parsing after the command must not need the hidden preamble.
            (save-excursion
              (syntax-ppss (point-max)))
            (should-not
             (cl-some (lambda (text)
                        (string-prefix-p "Cannot syntax-propertize " text))
                      messages))
            (should (buffer-narrowed-p))
            (should (equal (buffer-string) visible))
            (should (= (point) position))
            (should (eq foldout-fold-list folds))
            (save-restriction
              (widen)
              (should (equal (buffer-string) expected)))))))))

;;; czm-tex-edit-left-equations-tests.el ends here
