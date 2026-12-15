;;; yank-buffer-path.el --- Copy the current buffer's path via consult -*- lexical-binding: t; -*-

(require 'consult)
(require 'project)

(declare-function projectile-project-root "projectile")

(defun yank-buffer-path--file ()
  (if (derived-mode-p 'dired-mode)
      (expand-file-name default-directory)
    (and buffer-file-name (expand-file-name buffer-file-name))))

(defun yank-buffer-path--project-root ()
  (cond
   ((fboundp 'projectile-project-root) (projectile-project-root))
   ((project-current) (project-root (project-current)))))

(defun yank-buffer-path--candidates (file)
  (let ((root (yank-buffer-path--project-root)))
    (delq nil
          (list (cons "Full path" file)
                (when root
                  (cons "Project relative" (file-relative-name file root)))))))

(defun yank-buffer-path ()
  "Choose a path format for the current buffer's file and copy it."
  (interactive)
  (let ((file (yank-buffer-path--file)))
    (unless file
      (user-error "Buffer is not visiting a file"))
    (let* ((candidates (yank-buffer-path--candidates file))
           (column (+ 4 (apply #'max (mapcar (lambda (c) (string-width (car c))) candidates))))
           (group (buffer-name))
           (choice (consult--read
                    (mapcar #'car candidates)
                    :prompt "Yank path: "
                    :require-match t
                    :sort nil
                    :group (lambda (cand transform) (if transform cand group))
                    :annotate (lambda (cand)
                                (concat (propertize " " 'display `(space :align-to ,column))
                                        (propertize (alist-get cand candidates nil nil #'equal)
                                                    'face (if (facep 'marginalia-file-name)
                                                              'marginalia-file-name
                                                            'completions-annotations))))))
           (path (alist-get choice candidates nil nil #'equal)))
      (kill-new path)
      (message "Copied '%s'" path))))

(provide 'yank-buffer-path)
;;; yank-buffer-path.el ends here
