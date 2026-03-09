;;; region-edit.el --- Edit a region in a separate buffer -*- lexical-binding: t; -*-

(defvar-local region-edit--source-buffer nil
  "The buffer the region was extracted from.")

(defvar-local region-edit--region-start nil
  "Marker for the start of the original region.")

(defvar-local region-edit--region-end nil
  "Marker for the end of the original region.")

(define-minor-mode region-edit-mode
  "Minor mode for region edit buffers.
Press Z Z to apply changes back to the source buffer."
  :lighter " RegionEdit"
  :keymap (make-sparse-keymap))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'region-edit-mode (kbd "ZZ") 'region-edit-apply))

(defun region-edit-export ()
  "Export the selected region to a temporary buffer for editing."
  (interactive)
  (unless (use-region-p)
    (user-error "No region selected"))
  (let* ((beg (region-beginning))
         (end (region-end))
         (text (buffer-substring beg end))
         (src-buf (current-buffer))
         (start-marker (copy-marker beg))
         (end-marker (copy-marker end))
         (edit-buf (generate-new-buffer "*region-edit*")))
    (pop-to-buffer edit-buf)
    (insert text)
    (goto-char (point-min))
    (funcall (buffer-local-value 'major-mode src-buf))
    (region-edit-mode 1)
    (setq region-edit--source-buffer src-buf
          region-edit--region-start start-marker
          region-edit--region-end end-marker)
    (message "Edit region, then press Z Z to apply.")))

(defun region-edit-apply ()
  "Replace the original region with the contents of this buffer."
  (interactive)
  (unless region-edit--source-buffer
    (user-error "No source buffer associated"))
  (unless (buffer-live-p region-edit--source-buffer)
    (user-error "Source buffer has been killed"))
  (let ((new-text (buffer-string))
        (src-buf region-edit--source-buffer)
        (beg region-edit--region-start)
        (end region-edit--region-end))
    (with-current-buffer src-buf
      (delete-region beg end)
      (goto-char beg)
      (insert new-text))
    (set-marker beg nil)
    (set-marker end nil)
    (let ((buf (current-buffer)))
      (pop-to-buffer src-buf)
      (kill-buffer buf))
    (message "Region replaced.")))

(provide 'region-edit)
;;; region-edit.el ends here
