(defun zt/timecard-sum ()
  (interactive)
  (let ((sum 0.0))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "-?[0-9]+\\.[0-9]+" nil t)
        (setq sum (+ sum (string-to-number (match-string 0))))))
    (message "Total: %.2f Hours" sum)))


(provide 'zt-utils)
