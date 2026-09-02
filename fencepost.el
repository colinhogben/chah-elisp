;;---------------------------------------------*- lexical-binding: t; -*-
;; fencepost
;; Insert markdown code section delimited by fenceposts
;;-----------------------------------------------------------------------

;;;###autoload
(defun fencepost (lang start end)
  "Insert markdown code fenceposts"
  (interactive
   (let ((lang (read-string "Language: " nil 'my-history)))
     (if current-prefix-arg
	 (list lang (region-beginning) (region-end))
       (list lang (point) (point)))))
  (save-excursion
    (goto-char end)
    (insert "```\n")
    (goto-char start)
    (insert-before-markers "```" lang "\n")))
