;;============================================-*- lexical-binding: t; -*-
;; Access remote SSH accounts
;; Some require settings in .ssh/config
;;=======================================================================

;;;###autoload
(defun chah-scp (account &optional path)
  "Access remote account using SCP/SSH"
  (find-file (concat "/scp:" account ":" path)))
