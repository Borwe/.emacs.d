(defun borwe-run-cmd-to-buffer (cmd)
  "Run a command and see the results on a new buffer"
  (interactive "MEnter Cmd: ")
  (let* ((buffer (generate-new-buffer (format "cmd: %s" cmd))))
    (switch-to-buffer buffer)
    (insert (shell-command-to-string cmd)
            defer)))

(defun borwe-expand-file-c (file)
  "Expand the given C file and show output on new buffer"
  (interactive "fEnter C file to expand:")
  (let ((buffer (borwe-run-cmd-to-buffer
   (format
    "clang-cl /EP %s | clang-format --assume-filename %s"
    file file))))
    (c-mode)
    ))
