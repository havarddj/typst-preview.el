;; tp-test.el                    -*- lexical-binding: t; -*-

;; To run tests, eval buffer then M-x ert
(setq load-prefer-newer t)
;; (require 'typst-preview)


(ert-deftest preview-test ()
    (save-window-excursion
      (let ((test-file "test.typ"))
	(find-file test-file)
	(should test-file)		 ; test file present
	(setq typst-preview--master-file test-file) ; prevent asking for main file
	(typst-preview-mode)
	(typst-preview-start)
	(message "typst preview started successfully, %s" typst-preview--local-master)
	(should (typst-preview-connected-p))
	(sleep-for 1)
	(typst-preview-stop)
	(should (not typst-preview--local-master))
	(kill-buffer (get-file-buffer test-file)))))

(ert-deftest include-test ()
    (save-window-excursion
      (let* ((test-file "test-include.typ")
	    (main-file "test.typ"))
	(find-file test-file)
	(should test-file)		 ; test file present
	(setq typst-preview--master-file main-file) ; prevent asking for main file
	(typst-preview-mode)
	(typst-preview-start)
	(message "typst preview started successfully, %s" typst-preview--local-master)
	(should (typst-preview-connected-p))
	(sleep-for 1)
	(typst-preview-stop)
	(should (not typst-preview--local-master))
	(kill-buffer (get-file-buffer test-file)))))

(ert-deftest old-binary-test ()
    (save-window-excursion
      (let ((test-file  "test.typ")
	    (typst-preview-executable (file-truename  "tinymist-v0.13.16/tinymist")))
	(unless (executable-find typst-preview-executable)
	  (ert-fail "Install tinymist v0.13.16 to folder specified in old-binary-test in tp-test.el." ))
	(message "%s" (typst-preview--get-tinymist-version))
	(should (equal (typst-preview--get-tinymist-version) '(0 13 16)))
	(find-file test-file)
	(should test-file)		 ; test file present
	(setq typst-preview--master-file test-file) ; prevent asking for main file
	(typst-preview-mode)
	(typst-preview-start)
	(message "typst preview started successfully, %s" typst-preview--local-master)
	(should (typst-preview-connected-p))
	(sleep-for 1)
	(typst-preview-stop)
	(should (not typst-preview--local-master))
	(kill-buffer (get-file-buffer test-file)))))

(ert-deftest slide-test ()
    (save-window-excursion
      (let ((test-file "test.typ")
	    (typst-preview-preview-mode "slide"))
	(find-file test-file)
	(should test-file)		 ; test file present
	(setq typst-preview--master-file test-file) ; prevent asking for main file
	(typst-preview-mode)
	(typst-preview-start)
	(message "typst preview started successfully, %s" typst-preview--local-master)
	(should (typst-preview-connected-p))
	(sleep-for 1)
	(typst-preview-stop)
	(should (not typst-preview--local-master))
	(kill-buffer (get-file-buffer test-file)))))

(ert-deftest sync-from-unrelated-buffer ()
  ;; Regression test for Issue #26 on GitHub.
  (let* ((file (make-temp-name "/tmp/preview-"))
	 (master (make-typst-preview--master
		  :children (list file)))
	 (sock (websocket-inner-create
		:url "ws://localhost"
		:conn nil
		:client-data master))
	 (frame (make-websocket-frame
		 :opcode 'text
		 :payload "{\"event\":\"syncEditorChanges\"}"))
	 reply)
    (with-temp-buffer
      (let ((buffer-file-name file))
        (insert "unsaved")
        (cl-letf (((symbol-function 'websocket-send-text)
                   (lambda (socket text)
                     (should (eq socket sock))
                     (setq reply (json-parse-string text)))))
          (with-temp-buffer
            (typst-preview--parse-message sock frame)))))
    (should (hash-table-p reply))
    (should (equal (gethash "event" reply) "syncMemoryFiles"))
    (should (hash-table-p (gethash "files" reply)))
    (should (equal (gethash file (gethash "files" reply))
		   "unsaved"))))
