;;; excali-board-attachment-target-test.el --- Tests for attachment targets  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'excali-board)
(require 'excali-board-ui)

(ert-deftest excali-board-parse-timestamp-formats ()
  (should (= (excali-board--parse-timestamp "0") 0))
  (should (= (excali-board--parse-timestamp "90") 90))
  (should (= (excali-board--parse-timestamp "135s") 135))
  (should (= (excali-board--parse-timestamp "2:15") 135))
  (should (= (excali-board--parse-timestamp "1:02:03") 3723))
  (should-not (excali-board--parse-timestamp ""))
  (should-not (excali-board--parse-timestamp "abc"))
  (should-not (excali-board--parse-timestamp "1:99")))

(ert-deftest excali-board-format-attachment-labels ()
  (should (equal (excali-board--format-attachment-label "/tmp/init.el" 42 nil nil)
                 "Attachment\ninit.el:42"))
  (should (equal (excali-board--format-attachment-label "/tmp/notes.org" nil "*Intro" nil)
                 "Attachment\nnotes.org::*Intro"))
  (should (equal (excali-board--format-attachment-label "/tmp/demo.mp4" nil nil 135)
                 "VIDEO\ndemo.mp4 @ 02:15"))
  (should (equal (excali-board--format-attachment-label "/tmp/demo.mp4" nil nil 3723)
                 "VIDEO\ndemo.mp4 @ 1:02:03")))

(ert-deftest excali-board-open-attachment-jumps-to-line ()
  (let* ((file (make-temp-file "excali-line-" nil ".txt"))
         (jumped-line nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "line1\nline2\nline3\nline4\n"))
          (with-temp-buffer
            (let ((card (excali--make-element
                         "rectangle" 0.0 0.0 '(width . 200.0) '(height . 100.0)
                         (cons 'customData
                               `((excaliBoardAttachment . ((file . ,file) (line . 3))))))))
              (setq-local excali--elements (list card)
                          excali--selection (list card))
              (cl-letf (((symbol-function 'find-file-other-window)
                         (lambda (f) (set-buffer (find-file-noselect f)))))
                (save-current-buffer
                  (excali-board-open-attachment)
                  (setq jumped-line (line-number-at-pos))))))
          (should (= jumped-line 3)))
      (when-let* ((buf (get-file-buffer file))) (kill-buffer buf))
      (delete-file file))))

(ert-deftest excali-board-open-attachment-launches-vlc-with-timestamp ()
  (let* ((file (make-temp-file "excali-vid-" nil ".mp4"))
         (called nil))
    (unwind-protect
        (with-temp-buffer
          (let ((card (excali--make-element
                       "rectangle" 0.0 0.0 '(width . 200.0) '(height . 100.0)
                       (cons 'customData
                             `((excaliBoardAttachment . ((file . ,file) (time . 135))))))))
            (setq-local excali--elements (list card)
                        excali--selection (list card))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (cmd) (when (equal cmd "vlc") "/usr/bin/vlc")))
                      ((symbol-function 'start-process)
                       (lambda (&rest args) (setq called args) nil)))
              (excali-board-open-attachment))
            (should (equal called
                           (list "excali-vlc" nil "/usr/bin/vlc" "--start-time=135" file)))))
      (delete-file file))))

(ert-deftest excali-board-open-attachment-launches-vlc-without-timestamp ()
  (let* ((file (make-temp-file "excali-vid-" nil ".mp4"))
         (called nil))
    (unwind-protect
        (with-temp-buffer
          (let ((card (excali--make-element
                       "rectangle" 0.0 0.0 '(width . 200.0) '(height . 100.0)
                       (cons 'customData
                             `((excaliBoardAttachment . ((file . ,file))))))))
            (setq-local excali--elements (list card)
                        excali--selection (list card))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (cmd) (when (equal cmd "vlc") "/usr/bin/vlc")))
                      ((symbol-function 'start-process)
                       (lambda (&rest args) (setq called args) nil)))
              (excali-board-open-attachment))
            (should (equal called
                           (list "excali-vlc" nil "/usr/bin/vlc" file)))))
      (delete-file file))))

(ert-deftest excali-board-text-snippet-preview ()
  (let ((file (make-temp-file "excali-snip-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "line-1\nline-2\n(defun hello () 'world)\nline-4\nline-5\nline-6\n"))
          (let ((snippet (excali-board--read-text-snippet file 3 2 30))
                (card-text (excali-board--attachment-card-text file 3 nil nil)))
            (should (equal snippet "3| (defun hello () 'world)\n4| line-4"))
            (should (string-match-p "────────" card-text))
            (should (string-match-p "3| (defun hello () 'world)" card-text))))
      (delete-file file))))

(provide 'excali-board-attachment-target-test)
;;; excali-board-attachment-target-test.el ends here
