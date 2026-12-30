;;; citar-org-test.el --- Tests for citar-org.el  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'ert)
(require 'citar-org)

(ert-deftest citar-org-test-list-keys-in-caption ()
  (with-temp-buffer
    (org-mode)
    (insert "Body [cite:@body].\n\n"
            "#+CAPTION: Figure [cite:@caption; @body]\n"
            "[[file:figure.png]]\n\n"
            "# [cite:@comment]\n"
            "#+begin_comment\n"
            "#+CAPTION: Hidden [cite:@hidden]\n"
            "[[file:hidden.png]]\n"
            "#+end_comment\n")
    (should (equal (citar-org-list-keys) '("body" "caption")))))

(provide 'citar-org-test)
;;; citar-org-test.el ends here
