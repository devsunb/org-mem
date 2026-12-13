;;; org-mem-test.el ---  -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(require 'ert)
(require 'find-func)
(require 'llama)
(require 'org-mem)
(require 'org-mem-roamy)
(require 'org-mem-updater)
(require 'org-mem-parser)

(ert-deftest org-mem-parser--make-todo-regexp ()
  (let ((org-todo-keywords
         '((sequence "TODO(t)" "PROJ(p)" "LOOP(r)" "STRT(s)" "WAIT(w)" "HOLD(h)"
                     "IDEA(i)" "|" "DONE(d)" "KILL(k)")
           (sequence "[ ](T)" "[-](S)" "[?](W)" "|" "[X](D)")
           (sequence "|" "OKAY(o)" "YES(y)" "NO(n)"))))
    (should (equal
             (org-mem-parser--make-todo-regexp
              (string-join (apply #'append (mapcar #'cdr org-todo-keywords))
                           " "))
             "\\(?:DONE\\|HOLD\\|IDEA\\|KILL\\|LOOP\\|NO\\|OKAY\\|PROJ\\|STRT\\|TODO\\|WAIT\\|YES\\|\\[\\(?:[ ?X-]]\\)\\)"))))

(ert-deftest org-mem-translate-parse-results ()
  (should
   (equal
    (let ((ng-style-results
           '((nil        ("problem1" "" 0 (a . b)) ("fdata1" nil 0 0 t) ([entry1a] [entry1b]) ([link1a] [link1b]))
             (nil        nil                       ("fdata2" nil 0 0 t) ([entry2a] [entry2b]) ([link2a] [link2b]))
             ("badpath3" nil                       nil              nil                   nil)
             ("badpath4" nil                       nil              nil                   nil)
             (nil        ("problem5" "" 0 (a . b)) ("fdata5" nil 0 0 t) ([entry5a] [entry5b]) ([link5a] [link5b])))))
      (org-mem-translate-parse-results ng-style-results) ;; In case of in-place modification
      (org-mem-translate-parse-results ng-style-results))
    '(("badpath3" "badpath4")
      (("fdata1" nil 0 0 t) ("fdata2" nil 0 0 t) ("fdata5" nil 0 0 t))
      ([entry1a] [entry1b] [entry2a] [entry2b] [entry5a] [entry5b])
      ([link1a]  [link1b]  [link2a]  [link2b]  [link5a]  [link5b])
      (("problem1" "" 0 (a . b)) ("problem5" "" 0 (a . b)))))))

(ert-deftest test-split-refs-field ()
  (let ((result
         (org-mem--split-roam-refs-field
            (concat " \"[cite:@citekey abcd ; @citekey2 cdefgh;@citekey3]\""
                    " \"[[citep:&citekey4 abcd ; &citekey5 cdefgh;&citekey6]]\""
                    " \"[[https://gnu.org/A Link With Spaces/index2.htm]]\""
                    " [[https://gnu.org/A Link With Spaces/index.htm][baz]]"
                    " https://gnu.org [cite:&citekey7]  @foo &bar "
                    " info:with%20escaped%20spaces"))))
    (should (cl-every (##member % result)
                      '("@citekey"
                        "@citekey4"
                        "@citekey7"
                        "@foo"
                        "@bar"
                        "with escaped spaces"
                        "//gnu.org/A Link With Spaces/index.htm"
                        "//gnu.org/A Link With Spaces/index2.htm"
                        "//gnu.org")))
    (should (equal "https" (cdr (assoc "//gnu.org/A Link With Spaces/index.htm"
                                       org-mem--roam-ref<>type))))
    (should (equal "https" (cdr (assoc "//gnu.org"
                                       org-mem--roam-ref<>type))))
    (should (equal nil (cdr (assoc "@citekey"
                                   org-mem--roam-ref<>type))))
    (should (equal nil (cdr (assoc "citekey"
                                   org-mem--roam-ref<>type))))))

(defun org-mem-test-clock-p (clock)
  (if (length= clock 1)
      (iso8601-parse (nth 0 clock))
    (and (iso8601-parse (nth 0 clock))
         (iso8601-parse (nth 1 clock))
         (natnump (nth 2 clock)))))

(defun org-mem-test-clock-int-p (clock)
  (if (length= clock 1)
      (natnump (nth 0 clock))
    (and (length= clock 3)
         (natnump (nth 0 clock))
         (natnump (nth 1 clock))
         (natnump (nth 2 clock)))))

(ert-deftest various ()
  ;; TODO: Supply some sample files
  ;; (let ((org-mem-watch-dirs (list (expand-file-name ".")))
  ;;       (org-mem-do-sync-with-org-id)
  ;;       (org-id-locations (make-hash-table :test 'equal))
  ;;       (org-id-extra-files nil))
  ;;   (org-mem-reset)
  ;;   )

  (should (seq-every-p #'stringp (org-mem-all-ids)))
  (should (seq-every-p #'org-mem-entry-p (org-mem-all-entries)))
  (should (seq-every-p #'org-mem-entry-p (org-mem-all-id-nodes)))
  (should (seq-every-p #'org-mem-entry-p (org-mem-all-entries-with-active-timestamps)))
  (should (seq-every-p #'org-mem-entry-p (org-mem-all-entries-with-dangling-clock)))
  (should (seq-every-p #'org-mem-entry-p (mapcar #'org-mem-entry-by-id (org-mem-all-ids))))
  (should (seq-every-p #'org-mem-link-p (org-mem-all-links)))
  (should (seq-every-p #'org-mem-link-p (org-mem-all-id-links)))
  (should (seq-every-p #'file-exists-p (org-mem-all-files)))
  (should-not (seq-find #'file-symlink-p (org-mem-all-files)))

  (dolist (e (org-mem-all-entries))
    (should (file-equal-p (org-mem-file-truename e) (org-mem-file e)))
    (should (stringp (org-mem-title e)))
    (should (natnump (org-mem-level e)))
    (should (natnump (org-mem-lnum e)))
    (should (natnump (org-mem-pos e)))
    (should (booleanp (org-mem-subtree-p e)))
    (should (seq-every-p #'stringp (org-mem-tags e)))
    (should (seq-set-equal-p (org-mem-tags e)
                             (append (org-mem-tags-local e)
                                     (org-mem-tags-inherited e))))
    (should (seq-every-p #'org-mem-test-clock-int-p (org-mem-clocks-int e)))
    (should (seq-every-p #'org-mem-test-clock-p (org-mem-clocks e)))
    (should (seq-every-p #'natnump (org-mem-active-timestamps-int e)))
    (should (seq-every-p #'iso8601-parse (org-mem-active-timestamps e)))
    (should (seq-every-p #'stringp (org-mem-olpath e)))
    (should (seq-every-p #'stringp (org-mem-olpath-with-self e)))
    (should (seq-every-p #'stringp (org-mem-olpath-with-self-with-file-title e)))
    (should (seq-every-p #'stringp (org-mem-olpath-with-self-with-file-title e t)))
    (should (seq-every-p #'stringp (org-mem-olpath-with-file-title e)))
    (should (seq-every-p #'stringp (org-mem-olpath-with-file-title e t)))
    (should (seq-every-p #'stringp (org-mem-roam-aliases e)))
    (should (seq-every-p #'stringp (org-mem-roam-refs e)))
    (when (org-mem-title-maybe e) (should (stringp (org-mem-title-maybe e))))
    (when (org-mem-priority e)    (should (stringp (org-mem-priority e))))
    (when (org-mem-text e)        (should (stringp (org-mem-text e))))
    (when (org-mem-todo-state e)  (should (stringp (org-mem-todo-state e))))

    (when (or (org-mem-deadline-int e)
              (org-mem-deadline e))
      (should (natnump (org-mem-deadline-int e)))
      (should (iso8601-parse (org-mem-deadline e))))
    (when (or (org-mem-scheduled-int e)
              (org-mem-scheduled e))
      (should (natnump (org-mem-scheduled-int e)))
      (should (iso8601-parse (org-mem-scheduled e))))
    (when (or (org-mem-closed-int e)
              (org-mem-closed e))
      (should (natnump (org-mem-closed-int e)))
      (should (iso8601-parse (org-mem-closed e))))

    (cl-loop for (key . value) in (append (org-mem-properties e)
                                          (org-mem-properties-inherited e))
             do (should (and (stringp key)
                             (or (stringp value) (null value))))))

  (dolist (l (org-mem-all-links))
    (should (file-equal-p (org-mem-file-truename l) (org-mem-file l)))
    (should (stringp (org-mem-link-target l)))
    (should (natnump (org-mem-link-pos l)))
    (should (natnump (org-mem-link-entry-pseudo-id l)))
    (should (booleanp (org-mem-link-citation-p l)))
    (when (org-mem-link-type l)        (should (stringp (org-mem-link-type l))))
    (when (org-mem-link-description l) (should (stringp (org-mem-link-description l))))
    (when (org-mem-link-nearby-id l)   (should (stringp (org-mem-link-nearby-id l))))))

(ert-deftest parser ()
  (should (equal '((1 . 2) (3 . 9) (499 . 900))
                (org-mem-parser--merge-overlapping-regions
                 '((1 . 2)
                   (5 . 6)
                   (5 . 6)
                   (900 . 900)
                   (900 . 900)
                   (1 . 2)
                   (5 . 6)
                   (3 . 9)
                   (500 . 600)
                   (500 . 900)
                   (499 . 501)
                   (7 . 8)))))
  (should (equal '((1 . 2)
                   (3 . 4))
                 (org-mem-parser--merge-overlapping-regions
                  '((1 . 2)
                    (3 . 4)))))
  (should (equal '((1 . 2))
                 (org-mem-parser--merge-overlapping-regions
                  '((1 . 2)))))
  (should (equal nil
                 (org-mem-parser--merge-overlapping-regions
                  nil))))

(defmacro org-mem-test--with-work-vars (&rest body)
  "Run BODY with the variables `org-mem-parser--parse-file' needs.
Binding them keeps `org-mem-parser--dirty-setup-if-edebug' from
setting them globally or asking about `org-mem-inject-vars'."
  (declare (indent 0))
  `(let ((vars (org-mem--mk-work-vars))
         (org-mem-inject-vars nil)
         (org-mem-load-features nil))
     (cl-progv (mapcar #'car vars) (mapcar #'cdr vars)
       ,@body)))

(ert-deftest org-mem-parser--skip-missing-file ()
  (let ((file (expand-file-name "nonexistent.org"
                                (make-temp-file "org-mem-test-" t))))
    (org-mem-test--with-work-vars
      (should (equal (org-mem-parser--parse-file file)
                     (list file nil nil nil nil))))
    (delete-directory (file-name-directory file))))

(ert-deftest org-mem-updater--forget-deleted-file ()
  (let* ((dir (file-truename (make-temp-file "org-mem-test-" t)))
         (file (expand-file-name "deleted.org" dir))
         (id "2f0f5b8e-1c1e-4b4e-9d0a-6a4f3f2d1e00")
         (org-mem--title<>id (make-hash-table :test 'equal))
         (org-mem--id<>entry (make-hash-table :test 'equal))
         (org-mem--truename<>entries (make-hash-table :test 'equal))
         (org-mem--truename<>metadata (make-hash-table :test 'equal))
         (org-mem--target<>links (make-hash-table :test 'equal))
         (org-mem--target<>old-links (make-hash-table :test 'equal))
         (org-mem--pseudo-id<>links (make-hash-table :test 'equal))
         (org-mem--key<>subtable (make-hash-table :test 'eq))
         (org-mem--id<>roam-refs (make-hash-table :test 'equal))
         (org-mem--roam-ref<>id (make-hash-table :test 'equal))
         (org-mem--roam-ref<>type (make-hash-table :test 'equal))
         (org-mem--problems nil)
         (org-mem-do-sync-with-org-id nil))
    (unwind-protect
        (org-mem-test--with-work-vars
          (with-temp-file file
            (insert "* Heading\n:PROPERTIES:\n:ID: " id "\n:END:\n"))
          (org-mem-updater--finalize-targeted-scan
           (list (org-mem-parser--parse-file file)))
          (should (gethash file org-mem--truename<>metadata))
          (should (gethash id org-mem--id<>entry))
          (delete-file file)
          (org-mem-updater--finalize-targeted-scan
           (list (org-mem-parser--parse-file file)))
          (should-not (gethash file org-mem--truename<>metadata))
          (should-not (gethash file org-mem--truename<>entries))
          (should-not (gethash id org-mem--id<>entry))
          (should-not (gethash "Heading" org-mem--title<>id))
          (should-not org-mem--problems)
          ;; A renamed file, with the new name first.
          (let ((new-file (expand-file-name "renamed.org" dir)))
            (with-temp-file file
              (insert "* Heading\n:PROPERTIES:\n:ID: " id "\n:END:\n"))
            (org-mem-updater--finalize-targeted-scan
             (list (org-mem-parser--parse-file file)))
            (rename-file file new-file)
            (org-mem-updater--finalize-targeted-scan
             (mapcar #'org-mem-parser--parse-file (list new-file file)))
            (should (gethash id org-mem--id<>entry))
            (should (gethash "Heading" org-mem--title<>id))
            (should-not (gethash file org-mem--truename<>entries))))
      (delete-directory dir t))))

(ert-deftest org-mem-parser--planning-line-starts-with-a-keyword ()
  "Only a line that starts with an upper-case planning keyword is planning.
Body text right under a heading can say closed: or block_closed:."
  (let* ((dir (file-truename (make-temp-file "org-mem-test-" t)))
         (file (expand-file-name "planning.org" dir)))
    (unwind-protect
        (org-mem-test--with-work-vars
          (with-temp-file file
            (insert "* Terms\n- closed: a block was closed.\n"
                    "* Notes\n- =f= on block_closed: the hook runs.\n"
                    "* Task\nCLOSED: [2026-12-01 Mon 10:00]\n"))
          (let* ((result (org-mem-parser--parse-file file))
                 (entry (lambda (title)
                          (seq-find (lambda (e) (equal (org-mem-entry-title e) title))
                                    (nth 3 result)))))
            (should-not (nth 1 result))
            (should-not (org-mem-entry-closed-int (funcall entry "Terms")))
            (should-not (org-mem-entry-closed-int (funcall entry "Notes")))
            (should (org-mem-entry-closed-int (funcall entry "Task")))))
      (delete-directory dir t))))

;;; org-mem-test.el ends here
