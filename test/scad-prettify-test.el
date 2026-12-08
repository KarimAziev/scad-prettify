;;; scad-prettify-test.el --- Formatter tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'scad-prettify)

(defun scad-prettify-test--format (text &optional parser whole-buffer disabled)
  "Format TEXT, optionally using PARSER, WHOLE-BUFFER, or DISABLED mode."
  (with-temp-buffer
    (let ((scad-mode-hook nil)) (scad-mode))
    (insert text)
    (goto-char (point-min))
    (when parser (treesit-parser-create 'openscad))
    (setq-local scad-prettify-format-plists (not disabled))
    (let ((indent-tabs-mode nil))
      (if whole-buffer
          (scad-prettify-buffer)
        (scad-prettify-align-plists)))
    (buffer-string)))

(defconst scad-prettify-test--example
  "p = [\"enabled\", true, \"size\", concat(dims,[t]), \"corner_r\", r,
\"holes\", holes, \"sensor_holes\", sensor_holes, \"sensor_d\", sensor_d,
\"bolt_d\", d, \"bolt_l\", bolt_l, \"roof_t\", roof_t, \"standoff_h\", gap, \"clearance\", clearance,
\"nut_h\", nut_h, \"nut_z\", t-nut_h-0.2, \"nut_d\", nut_d, \"pocket_d\", pocket_d,
\"access_d\", access_d, \"offset\", offset, \"my_nested_pl\", [\"access_d\", access_d, \"offset\", offset]];")

(defconst scad-prettify-test--expected
  "p = [\"enabled\", true,
     \"size\", concat(dims,[t]),
     \"corner_r\", r,
     \"holes\", holes,
     \"sensor_holes\", sensor_holes,
     \"sensor_d\", sensor_d,
     \"bolt_d\", d,
     \"bolt_l\", bolt_l,
     \"roof_t\", roof_t,
     \"standoff_h\", gap,
     \"clearance\", clearance,
     \"nut_h\", nut_h,
     \"nut_z\", t-nut_h-0.2,
     \"nut_d\", nut_d,
     \"pocket_d\", pocket_d,
     \"access_d\", access_d,
     \"offset\", offset,
     \"my_nested_pl\", [\"access_d\", access_d,
                      \"offset\", offset]];")

(ert-deftest scad-prettify-plists-example ()
  (should (equal (scad-prettify-test--format scad-prettify-test--example)
                 scad-prettify-test--expected)))

(ert-deftest scad-prettify-plists-disabled ()
  (should (equal (scad-prettify-test--format
                  scad-prettify-test--example nil nil t)
                 scad-prettify-test--example)))

(ert-deftest scad-prettify-plists-non-plists ()
  (dolist (text '("[]" "[1,2,3,4]" "[\"a\",1]"
                  "[\"a\",1,\"b\"]" "[\"a\",1,2,3]"
                  "[\"a\"+suffix,1,\"b\",2]"
                  "[\"a\":1:2]" "[\"a\":1,\"b\",2]"
                  "[\"a\",each xs,\"b\",2]"
                  "[\"a\",for (i=[1:2]) i,\"b\",2]"
                  "[\"a\",let (x=1) each xs,\"b\",2]"
                  "[\"a\",if (ok) 1,\"b\",2]"
                  "[\"a\",,\"b\",2]" "[\"a\",1,\"b\",]"
                  "[\"a\",1,\"b\",2" "[\"a\",1,\"b\",f(2]"))
    (should (equal (scad-prettify-test--format text) text))))

(ert-deftest scad-prettify-plists-expressions ()
  (should
   (equal
    (scad-prettify-test--format
     "[ \"a\\\"[,]\",\n f(1, [2,3]), \"b\", flag ? x[0] : y[1], \"c\", let (v=1) v, ]")
    "[\"a\\\"[,]\", f(1, [2,3]),
 \"b\", flag ? x[0] : y[1],
 \"c\", let (v=1) v,]")))

(ert-deftest scad-prettify-plists-comments ()
  (let ((text "[\"a\", // value\n 1, // pair\n \"b\", 2, /* next */ \"c\", 3 /* end */]"))
    (should
     (equal (scad-prettify-test--format text)
            "[\"a\", // value\n 1, // pair\n \"b\", 2, /* next */\n \"c\", 3 /* end */]")))
  (dolist (text '("// [\"a\",1,\"b\",2]\n"
                  "/* [\"a\",1,\"b\",2] */"
                  "\"[\\\"a\\\",1,\\\"b\\\",2]\""))
    (should (equal (scad-prettify-test--format text) text))))

(ert-deftest scad-prettify-plists-inside-ordinary-lists ()
  (should (equal (scad-prettify-test--format
                  "[[\"a\",1,\"b\",2], [1,2,3]]")
                 "[[\"a\", 1,\n  \"b\", 2], [1,2,3]]")))

(ert-deftest scad-prettify-plists-leading-comment ()
  (should (equal (scad-prettify-test--format
                  "[/* keys */ \"a\",1,\"b\",2]")
                 "[/* keys */ \"a\", 1,\n            \"b\", 2]")))

(ert-deftest scad-prettify-plists-cursor-does-not-pad-lines ()
  (with-temp-buffer
    (let ((scad-mode-hook nil)) (scad-mode))
    (insert "p = [\"a\", 1, \"b\", 2];")
    (setq-local scad-prettify-format-plists t)
    (scad-prettify-buffer)
    (should (equal (buffer-string) "p = [\"a\", 1,\n     \"b\", 2];"))
    (let ((result (buffer-string)))
      (scad-prettify-buffer)
      (should (equal result (buffer-string))))))

(ert-deftest scad-prettify-plists-whole-buffer ()
  (let ((result (scad-prettify-test--format
                 scad-prettify-test--example nil t)))
    (should (equal result scad-prettify-test--expected))
    (should (equal result (scad-prettify-test--format result nil t)))))

(ert-deftest scad-prettify-plists-treesit ()
  (skip-unless (treesit-language-available-p 'openscad))
  (dolist (text (list scad-prettify-test--example
                     "p = [\"a\", // value\n 1, // pair\n \"b\", 2];"
                     "p = [\"a\",each xs,\"b\",2];"
                     "p = [\"a\",for (i=[1:2]) i,\"b\",2];"
                     "p = [\"a\",let (x=1) each xs,\"b\",2];"
                     "p = [\"a\":1:2];"
                     "p = [\"a\",flag ? x[0] : y[1],\"b\",f(1,2)];"
                     "p = [\"a\",1,\"b\",2,];"))
    (should (equal (scad-prettify-test--format text t)
                   (scad-prettify-test--format text)))))

(ert-deftest scad-prettify-plists-treesit-rejects-invalid-expressions ()
  (skip-unless (treesit-language-available-p 'openscad))
  (let ((text "p = [\"a\",1+,\"b\",2];"))
    (should (equal (scad-prettify-test--format text t) text))))

(ert-deftest scad-prettify-plists-whole-buffer-retains-parser ()
  (skip-unless (treesit-language-available-p 'openscad))
  (let ((scanner (symbol-function 'scad-prettify--scan-list-elements)))
    (cl-letf (((symbol-function 'scad-prettify--scan-list-elements)
               (lambda (&rest _) (ert-fail "Unexpected syntax fallback"))))
      (should (equal
               (scad-prettify-test--format scad-prettify-test--example t t)
               (cl-letf (((symbol-function 'scad-prettify--scan-list-elements)
                          scanner))
                 (scad-prettify-test--format
                  scad-prettify-test--example nil t)))))))

(ert-deftest scad-prettify-project-counts-equal-length-changes ()
  (dolist (state '(unvisited visited modified))
    (let* ((input "use <z.scad>;\nuse <a.scad>;\n")
           (expected "use <a.scad>;\nuse <z.scad>;\n")
           (file (make-temp-file "scad-prettify-test-" nil ".scad" input))
           (buffer (unless (eq state 'unvisited)
                     (find-file-noselect file))))
      (unwind-protect
          (cl-letf (((symbol-function 'scad-prettify--project-scad-files)
                     (lambda (_project) (list file))))
            (when (eq state 'modified)
              (with-current-buffer buffer
                (goto-char (point-max))
                (insert "// Unsaved edit\n")))
            (should (equal (scad-prettify--apply-on-every-project-file
                            nil #'scad-prettify-sort-imports)
                           (list file)))
            (when buffer
              (with-current-buffer buffer
                (should (equal (buffer-string)
                               (if (eq state 'modified)
                                   (concat expected "// Unsaved edit\n")
                                 expected)))
                (should (eq (buffer-modified-p) (eq state 'modified)))))
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal (buffer-string)
                             (if (eq state 'modified) input expected))))
            (should-not (scad-prettify--apply-on-every-project-file
                         nil #'scad-prettify-sort-imports)))
        (when buffer
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file file)))))

(ert-deftest scad-prettify-project-ignores-restored-text ()
  (dolist (visited '(nil t))
    (let* ((input "cube(1);\n")
           (file (make-temp-file "scad-prettify-test-" nil ".scad" input))
           (buffer (and visited (find-file-noselect file))))
      (unwind-protect
          (cl-letf (((symbol-function 'scad-prettify--project-scad-files)
                     (lambda (_project) (list file))))
            (should-not
             (scad-prettify--apply-on-every-project-file
              nil (lambda ()
                    (goto-char (point-max))
                    (insert " ")
                    (delete-char -1))))
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal (buffer-string) input))))
        (when buffer (kill-buffer buffer))
        (delete-file file)))))

(defconst scad-prettify-test--expression-chain
  (concat "function f(x) =\n"
          "  let (a = [x,\n"
          "            x + 1])\n"
          "  assert(x > 0\n"
          "         && x < 10,\n"
          "         \"range\")\n"
          "  assert(is_list(a), \"list\")\n"
          "  [for (side = [-1, 1]) each\n"
          "    [[side, a[0]],\n"
          "     [side, a[1]]]];\n")
  "Function with chained expressions and a list comprehension.")

(ert-deftest scad-prettify-formatting-mode-fallback ()
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (&rest _) nil)))
    (let ((scad-prettify-formatting-mode 'auto))
      (should (eq (scad-prettify--formatting-mode) 'scad-mode)))
    (let ((scad-prettify-formatting-mode 'scad-ts-mode))
      (should-error (scad-prettify--formatting-mode) :type 'user-error)))
  (cl-letf (((symbol-function 'treesit-available-p) (lambda () t))
            ((symbol-function 'treesit-language-available-p)
             (lambda (&rest _) t))
            ((symbol-function 'require) (lambda (&rest _) nil)))
    (let ((scad-prettify-formatting-mode 'auto))
      (should (eq (scad-prettify--formatting-mode) 'scad-mode))))
  (let ((scad-prettify-formatting-mode 'scad-mode))
    (should (eq (scad-prettify--formatting-mode) 'scad-mode))))

(ert-deftest scad-prettify-treesit-expression-chain ()
  (skip-unless (and (treesit-language-available-p 'openscad)
                    (require 'scad-ts-mode nil t)))
  (dolist (mode '(scad-mode scad-ts-mode))
    (with-temp-buffer
      (delay-mode-hooks (funcall mode))
      (insert (replace-regexp-in-string
               "^[ \t]*\\([^ \t\n]\\)" "                              \\1"
               scad-prettify-test--expression-chain))
      (let ((scad-prettify-formatting-mode 'auto))
        (scad-prettify-buffer)
        (should (eq major-mode mode))
        (should (equal (buffer-string) scad-prettify-test--expression-chain))
        (scad-prettify-buffer)
        (should (equal (buffer-string) scad-prettify-test--expression-chain))))))

(ert-deftest scad-prettify-treesit-local-offset ()
  (skip-unless (and (treesit-language-available-p 'openscad)
                    (require 'scad-ts-mode nil t)))
  (with-temp-buffer
    (delay-mode-hooks (scad-ts-mode))
    (setq-local scad-ts-indent-offset 4)
    (insert "function f(x) =\nlet (a = x)\na;\n")
    (let ((scad-prettify-formatting-mode 'auto))
      (scad-prettify-buffer))
    (should (equal (buffer-string)
                   "function f(x) =\n    let (a = x)\n    a;\n"))))

(ert-deftest scad-prettify-project-treesit-expression-chain ()
  (skip-unless (and (treesit-language-available-p 'openscad)
                    (require 'scad-ts-mode nil t)))
  (let* ((input (replace-regexp-in-string
                 "^[ \t]+" "" scad-prettify-test--expression-chain))
         (file (make-temp-file "scad-prettify-test-" nil ".scad" input)))
    (unwind-protect
        (cl-letf (((symbol-function 'scad-prettify--project-scad-files)
                   (lambda (_project) (list file))))
          (let ((scad-prettify-formatting-mode 'auto))
            (should (equal (scad-prettify--apply-on-every-project-file
                            nil #'scad-prettify-buffer)
                           (list file)))
            (with-temp-buffer
              (insert-file-contents file)
              (should (equal (buffer-string)
                             scad-prettify-test--expression-chain)))
            (should-not (scad-prettify--apply-on-every-project-file
                         nil #'scad-prettify-buffer))))
      (delete-file file))))

(ert-deftest scad-prettify-treesit-ternary-in-arguments ()
  (skip-unless (and (treesit-language-available-p 'openscad)
                    (require 'scad-ts-mode nil t)))
  (let ((expected
         (concat "module example() {\n"
                 "  translate([0,\n"
                 "             0,\n"
                 "             header_height + (h / 2) +\n"
                 "             (show_ai_hat\n"
                 "              ? ai_hat_header_height\n"
                 "              : 0)]) {\n"
                 "    if (show_ai_hat) {\n"
                 "      ai_hat(center=false);\n"
                 "    }\n"
                 "  }\n"
                 "}\n")))
    (with-temp-buffer
      (insert (replace-regexp-in-string "^[ \t]+" "" expected))
      (let ((scad-prettify-formatting-mode 'scad-ts-mode))
        (scad-prettify-buffer)
        (should (equal (buffer-string) expected))
        (scad-prettify-buffer)
        (should (equal (buffer-string) expected))))))

(provide 'scad-prettify-test)
;;; scad-prettify-test.el ends here
