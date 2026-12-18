;;; orgify-test.el --- Tests for orgify -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;;; Commentary:

;; Each test converts a string in an Org buffer and checks the result.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'orgify)

(defun orgify-test--convert (text)
  "Return TEXT after running `orgify' over it in an Org buffer."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (orgify (point-min) (point-max))
    (buffer-string)))

(defun orgify-test--convert-region (text from to)
  "Return TEXT after running `orgify' over the region FROM to TO.
FROM and TO are strings in TEXT: the region starts where FROM starts
and ends where TO ends."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (goto-char (point-min))
    (let ((beg (progn (search-forward from) (match-beginning 0)))
          (end (progn (goto-char (point-min)) (search-forward to))))
      (orgify beg end))
    (buffer-string)))

(ert-deftest orgify-refuses-non-org-buffers ()
  (with-temp-buffer
    (text-mode)
    (should-error (orgify (point-min) (point-max)) :type 'user-error)))

(ert-deftest orgify-fenced-code-with-language ()
  (should (equal (orgify-test--convert "```python\nprint(1)\n```\n")
                 "#+begin_src python\nprint(1)\n#+end_src\n")))

(ert-deftest orgify-fenced-code-without-language ()
  (should (equal (orgify-test--convert "```\nplain\n```\n")
                 "#+begin_example\nplain\n#+end_example\n")))

(ert-deftest orgify-fenced-code-escapes-org-syntax ()
  (should (equal (orgify-test--convert "```sh\n* not a heading\n```\n")
                 "#+begin_src sh\n,* not a heading\n#+end_src\n")))

(ert-deftest orgify-fenced-code-longer-fence-holds-shorter ()
  (should (equal (orgify-test--convert
                  "````md\n```sh\nls\n```\n````\n\n```\nx\n`````\n")
                 (concat "#+begin_src md\n```sh\nls\n```\n#+end_src\n\n"
                         "#+begin_example\nx\n#+end_example\n"))))

(ert-deftest orgify-fenced-code-unclosed-is-left-alone ()
  (let ((text "```sh\n# not a heading\necho **x** `y` > z\n"))
    (should (equal (orgify-test--convert text) text))
    (should (equal (orgify-test--convert (concat "# One\n" text))
                   (concat "* One\n" text)))
    (let ((quoted "> ```sh\n> # not a heading\n> echo **x** `y`\n\n**after**\n"))
      (should (equal (orgify-test--convert quoted) quoted)))))

(ert-deftest orgify-fenced-code-empty ()
  (should (equal (orgify-test--convert "```\n```")
                 "#+begin_example\n#+end_example")))

(ert-deftest orgify-fenced-code-after-fence-in-example-block ()
  (should (equal (orgify-test--convert
                  "#+begin_example\n```\n#+end_example\n\n```sh\nls\n```\n\n```\nx\n```\n")
                 (concat "#+begin_example\n```\n#+end_example\n\n"
                         "#+begin_src sh\nls\n#+end_src\n\n"
                         "#+begin_example\nx\n#+end_example\n"))))

(ert-deftest orgify-fenced-code-tildes ()
  (should (equal (orgify-test--convert
                  "~~~python\nprint(1)\n~~~\n\n~~~\n```\nx\n~~~~\n")
                 (concat "#+begin_src python\nprint(1)\n#+end_src\n\n"
                         "#+begin_example\n```\nx\n#+end_example\n"))))

(ert-deftest orgify-fenced-code-indented-in-list ()
  (let ((result (orgify-test--convert
                 "- step one\n  ```sh\n  # not a heading\n  make **all**\n  ```\n- step two\n")))
    (should (equal result
                   (concat "- step one\n  #+begin_src sh\n  # not a heading\n"
                           "  make **all**\n  #+end_src\n- step two\n")))
    ;; The block is still inside the first item.
    (with-temp-buffer
      (org-mode)
      (insert result)
      (search-backward "make")
      (should (eq (org-element-type (org-element-at-point)) 'src-block))
      (should (eq (org-element-type
                   (org-element-property :parent (org-element-at-point)))
                  'item)))))

(ert-deftest orgify-blockquotes ()
  (should (equal (orgify-test--convert "> a quote\n> on **two** lines\n\ntext\n")
                 "#+begin_quote\na quote\non *two* lines\n#+end_quote\n\ntext\n")))

(ert-deftest orgify-blockquotes-nested-bullets-and-no-final-newline ()
  (should (equal (orgify-test--convert "> outer\n>> inner\n> * item\n>\n>last")
                 "#+begin_quote\nouter\ninner\n- item\n\nlast\n#+end_quote")))

(ert-deftest orgify-blockquotes-in-list-item ()
  (let ((result (orgify-test--convert "- item\n  > quoted\n  > more\n- next\n")))
    (should (equal result
                   "- item\n  #+begin_quote\n  quoted\n  more\n  #+end_quote\n- next\n"))
    (with-temp-buffer
      (org-mode)
      (insert result)
      (search-backward "more")
      (should (orgify--inside-p '(item))))))

(ert-deftest orgify-blockquotes-with-fenced-code ()
  (should (equal (orgify-test--convert
                  "> run:\n> ```sh\n> > prompt\n> # comment\n> * star\n> ```\n")
                 (concat "#+begin_quote\nrun:\n#+begin_src sh\n> prompt\n# comment\n"
                         ",* star\n#+end_src\n#+end_quote\n"))))

(ert-deftest orgify-blockquotes-leave-other-text ()
  (let ((text (concat "> # Title\n> text\n\na > b\n"
                      "#+begin_quote\n> already quoted\n#+end_quote\n"
                      "#+begin_example\n> literal\n#+end_example\n")))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-headings-by-level ()
  (should (equal (orgify-test--convert "# One\n## Two\n### Three\n")
                 "* One\n** Two\n*** Three\n")))

(ert-deftest orgify-headings-drop-closing-hashes ()
  (should (equal (orgify-test--convert "## Title ##\n") "** Title\n")))

(ert-deftest orgify-headings-keep-hash-in-title ()
  (should (equal (orgify-test--convert "# Use C#\n## F# and C# ##\n")
                 "* Use C#\n** F# and C#\n")))

(ert-deftest orgify-headings-keep-backslashes ()
  (should (equal (orgify-test--convert "## Use \\n and \\& in C:\\tmp\n")
                 "** Use \\n and \\& in C:\\tmp\n")))

(ert-deftest orgify-headings-leave-tags-and-keywords ()
  (let ((text "#+title: Note\n#tag\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-headings-skip-code ()
  (should (equal (orgify-test--convert "```sh\n# comment\n```\n")
                 "#+begin_src sh\n# comment\n#+end_src\n")))

(ert-deftest orgify-headings-leave-blocks-and-drawers-whole ()
  (dolist (text '("#+begin_quote\n# a comment\n## not a heading\n#+end_quote\n"
                  "#+begin_center\n## centered\n#+end_center\n"
                  "* H\n:LOGBOOK:\n# note\n:END:\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-headings-leave-file-local-variables ()
  (let ((top "# -*- mode: org; fill-column: 72 -*-\n")
        (bottom "# Local Variables:\n# fill-column: 72\n# End:\n"))
    (should (equal (orgify-test--convert (concat top "# One\n" bottom "# Two\n"))
                   (concat top "* One\n" bottom "* Two\n")))))

(ert-deftest orgify-inline-code ()
  (should (equal (orgify-test--convert "run `make test` now\n")
                 "run ~make test~ now\n")))

(ert-deftest orgify-inline-code-with-tilde ()
  (should (equal (orgify-test--convert "see `~/notes`\n")
                 "see =~/notes=\n")))

(ert-deftest orgify-inline-code-several-backticks ()
  (should (equal (orgify-test--convert
                  "use ``a`b`` and `` `x` `` and ` pad `, not ` ` or `this\n")
                 "use ~a`b~ and ~`x`~ and ~pad~, not ` ` or `this\n")))

(ert-deftest orgify-inline-code-three-backticks-on-one-line ()
  (should (equal (orgify-test--convert "```not a fence```\n```\nx\n```\n")
                 "~not a fence~\n#+begin_example\nx\n#+end_example\n")))

(ert-deftest orgify-inline-code-only-where-org-reads-code ()
  (should (equal (orgify-test--convert
                  "`foo`s and `a`/`b` stay; (`ok`) \"`ok`\" `ok`, `ok`.\n")
                 "`foo`s and `a`/`b` stay; (~ok~) \"~ok~\" ~ok~, ~ok~.\n")))

(ert-deftest orgify-inline-code-unconverted-span-stays-intact ()
  (let ((text "the `a**b**c`s and `[x](https://a.b)`s\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-inline-code-inside-converted-markup ()
  (should (equal (orgify-test--convert
                  "[`x**y**`](https://a.b) and **`z`** and [a](https://a.b/`c`)\n")
                 "[[https://a.b][~x**y**~]] and *~z~* and [[https://a.b/`c`][a]]\n")))

(ert-deftest orgify-inline-code-after-protected-backtick ()
  (should (equal (orgify-test--convert "~a `b~ and `c` here\n")
                 "~a `b~ and ~c~ here\n")))

(ert-deftest orgify-setext-headings ()
  (should (equal (orgify-test--convert "Title\n=====\n\ntext\nSecond one  \n===\n")
                 "* Title\n\ntext\n* Second one\n")))

(ert-deftest orgify-setext-headings-leave-other-text ()
  (let ((text (concat "- item\n===\n\n* Heading\n===\n\n===\n\n| a |\n===\n"
                      "#+begin_quote\nTitle\n===\n#+end_quote\n")))
    (should (equal (orgify-test--convert text) text)))
  ;; A hyphen underline is ambiguous with an Org rule under a paragraph.
  (should (equal (orgify-test--convert "Title\n---\n") "Title\n-----\n")))

(ert-deftest orgify-horizontal-rules ()
  (let ((result (orgify-test--convert "a\n\n---\n\nb\n***\nc\n____\n  ----\n")))
    (should (equal result "a\n\n-----\n\nb\n-----\nc\n-----\n  -----\n"))
    (with-temp-buffer
      (org-mode)
      (insert result)
      (search-backward "b\n")
      (forward-line 1)
      (should (eq (org-element-type (org-element-at-point))
                  'horizontal-rule)))))

(ert-deftest orgify-horizontal-rules-leave-other-text ()
  (let ((text (concat "-----\n--------\n--\n* * *\n- - -\n--- a\n"
                      "| a | b |\n|---+---|\n"
                      "#+begin_example\n---\n#+end_example\n")))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-checkboxes ()
  (let ((result (orgify-test--convert
                 "- [x] done\n- [] open\n  + [x] nested\n  * [x] starred\n1. [x] numbered\n2) [x]\n")))
    (should (equal result
                   "- [X] done\n- [ ] open\n  + [X] nested\n  * [X] starred\n1. [X] numbered\n2) [X]\n"))
    (with-temp-buffer
      (org-mode)
      (insert result)
      (goto-char (point-min))
      (should (org-at-item-checkbox-p)))))

(ert-deftest orgify-checkboxes-leave-other-text ()
  (let ((text (concat "- [X] done\n- [ ] open\n- [-] partial\n"
                      "* [x] a heading\nsee [x] here\n- [x]no space\n"
                      "#+begin_example\n- [x] literal\n#+end_example\n")))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-tables ()
  (should (equal (orgify-test--convert
                  "| Name | Qty |\n| --- | ---: |\n| apple | 2 |\n\ntext\n")
                 "| Name  | Qty |\n|-------+-----|\n| apple |   2 |\n\ntext\n"))
  (should (equal (orgify-test--convert "  | a | b\n  |:-|:-:\n  | 1 | 2")
                 "  | a | b |\n  |---+---|\n  | 1 | 2 |")))

(ert-deftest orgify-tables-partly-in-region-are-not-aligned ()
  (should (equal (orgify-test--convert-region
                  "| a | b |\n| --- | --- |\n| 1 | 22222 |\n" "| a" "--- | --- |")
                 "| a | b |\n|-\n| 1 | 22222 |\n")))

(ert-deftest orgify-tables-leave-org-tables ()
  (let ((text (concat "| a | b |\n|---|---|\n| 1 | 2 |\n\n"
                      "| a |\n| b |\n| --- |\n\n"
                      "#+begin_example\n| a |\n| --- |\n#+end_example\n")))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-bold ()
  (should (equal (orgify-test--convert "this is **very** important\n")
                 "this is *very* important\n")))

(ert-deftest orgify-bold-italic ()
  (let ((once (orgify-test--convert "this is ***really*** important\n")))
    (should (equal once "this is */really/* important\n"))
    (should (equal (orgify-test--convert once) once))))

(ert-deftest orgify-bold-leaves-headings ()
  (let ((text "** Heading\n*** Deeper **\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-bold-skips-inline-code ()
  (should (equal (orgify-test--convert "`a**b**c`\n") "~a**b**c~\n")))

(ert-deftest orgify-strikethrough ()
  (should (equal (orgify-test--convert "~~done~~ and ~~two words~~, not ~~ this ~~\n")
                 "+done+ and +two words+, not ~~ this ~~\n")))

(ert-deftest orgify-strikethrough-skips-code ()
  (should (equal (orgify-test--convert "`~~x~~` =~~y~~= ~a ~~b~~ c~\n")
                 "=~~x~~= =~~y~~= ~a ~~b~~ c~\n")))

(ert-deftest orgify-links ()
  (should (equal (orgify-test--convert "see [the docs](https://orgmode.org)\n")
                 "see [[https://orgmode.org][the docs]]\n")))

(ert-deftest orgify-links-parentheses-in-url ()
  (should (equal (orgify-test--convert
                  "([Lisp](https://en.wikipedia.org/wiki/Lisp_(language)))\n")
                 "([[https://en.wikipedia.org/wiki/Lisp_(language)][Lisp]])\n")))

(ert-deftest orgify-links-drop-title ()
  (should (equal (orgify-test--convert
                  "[docs](https://orgmode.org \"The Org site\") ![x](https://a.b/c.png 'alt')\n")
                 "[[https://orgmode.org][docs]] [[https://a.b/c.png]]\n")))

(ert-deftest orgify-links-innermost-brackets ()
  (should (equal (orgify-test--convert "[see [docs](https://orgmode.org)\n")
                 "[see [[https://orgmode.org][docs]]\n")))

(ert-deftest orgify-links-angle-bracket-targets ()
  (should (equal (orgify-test--convert
                  (concat "[g](<https://x.y>) [n](<../notes.md>) [a](<#top>) "
                          "![i](<img/a.png>) ![j](<https://x.y/a.png> \"t\")\n"))
                 (concat "[[https://x.y][g]] [[file:../notes.md][n]] [[#top][a]] "
                         "[[file:img/a.png]] [[https://x.y/a.png]]\n")))
  ;; A lone bracket is part of the target, as before.
  (should (equal (orgify-test--convert "[a](<b) [c](d>)\n")
                 "[[file:<b][a]] [[file:d>][c]]\n")))

(ert-deftest orgify-links-www-targets-are-web-links ()
  (should (equal (orgify-test--convert
                  (concat "[w](www.example.com) [p](WWW.example.com/a/b.html?q=1) "
                          "[b](<www.example.com>) ![i](www.example.com/a.png)\n"))
                 (concat "[[https://www.example.com][w]] "
                         "[[https://WWW.example.com/a/b.html?q=1][p]] "
                         "[[https://www.example.com][b]] "
                         "[[https://www.example.com/a.png]]\n")))
  (should (equal (orgify-test--convert "[r][1]\n\n[1]: www.example.com\n")
                 "[[https://www.example.com][r]]\n")))

(ert-deftest orgify-links-paths-that-look-like-www-stay-file-links ()
  (should (equal (orgify-test--convert
                  (concat "[a](www.md) [b](www/index.html) [c](wwwroot/a.b.c) "
                          "[d](docs/www.example.com) [e](./www.example.com)\n"))
                 (concat "[[file:www.md][a]] [[file:www/index.html][b]] "
                         "[[file:wwwroot/a.b.c][c]] [[file:docs/www.example.com][d]] "
                         "[[file:./www.example.com][e]]\n"))))

(ert-deftest orgify-links-images ()
  (should (equal (orgify-test--convert "![diagram](img/flow.png)\n")
                 "[[file:img/flow.png]]\n")))

(ert-deftest orgify-links-paths-are-file-links ()
  (let ((result (orgify-test--convert
                 "[notes](../notes.md) [top](#top) [me](mailto:me@example.com)\n")))
    (should (equal result
                   "[[file:../notes.md][notes]] [[#top][top]] [[mailto:me@example.com][me]]\n"))
    (with-temp-buffer
      (org-mode)
      (insert result)
      (goto-char 3)
      (should (equal (org-element-property :type (org-element-context))
                     "file")))))

(ert-deftest orgify-reference-links ()
  (should (equal (orgify-test--convert
                  (concat "See [the docs][org], [org][], [Org] or [1].\n\n"
                          "[org]: https://orgmode.org \"Org\"\n"
                          "[1]: <https://example.com>\n\nMore.\n"))
                 (concat "See [[https://orgmode.org][the docs]], "
                         "[[https://orgmode.org][org]], [[https://orgmode.org][Org]] "
                         "or [[https://example.com][1]].\n\nMore.\n"))))

(ert-deftest orgify-reference-links-images-and-final-definition ()
  (should (equal (orgify-test--convert "![logo][img]\n\n[img]: img/logo.png")
                 "[[file:img/logo.png]]\n")))

(ert-deftest orgify-reference-links-leave-other-text ()
  (let ((text "[a][b] and [c] and [[https://a.b][x]] and \\[x]\n\n[x]: https://x.y\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-links-leave-org-links ()
  (let ((text "[[https://orgmode.org][Org]] and [[wiki note]]\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-region-converts-only-the-region ()
  (should (equal (orgify-test--convert-region
                  "# One\n**a** `b`\n# Two\n**c**\n" "**a**" "# Two")
                 "# One\n*a* ~b~\n* Two\n**c**\n")))

(ert-deftest orgify-region-starting-mid-line-is-not-a-line-start ()
  (should (equal (orgify-test--convert-region
                  "see issue # 5 for **why**\n" "# 5" "**why**")
                 "see issue # 5 for *why*\n")))

(ert-deftest orgify-leaves-literal-org-alone ()
  (dolist (text '("#+begin_comment\n**a** `b`\n#+end_comment\n"
                  "#+begin_export html\n<b>**a**</b> `b`\n#+end_export\n"
                  ": fixed **a** `b`\n"
                  "#+title: **a** `b`\n"
                  "* H\n:PROPERTIES:\n:NOTE: **a** `b`\n:END:\n"
                  "\\begin{equation}\nx**y**z\n\\end{equation}\n"
                  "see $a**b**c$ and \\(a**b**c\\)\n"
                  "[[https://example.com/**a**/`b`]]\n"
                  "{{{kbd(**a**)}}} and @@html:<b>**a**</b>@@\n"
                  "src_sh{echo **a** `b`} and =**a** `b`=\n"))
    (should (equal (orgify-test--convert text) text))))

(ert-deftest orgify-leaves-backslash-escapes-alone ()
  (let ((text "\\**not bold** \\`not code\\` \\[not a link](https://a.b)\n"))
    (should (equal (orgify-test--convert text) text)))
  (should (equal (orgify-test--convert "`a\\` is code\n") "~a\\~ is code\n")))

(ert-deftest orgify-region-ending-mid-line-is-not-a-line-end ()
  (dolist (case '(("## Title and more\n" "## Title" "## Title")
                  ("Title\n=== x\n" "Title" "===")
                  ("a\n--- b\n" "---" "---")
                  ("| a | b |\n| --- | --- |\n" "| a" "| --- |")
                  ("> quoted text\n" "> quoted" "> quoted")
                  ("```sh extra\nls\n```\n" "```sh" "```sh")
                  ("```\nls\n```sh\n" "```" "ls\n```")))
    (should (equal (apply #'orgify-test--convert-region case) (car case)))))

(defconst orgify-test--markdown "\
# -*- mode: org -*-
#+title: Notes on `things`

# Project notes #

Intro with **bold**, ***both***, ~~gone~~, `code`, ``a`b``, `x`s and `a`/`b`.
A [link](https://example.com/a_(b) \"t\"), ![img](pics/a.png), <https://auto.link>,
bare https://example.com/**x** and [ref][1], [Docs], \\*escaped\\* \\`no\\`.

Setext title
============

## Tasks ##

- [x] done `thing`
- [ ] open
  * [x] nested **bold**
    ```sh
    # comment in code
    echo **not bold** > out
    ```
1. [] first
2) second

> quoted **text**
> > nested
> * bullet
> ```
> > code # here
> ```

***

| Name | Qty |
| :--- | ---: |
| `a` | 2 |

~~~python
# not a heading
print(\"**x**\")
~~~

#+begin_src sh
# keep **this** `as is`
#+end_src

[1]: https://example.com/ref
[docs]: ./docs/index.md
[unused]: https://unused.example

Unclosed:
```
# still **code** `here`
"
  "Notes using every Markdown habit the rules know.")

(defconst orgify-test--org "\
#+title: Notes
#+startup: indent

* TODO Heading one                                                      :tag:
SCHEDULED: <2026-01-01 Thu>
:PROPERTIES:
:CUSTOM_ID: one
:END:
Some *bold*, /italic/, _underline_, +strike+, ~code~ and =verbatim=.
A [[https://orgmode.org][link]], <https://x.y>, https://bare.example and [fn:1].
Text
-----
** Lists
- [X] done
- [ ] open
  1. nested
  2. [@5] counter
+ term :: description
  * star bullet

| a | b |
|---+---|
| 1 | 2 |
#+tblfm: $2=$1*2

#+begin_quote
quoted, 2 > 1
#+end_quote

#+begin_src python
# comment **x** `y`
#+end_src

: fixed width `x`

\\[ a**b**c \\] and $x_1$, [2026-01-01 Thu], <<target>>, {{{macro(a)}}}
and src_sh{echo `x`}.

[fn:1] A footnote.
"
  "Text that is Org already, which no rule should change.")

(ert-deftest orgify-is-idempotent ()
  (let ((once (orgify-test--convert orgify-test--markdown)))
    (should-not (equal once orgify-test--markdown))
    (should (equal (orgify-test--convert once) once))))

(ert-deftest orgify-leaves-valid-org-alone ()
  (should (equal (orgify-test--convert orgify-test--org) orgify-test--org)))

(ert-deftest orgify-region-inside-source-block ()
  (let ((text "#+begin_src sh\necho **x** `y`\n#+end_src\n"))
    (should (equal (orgify-test--convert-region text "**x**" "`y`") text))))

(ert-deftest orgify-undoes-in-one-step ()
  (let ((buffer (generate-new-buffer "orgify-test")))
    (unwind-protect
        (with-current-buffer buffer
          (org-mode)
          (buffer-enable-undo)
          (insert orgify-test--markdown)
          (undo-boundary)
          (orgify (point-min) (point-max))
          (should-not (equal (buffer-string) orgify-test--markdown))
          ;; One step: everything back to the first boundary.
          (primitive-undo 1 (seq-drop-while #'null buffer-undo-list))
          (should (equal (buffer-string) orgify-test--markdown)))
      (kill-buffer buffer))))

(ert-deftest orgify-runs-without-gptel ()
  (should-not (featurep 'gptel))
  (should (equal (orgify-test--convert "## Title\n") "** Title\n"))
  (should-not (featurep 'gptel)))

(ert-deftest orgify-reports-no-changes ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (orgify-test--convert "already plain Org\n- a list item\n")
      (should (member "Orgify: no changes" messages))
      (setq messages nil)
      (orgify-test--convert "## Heading\n")
      (should-not (member "Orgify: no changes" messages)))))

;;; orgify-test.el ends here
