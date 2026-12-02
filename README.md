# cl-xml-xmlns

XML namespace context via package-local-nicknames — shared infrastructure for XML vocabulary packages

An XML namespace as a Common Lisp package: `define-xml-vocabulary` makes a
package whose exported symbols are a vocabulary's element and attribute
names (case kept, so `viewBox` stays `viewBox`) and registers it for the
namespace URI, so that a document's names read as those symbols. It holds
the registry (`find-namespace-package`, `find-namespace-uri`), a reader
macro and namespace contexts on package-local nicknames, and a generic
s-expression builder and serialiser over FXML that work with any
registered vocabulary. Its home is **cl-xml-vocabularies**, the XML
processing stack for SBCL (XPath, XSLT, XQuery and the rest), whose every
system depends on it; that project is published beside this repository
under the same home, and its README says how the seven repositories
install together. The vocabularies built on it are `cl-xmlns-svg`,
`cl-xmlns-mathml`, `cl-xmlns-xhtml5` and `cl-xmlns-xlink`. MIT licence
([`LICENSE`](LICENSE)).

## Install

Not in Quicklisp. Clone it into `~/quicklisp/local-projects/`, putting the
address this repository is published under for `REPOSITORY-URL`:

```bash
cd ~/quicklisp/local-projects
git clone REPOSITORY-URL cl-xml-xmlns
```

It needs Quicklisp's fxml, named-readtables, alexandria and
trivial-package-local-nicknames; cl-xml-vocabularies' README pins the
Quicklisp dist they are tested at. Developed and tested on SBCL 2.6.9.

## Usage

```lisp
(ql:quickload :cl-xml-xmlns)

(cl-xml-xmlns:define-xml-vocabulary ex
  :full-name "org.example.ex"
  :uri "urn:example:ex"
  :exports ("item" "itemList"))

(cl-xml-xmlns:find-namespace-package "urn:example:ex")
;; => #<PACKAGE "org.example.ex">, T
(find-symbol "itemList" "org.example.ex")
;; => |org.example.ex|:|itemList|, :EXTERNAL
```

## Tests

```lisp
(ql:quickload :cl-xml-xmlns/test)
(asdf:test-system "cl-xml-xmlns")
```

On SBCL 2.6.9 (x86-64 Linux, 2026-12-02) it reports `cl-xml-xmlns registry
and serialiser: 110 pass, 0 fail`.

## Contributing

Issues are welcome: a bug report is most useful with a minimal failing
case (what you ran, the input, the expected and the actual output, your SBCL
version and platform). Pull requests are not accepted for now; the reason is
in cl-xml-vocabularies' CONTRIBUTING.md, as is how security problems are
reported (its SECURITY.md).

## License

MIT © 2026 David Hart — see [`LICENSE`](LICENSE).
