# Cl-Idna - CL-IDNA is a Internationalized Domain Names in Applications API

Portable library implementing IDNA2008 name translation according to <https://unicode.org/reports/tr46/>
(UTS #46 revision 33, Unicode 18.0.0 tables from `cl-unicode` 0.3.2). Conformance: every line of
the official `IdnaTestV2.txt` 18.0.0 (toUnicode, toASCII nontransitional and transitional) passes.

## Usage

Encoding strings as IDNA:

     (cl-idna:to-ascii "中央大学.tw")
     ;; => "xn--fiq80yua78t.tw"

     (cl-idna:to-ascii "βόλος.com")
     ;; => "xn--nxasmm1c.com"

     (cl-idna:to-ascii "ශ්‍රී.com")
     ;; => "xn--10cl1a0b660p.com"

     (cl-idna:to-ascii "نامه‌ای.com")
     ;; => "xn--mgba3gch31f060k.com"


Decoding strings from IDNA notation to unicode text:


     (cl-idna:to-unicode "xn--mgba3gch31f060k.com")
     ;; => "نامه‌ای.com"


## Errors and options

Processing errors signal `cl-idna:idna-error` with the UTS #46 status codes
(`idna-error-codes`, e.g. `(:u1)`), the input and the result computed anyway.
Restarts: `continue` returns that result, `use-value` returns your own value.

     (cl-idna:to-ascii "a_b.com")             ; signals IDNA-ERROR, codes (:U1)
     (cl-idna:to-ascii "a_b.com" :use-std3-ascii-rules-p nil)  ; => "a_b.com"
     (handler-bind ((cl-idna:idna-error #'continue))
       (cl-idna:to-ascii "a_b.com"))          ; => "a_b.com"

Keywords (UTS #46 flags, defaults in brackets): `:transitional-processing-p` [nil],
`:use-std3-ascii-rules-p` [t], `:check-hyphens-p` [t], `:check-bidi-p` [t],
`:check-joiners-p` [t], and for `to-ascii` `:verify-dns-length-p` [t].
Also exported: `idna-map` (mapping step), `punycode-encode` / `punycode-decode`
(RFC 3492, signal `punycode-error`).

Needs `cl-unicode` 0.3.2 or later (the egao1980 fork on OCI: Unicode 18.0.0 data,
`joining-type`).

## Installation

**OCI (cl-repository / cl-stack):**

```
ghcr.io/egao1980/cl-systems/cl-idna:0.2.0
```

```common-lisp
(asdf:load-system "cl-repository-client")
(cl-repository-client/quickload:add-registry "https://ghcr.io"
  :namespace "egao1980/cl-systems")
(cl-repo:load-system "cl-idna")
```

**Ultralisp:**

```common-lisp
;; install Ultralisp if you haven't done it yet
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
(ql:quickload :cl-idna)
```

Not on Quicklisp — that is why stack consumers prefer the OCI pin (and why `egao1980/quri` is not proposed upstream yet).


## Author

* Nikolai Matiushev
* Andreas Fuchs

## Copyright

- Copyright (c) 2020 Nikolai Matiushev
- Copyright (c) 2011 Andreas Fuchs

## Publish

Source-only OCI publish from this repo (`.github/workflows/publish-checkout.yml`, canned
`publish-source.yml`); packaging metadata lives in the `.asd`.

## License

Licensed under the MIT License.
