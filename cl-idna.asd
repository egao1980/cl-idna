(defsystem "cl-idna"
  :version "0.2.0"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (;; 0.3.2: JOINING-TYPE (CONTEXTJ); 18.0.0 IDNA tables
               (:version "cl-unicode" "0.3.2"))
  :components ((:module "src"
                :components
                        ((:file "main"))))
  :description "CL-IDNA is a Internationalized Domain Names in Applications API"
  :perform (load-op :after (o c)
                    (uiop:symbol-call :cl-idna :before-init))
  :in-order-to ((test-op (test-op "cl-idna/tests"))))

(defsystem "cl-idna/tests"
    :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("cl-idna" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :components ((:module "tests"
                :components
                        ((:file "main")
                         (:static-file "IdnaTestV2.txt" :pathname "data/IdnaTestV2.txt")
                         (:static-file "icu-hosts.sexp" :pathname "fixtures/icu-hosts.sexp")
                         (:static-file "icu-hosts.txt" :pathname "fixtures/icu-hosts.txt")
                         (:static-file "gen-icu.c" :pathname "fixtures/gen-icu.c"))))
  :description "Test system for cl-idna"
  :perform (test-op (op c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
