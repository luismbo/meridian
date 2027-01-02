;;;; meridian.asd --- A testing framework for Common Lisp.

(defsystem "meridian"
  :description
  "A testing framework with precise failure locations, captured output, and machine-readable reports."
  :license "MIT"
  :author "luismbo@gmail.com"
  :depends-on ()
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "platform")
               (:file "printing")
               (:file "conditions")
               (:file "source-location")
               (:file "results")
               (:file "capture")
               ;; FIXTURES before REGISTRY: DEFTEST expands fixture specs at
               ;; macroexpansion time.
               (:file "fixtures")
               (:file "registry")
               ;; REPORT before ASSERTIONS: a check reports itself as it
               ;; happens, so *REPORTER* and REPORT-CHECK must already exist.
               (:file "report")
               (:file "threads")
               (:file "timer")
               (:file "timeout")
               (:file "assertions")
               (:file "subtest")
               (:file "run")
               (:file "export"))
  :in-order-to ((test-op (test-op "meridian/test"))))

;;;; Compatibility layers.  Each is built strictly on meridian's public API --
;;;; a layer that needs an internal symbol is a bug report against it.

(defsystem "meridian/rt"
  :description "The MIT regression tester's API, on meridian."
  :license "MIT" :depends-on ("meridian")
  :pathname "src/compat/" :components ((:file "rt")))

(defsystem "meridian/parallel"
  :description "Run a suite's tests on several threads."
  :license "MIT" :depends-on ("meridian" "bordeaux-threads")
  :pathname "src/" :components ((:file "parallel")))

(defsystem "meridian/compat"
  :description "Runtime shared by the compatibility layers."
  :license "MIT" :depends-on ("meridian")
  :pathname "src/compat/" :components ((:file "support")))

(defsystem "meridian/fiasco"
  :description "Fiasco's API, on meridian."
  :license "MIT" :depends-on ("meridian" "meridian/compat")
  :pathname "src/compat/" :components ((:file "fiasco")))

(defsystem "meridian/stefil"
  :description "Stefil's API, on meridian."
  :license "MIT" :depends-on ("meridian" "meridian/compat")
  :pathname "src/compat/" :components ((:file "stefil")))

(defsystem "meridian/5am"
  :description "FiveAM's API, including FOR-ALL and its generators, on meridian."
  :license "MIT" :depends-on ("meridian" "meridian/compat")
  :pathname "src/compat/" :components ((:file "fiveam")))

(defsystem "meridian/rove"
  :description "Rove's API, on meridian."
  :license "MIT" :depends-on ("meridian" "uiop")
  :pathname "src/compat/" :components ((:file "rove")))

(defsystem "meridian/parachute"
  :description "Parachute's API, on meridian."
  :license "MIT" :depends-on ("meridian" "meridian/compat" "uiop")
  :pathname "src/compat/" :components ((:file "parachute")))

(defsystem "meridian/test"
  :description "Meridian's own test suite, written in meridian."
  :depends-on ("meridian" "uiop"
               "meridian/rt" "meridian/fiasco"
               "meridian/stefil" "meridian/5am" "meridian/rove"
               "meridian/parachute"
               ;; Miser has threads, but bordeaux-threads has no port to it.
               ;; CLISP seldom has any.
               (:feature (:not (:or :miser :clisp)) "bordeaux-threads")
               (:feature (:not (:or :miser :clisp)) "meridian/parallel"))
  :pathname "tests/"
  :serial t
  :components ((:file "threads") (:file "suite") (:file "running") (:file "integrity")
               (:file "printing") (:file "reproducible") (:file "subtest")
               (:file "compat") (:file "rove") (:file "parachute"))
  :perform (test-op (o c) (symbol-call :meridian :run-or-error "meridian/test")))
