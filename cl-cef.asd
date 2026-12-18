;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

#-(or sbcl ccl)
(warn "unsupported implementation, satisfaction uncertain!")

(defsystem "cl-cef"
  :version "0.0.0"
  :author "Atlas Engineer LLC"
  :description "Common Lisp interface to the Chromium Embedded Framework."
  :license "BSD 3-Clause"
  :depends-on (alexandria
               babel
               bordeaux-threads
               cffi
               cl-json
               cl-ppcre
               nclasses
               parenscript
               uiop)
  :components ((:module "lisp"
                :pathname "source/lisp"
                :components
                ((:file "package")
                 (:file "library" :depends-on ("package"))
                 (:file "input-script" :depends-on ("package"))
                 (:file "core" :depends-on ("package" "library" "input-script"))
                 (:file "procedural" :depends-on ("package"))
                 (:file "adblock" :depends-on ("package" "core" "procedural"))
                 (:file "protocol" :depends-on ("package" "core"))
                 (:file "view" :depends-on ("package" "core"))
                 (:file "window" :depends-on ("package" "core" "view"))
                 (:file "web-contents" :depends-on ("package" "core" "view"))
                 (:file "session" :depends-on ("package" "core")))))
  :in-order-to ((test-op (test-op "cl-cef/tests"))))

(defsystem "cl-cef/tests"
  :pathname "tests"
  :depends-on (cl-cef lisp-unit2)
  :components ((:file "tests")
               (:file "adblock" :depends-on ("tests")))
  :perform (test-op (op c)
             (declare (ignore op c))
             (uiop:symbol-call :lisp-unit2 :run-tests
                               :package :cef/tests)))

(defsystem "cl-cef/examples"
  :pathname "examples"
  :depends-on (cl-cef)
  :components ((:file "example-window")))
