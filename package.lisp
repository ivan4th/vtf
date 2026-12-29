(defpackage :vtf
  (:export #:is
           #:is-true
           #:is-false
           #:fail
           #:signals
           #:*min-diff-length*
           #:check-failed
           #:check-passed
           #:test-failure
           #:*test-verbose*
           #:*fixture*
           #:*last-fixture*
           #:*redirect-test-output*
           #:test #:deftest
           #:define-fixture
           #:with-fixture
           #:with-test-description
           #:setup-fixture
           #:def-suite #:in-suite
           #:setup
           #:teardown
           #:run-fixture-test-case
           #:invoke-test-case-outer
           #:invoke-test-case
           #:run-test-item
           #:run-tests
           #:*around-threaded-test*
           #:*inherited-variables*
           #:*test-times*
           #:not-in-threads
           #:*verbose-test-logging*
           #:logged-fixture
           #:expecting
           #:<<
           #:<<<
           #:==>
           #:===
           #:abt-compare
           #:abt-pprint
           #:abt-load
           #:abt-store
           #:abt-file-type
           #:abt-diff
           #:abt-data-location
           #:abt-emit
           #:abt-accept
           #:abt-clear
           #:abt-rediff
           #:with-abt-section
           #:abt-text-output-mixin
           #:abt-lisp-output-mixin
           #:abt-fixture)
  (:use :cl :alexandria))
