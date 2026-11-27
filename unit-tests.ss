#!/usr/bin/env gxi
;; To run tests, use: ./unit-tests.ss

(import (only-in :gerbil/expander import-module) :clan/testing)
(init-test-environment!)
(when (file-exists? "version.ss") (import-module ':clan/poo/version #t #t))
