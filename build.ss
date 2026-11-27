#!/usr/bin/env gxi
;; -*- Gerbil -*-
;; This is the build file for Gerbil-poo. Invoke it using
;;   ./build.ss [cmd]
;; where [cmd] is typically left empty (same as "compile"), e.g.
;;   ./build.ss compile --O -t -g
;; Note that may you need to first:
;;   gxpkg install git.cons.io/mighty-gerbils/gerbil-utils@gerbil-v0.19

(import :clan/building)

(def (spec) (cons "t/table-testing" (all-gerbil-modules)))

(init-build-environment!
 name: "Gerbil-poo"
 deps: '("clan")
 spec: spec)
