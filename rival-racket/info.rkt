#lang info

(define collection "rival")
(define version "3.0")

(define pkg-desc "Racket bindings to Rival")
(define license 'MIT)
(define build-platforms
  '("win32-x86_64"
    "linux-x86_64"
    "linux-aarch64"
    "macosx-x86_64"
    "macosx-aarch64"))

(define deps '(("base" #:version "8.0") "math-lib"))
(define build-deps '("scribble-lib" "racket-doc" "math-doc"))
(define scribblings '(("scribblings/rival.scrbl" (multi-page) (library))))
