;;; Copyright (C) 2023-2026 by Massimiliano Ghilardi
;;;
;;; This library is free software; you can redistribute it and/or
;;; modify it under the terms of the GNU Library General Public
;;; License as published by the Free Software Foundation; either
;;; version 2 of the License, or (at your option) any later version.

#!r6rs

(library (scheme2k conversions unicode (1 0 3))
  (export char-display-width charspan-display-width string-display-width)
  (import
    (rnrs)
    (only (chezscheme)                   fx1+ include)
    (only (scheme2k bootstrap)           assert* fx<=?*)
    (only (scheme2k containers charspan) charspan-length charspan-peek-beg charspan-peek-data))


(define width-table (make-eqv-hashtable))

(define (charwidth-set! lo hi width)
  (do ((i lo (fx1+ i)))
      ((fx>? i hi))
    (hashtable-set! width-table (integer->char i) width)))


(define width2-lowest  (include "conversions/gen-unicode-width2-lowest.ss"))
(define width2-highest (include "conversions/gen-unicode-width2-highest.ss"))

(define (char-display-width ch)
  (cond
    ((char<=? ch #\~)
      ;; lineedit requires (char-display-width #\newline) to return 1,
      ;; and technically #\newline *is* visible, as it changes cursor position
      (if (or (char>=? ch #\space) (char=? ch #\newline))
        1
        0))
    ((and (char<=? width2-lowest ch width2-highest)
          (include "conversions/gen-unicode-width2-default.ss"))
      2)
    (else
      (or (hashtable-ref width-table ch #f) 1))))


(define string-display-width
  (case-lambda
    ((str start end)
      (assert* 'string-display-width (fx<=?* 0 start end (string-length str)))
      (let %string-display-width ((pos start) (width 0))
        (if (fx<? pos end)
          (%string-display-width (fx1+ pos) (fx+ width (char-display-width (string-ref str pos))))
          width)))
    ((str)
      (string-display-width str 0 (string-length str)))))

(define charspan-display-width
  (case-lambda
    ((csp start end)
      (assert* 'charspan-display-width (fx<=?* 0 start end (charspan-length csp)))
      (let ((offset (charspan-peek-beg csp)))
        (string-display-width (charspan-peek-data csp) (fx+ offset start) (fx+ offset end))))
    ((csp)
      (charspan-display-width csp 0 (charspan-length csp)))))

(charwidth-set! #x180B  #x180F  0)  ; variation selectors for Mongolian
(charwidth-set! #xFDD0  #xFDEF  0)  ; noncharacters
(charwidth-set! #xFE00  #xFE0F  0)  ; variation selectors
(charwidth-set! #xE0001 #xE0001 0)  ; language tag, deprecated
(charwidth-set! #xE0020 #xE007F 0)  ; tags for national flags, used as zero-width modifiers after #x1F3F4 WAVING BLACK FLAG
(charwidth-set! #xE0100 #xE01EF 0)  ; variation selectors supplement

(do ((i #xFFFE (fx+ i #x10000)))
    ((fx>? i #x10FFFE))
  (charwidth-set! i (fx1+ i) 0))  ; noncharacters #x**FFFE, #x**FFFF

(include "conversions/gen-unicode-width0-set.ss")
(include "conversions/gen-unicode-width2-set.ss")

) ; close library
