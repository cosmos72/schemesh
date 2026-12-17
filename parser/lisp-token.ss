;;; Copyright (C) 2023-2026 by Massimiliano Ghilardi
;;;
;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 2 of the License, or
;;; (at your option) any later version.

#!r6rs

;; this file should be included only by file parser/lisp.ss


(define (caller-for flavor)
  (if (eq? flavor 'r6rs)
    'parse-r6rs-forms
    'parse-scheme-forms))


;; Read a single r6rs or Chez Scheme token from parsectx
;;
;; Return two values: possibly annotated token value, and its type
;;
;; Compared to Chez Scheme (read-token), recognizes the following extensions:
;;   #!parser_name  as (values parser_object 'parser)
;;   #!...          treated as line comment
;;   #"..."         as (values parsed-bytevector 'atomic)
;;   $              as (values 'shell-expr      'quote) if followed by (
;;   ${             as (values 'shell-backquote 'quote)
;;   {              as (values #f 'lbrace)
;;   }              as (values #f 'rbrace)
;;   character literals #\x... representing valid UTF-8b codepoints
;;   string literals "..." also containing hexadecimal escape sequences \x...;
;;     representing valid UTF-8b codepoints
;;
;; For simplicity, internally calls Chez Scheme (read-token) in several cases,
;; but could be reimplemented in pure R6RS.
;;
;; returns two values:
;;   token value, possibly as an annotation object
;;   token type
(define (lex-lisp ctx flavor)
  (parsectx-skip-whitespace ctx 'also-skip-newlines)
  (let ((ch  (parsectx-peek-char ctx))
        (x   (parsectx-pos-x ctx))
        (y   (parsectx-pos-y ctx))
        (beg (parsectx-length ctx)))
    (case ch
      ((#\")
        (lex-string ctx flavor))
      ((#\#)
        (lex-sharp ctx flavor))
      ((#\$)
        (case (parsectx-peek-char2 ctx)
          ((#\()   #| ) |#  ; help vscode
            (parsectx-read-char ctx) ; consume $
            ;; do NOT consume ( as it's part of inner form
            (ast-wrap/2 'shell-expr 'quote ctx x y beg))
          ((#\{)
            (parsectx-read-char ctx) ; consume $
            (parsectx-read-char ctx) ; consume {
            (ast-wrap/2 'shell-backquote 'quote ctx x y beg))
          (else
            (lex-lisp-chezscheme ctx flavor x y beg))))
      ((#\')
        (parsectx-read-char ctx)
        (ast-wrap/2 'quote 'quote ctx x y beg))
      ((#\()               #| ) |#  ; help vscode
        (parsectx-read-char ctx)
        (ast-wrap/2 'lparen 'lparen ctx x y beg))
      ((#\))               #| ( |#  ; help vscode
        (parsectx-read-char ctx)
        (ast-wrap/2 'rparen 'rparen ctx x y beg))
      ((#\,)
        (parsectx-read-char ctx)
        (if (eqv? #\@ (parsectx-peek-char ctx))
          (begin
            (parsectx-read-char ctx)
            (ast-wrap/2 'unquote-splicing 'quote ctx x y beg))
          (ast-wrap/2 'unquote 'quote ctx x y beg)))
      ((#\;)
        ;; handle line comments ourselves, because they may be followed
        ;; by a token not supported by (lex-lisp-chezscheme)
        (parsectx-skip-line ctx #t)
        (lex-lisp ctx flavor))
      ((#\[)
        (parsectx-read-char ctx)
        (ast-wrap/2 'lbrack 'lbrack ctx x y beg))
      ((#\])
        (parsectx-read-char ctx)
        (ast-wrap/2 'rbrack 'rbrack ctx x y beg))
      ((#\`)
        (parsectx-read-char ctx)
        (ast-wrap/2 'quasiquote 'quote ctx x y beg))
      ((#\{)
        (parsectx-read-char ctx)
        (ast-wrap/2 'lbrace 'lbrace ctx x y beg))
      ((#\})
        (parsectx-read-char ctx)
        (ast-wrap/2 'rbrace 'rbrace ctx x y beg))
      (else
        (if (eof-object? ch)
          (ast-wrap/2 ch 'eof ctx x y beg)
          (lex-lisp-chezscheme ctx flavor x y beg))))))


;; minimal wrapper around Chez Scheme (read-token)
;;
;; returns two values:
;;   token value, as an annotation object
;;   token type
(define (lex-lisp-chezscheme ctx flavor x y beg)
  (try
    (let ((pos0 (parsectx-length ctx)))
      (let-values (((type value start end) (read-token (parsectx-in ctx))))
        ;; start, end are usually #f
        (let ((pos1 (and (fixnum? pos0) (parsectx-length ctx))))
          (when (and (fixnum? pos1) (fx>? pos1 pos0))
            ;; (debugf "lex-lisp-chezscheme type=~s value=~s pos0=~s pos1=~s" type value pos0 pos1)
            (parsectx-increment-pos/n ctx (fx- pos1 pos0))))
        (ast-wrap/2 value type ctx x y beg)))

    (catch (ex)
      (let ((l (condition-irritants ex)))
        (cond
          ((and (string? (car l)) (pair? (cdr l)) (pair? (cadr l))
                (string-index (car l) #\~))
            (syntax-errorf ctx (caller-for flavor) (car l) (caadr l)))
          ((format-condition? ex)
            (apply syntax-errorf ctx (caller-for flavor) (condition-message ex) l))
          (else
            (syntax-errorf ctx (caller-for flavor) "~a ~s" (condition-message ex) l)))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; read a lisp string literal starting with double quotes.
;; also supports string literals "..." containing hexadecimal escape sequences \x...;
;;   representing valid UTF-8b codepoints
;;
;; returns two values:
;;   token value: the unescaped string, possibly wrapped in an annotation object
;;   token type: 'atomic
(define (lex-string ctx flavor)
  (let ((csp (charspan))
        (x   (parsectx-pos-x ctx))
        (y   (parsectx-pos-y ctx))
        (beg (parsectx-length ctx)))
    (assert* 'lex-string (eqv? #\" (parsectx-read-char ctx)))
    (let %again ()
      (let ((ch (lex-string-char ctx flavor)))
        (when (char? ch)
          (charspan-insert-right! csp ch))
        (when ch
          (%again))))
    (%assert-next-char-is-separator ctx flavor "string")
    (let ((str (charspan->string*! csp)))
      (ast-wrap/2 str 'atomic ctx x y beg))))


;; read some characters inside a lisp string literal,
;; interpreting escape sequences, and returning the converted character.
;;
;; if it should be called again, returns #t or the converted character.
;; otherwise returns #f.
(define (lex-string-char ctx flavor)
  (let ((ch (parsectx-read-char ctx)))
    (case ch
      ((#\\)
        (lex-string-char-after-backslash ctx flavor))
      ((#\")
        #f)
      (else
        (when (eof-object? ch)
          (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file reading string"))
        ch))))


;; read some characters after #\\ inside a lisp string literal,
;; interpreting escape sequences, and return the corresponding character.
;;
;; returns #t or the converted character.
(define (lex-string-char-after-backslash ctx flavor)
  (let ((ch (parsectx-read-char ctx)))
    (case ch
      ((#\" #\\) ch)
      ((#\a) #\alarm)
      ((#\b) #\backspace)
      ((#\f) #\page)
      ((#\n) #\newline)
      ((#\r) #\return)
      ((#\t) #\tab)
      ((#\v) #\vtab)
      ((#\x)
        (lex-string-hex-sequence ctx flavor 'string))
      ((#\newline #\linefeed #\page #\return)
        (skip-intraline-whitespace ctx))
      ((#\tab #\vtab #\space)
        (skip-intraline-whitespace-newline-intraline-whitespace ctx flavor))
      (else
        (cond
          ((not (char? ch))
            (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file reading string"))
          ((and (eq? flavor 'scheme) (char=? ch #\'))
            ch)
          ((and (eq? flavor 'scheme) (char<=? #\0 ch #\7))
            (read-lisp-string-octal-sequence ch ctx flavor 'string))
          (else
            (syntax-errorf ctx (caller-for flavor) "invalid string character ~s" ch)))))))


;; read an octal escape sequence after "\" inside a string literal,
;; and return the corresponding character.
;;
;; either returns a character or raises an exception.
(define (read-lisp-string-octal-sequence ch ctx flavor bytestring?)
  (let %next ((val (%octal-digit->fixnum ch ctx flavor bytestring?))
              (parsed 1))
    (if (fx=? parsed 3)
      (integer->char val)
      (let ((n (%octal-digit->fixnum (parsectx-read-char ctx) ctx flavor bytestring?)))
        (%next (fxior n (fxarithmetic-shift-left val 3)) (fx1+ parsed))))))


(define (%octal-digit->fixnum ch ctx flavor bytestring?)
  (unless (char? ch)
    (syntax-errorf ctx (caller-for flavor)
      (if (eq? bytestring? 'string)
        "unexpected end-of-file reading string octal escape"
        "unexpected end-of-file reading bytestring octal escape")))
  (if (char<=? #\0 ch #\7)
    (fx- (char->integer ch) 48)
    (syntax-errorf ctx (caller-for flavor)
      (if (eq? bytestring? 'string)
        "invalid character ~s in string octal escape"
        "invalid character ~s in bytestring octal escape")
      ch)))


;; read an hexadecimal escape sequence after "\x" inside a string literal,
;; and return the corresponding character.
;;
;; either returns a character or raises an exception.
(define (lex-string-hex-sequence ctx flavor bytestring?)
  (let %next ((ret 0))
    (let* ((ch (parsectx-peek-char ctx))
           (n  (%hex-digit->fixnum ch)))
      (cond
        (n
          (parsectx-read-char ctx)
          (%next (fxior n (fxarithmetic-shift-left ret 4))))
        ((eqv? ch #\;)
          (parsectx-read-char ctx)
          (integer->char* ret))
        ((eof-object? ch)
          (syntax-errorf ctx (caller-for flavor)
            (if (eq? bytestring? 'string)
              "unexpected end-of-file reading string hex escape"
              "unexpected end-of-file reading bytestring hex escape")))
        (else
          (syntax-errorf ctx (caller-for flavor)
            (if (eq? bytestring? 'string)
              "invalid character ~s in string hex escape"
              "invalid character ~s in bytestring hex escape")
            ch))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; read a lisp bytevector literal starting with sharp and double quotes.
;; supports:
;;   hexadecimal escape sequences \x...; in the range 0-255
;;   hexadecimal escape sequences \u...; representing valid UTF-8b codepoints
;;
;; returns two values:
;;   token value: the unescaped bytevector, possibly wrapped in an annotation object
;;   token type: 'atomic
(define (lex-bytestring ctx flavor)
  (unless (eq? 'scheme flavor)
    (syntax-errorf ctx (caller-for flavor)
      "directive #~a is not allowed in #!r6rs syntax, requires #!scheme syntax" #\"))
  (let ((bsp (bytespan))
        (x   (parsectx-pos-x ctx))
        (y   (parsectx-pos-y ctx))
        (beg (parsectx-length ctx)))
    (assert* 'lex-bytestring (eqv? #\" (parsectx-read-char ctx)))
    (let %again ()
      (let ((ch (lex-bytestring-char ctx flavor)))
        (when (char? ch)
          (bytespan-insert-right/char! bsp ch))
        (when ch
          (%again))))
    (%assert-next-char-is-separator ctx flavor "bytestring")
    (let ((bv (bytespan->bytevector*! bsp)))
      (ast-wrap/2 bv 'atomic ctx x y beg))))


;; read some characters inside a lisp bytevector literal,
;; interpreting escape sequences, and returning the converted byte(s).
;;
;; if it should be called again, returns #t or the converted character.
;; otherwise returns #f.
(define (lex-bytestring-char ctx flavor)
  (let ((ch (parsectx-read-char ctx)))
    (case ch
      ((#\\)
        (lex-bytestring-char-after-backslash ctx flavor))
      ((#\")
        #f)
      (else
        (when (eof-object? ch)
          (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file reading bytestring"))
        ch))))



;; read some characters after #\\ inside a lisp bytestring literal,
;; interpreting escape sequences, and return the corresponding character.
;;
;; returns #t or the converted character.
(define (lex-bytestring-char-after-backslash ctx flavor)
  (let ((ch (parsectx-read-char ctx)))
    (case ch
      ((#\" #\\) ch)
      ((#\a) #\alarm)
      ((#\b) #\backspace)
      ((#\f) #\page)
      ((#\n) #\newline)
      ((#\r) #\return)
      ((#\t) #\tab)
      ((#\u)
        (lex-string-hex-sequence ctx flavor 'bytestring))
      ((#\v) #\vtab)
      ((#\x)
        (let ((ch (lex-string-hex-sequence ctx flavor 'bytestring)))
          (lex-bytestring-char-as-byte ctx flavor ch 'hex)))
      ((#\newline #\linefeed #\page #\return)
        (skip-intraline-whitespace ctx))
      ((#\tab #\vtab #\space)
        (skip-intraline-whitespace-newline-intraline-whitespace ctx flavor))
      (else
        (cond
          ((not (char? ch))
            (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file reading bytestring"))
          ((and (eq? flavor 'scheme) (char=? ch #\'))
            ch)
          ((and (eq? flavor 'scheme) (char<=? #\0 ch #\7))
            (let ((ch (read-lisp-string-octal-sequence ch ctx flavor 'bytestring)))
              (lex-bytestring-char-as-byte ctx flavor ch 'octal)))
          (else
            (syntax-errorf ctx (caller-for flavor) "invalid bytestring character ~s" ch)))))))


;; check that character ch is in the range #\x0 ... #\xff
;; and convert it to a character that can be represented in UTF-8b as a single byte:
;;   if (char<=? #\x0 ch #\x7f) return ch itself
;;   otherwise return ch | #\xDC00 i.e. an unpaired low surrogate used by UTF-8 to represent a single byte in #x80 ... #xff
(define (lex-bytestring-char-as-byte ctx flavor ch octal?)
  (cond
    ((not (and ch (char<=? #\x0 ch #\xff)))
      (syntax-errorf ctx (caller-for flavor)
        (if (eq? octal? 'octal)
          "bytestring octal escape \\~o is not in 0...255. Consider using UTF-8b hexadecimal escape \\uNNNNNN;"
          "bytestring hexadecimal escape \\x~x; is not in 0...255. Consider using UTF-8b hexadecimal escape \\uNNNNNN;")
        (char->integer ch)))
    ((char<? ch #\x80)
      ch)
    (else
      ;; return unpaired surrogate half, caller will convert it to a single byte in #x80 ... #xff
      (integer->char* (fxior #xdc00 (char->integer ch))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; read intraline whitespace after a backslash, followed by a newline and possibly more intraline whitespace.
;;
;; either returns #t or raises an exception.
(define (skip-intraline-whitespace-newline-intraline-whitespace ctx flavor)
  (skip-intraline-whitespace ctx)
  (let ((ch (parsectx-peek-char ctx)))
    ;; https://www.scheme.com/tspl4/grammar.html#grammar:strings
    ;; A line ending is one of:
    ;; 1. a newline character
    ;; 2. a next-line character
    ;; 3. a line-separator character
    ;; 4. a carriage-return character followed by a newline character - NOT IMPLEMENTED
    ;; 5. a carriage return followed by a next-line character  - NOT IMPLEMENTED
    ;; 6. a carriage return not followed by a newline or next-line character
    (unless (memq ch '(#\newline #\linefeed #\page #\return))
      (syntax-errorf ctx (caller-for flavor) "unexpected character ~s after \\<intraline whitespace>" ch)))
  (parsectx-read-char ctx) ; consume newline and similar
  (skip-intraline-whitespace ctx))


;; always returns #t
(define (skip-intraline-whitespace ctx)
  (while (memq (parsectx-peek-char ctx) '(#\tab #\vtab #\space))
    (parsectx-read-char ctx))
  #t)


;; return #t if ch is a scheme separator i.e. ends a token
(define (separator? ch)
  (or (not (char? ch))
      (case ch
        ((#\( #\) #\[ #\] #\{ #\} #\# #\' #\" #\` #\, #\;)
          #t)
        (else
          (char<=? ch #\space)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; read a lisp token starting with "#"
;;
;; returns two values:
;;   token value, possibly wrapped in an annotation object
;;   token type
(define (lex-sharp ctx flavor)
  (assert* 'lex-sharp (eqv? #\# (parsectx-peek-char ctx)))
  (let ((ch  (parsectx-peek-char2 ctx))
        (x   (parsectx-pos-x ctx))
        (y   (parsectx-pos-y ctx))
        (beg (parsectx-length ctx)))
    (unless (char? ch)
      (parsectx-read-char ctx)
      (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file after #"))
    (case ch
      ((#\!)
        (parsectx-read-char ctx) ; skip #\#
        (parsectx-read-char ctx) ; skip #\!
        (let ((value (parsectx-read-directive ctx)))
          (if (symbol? value)
            (case value
              ((bwp eof)
                ;; #!bwp and #!eof are allowed directives only in #!scheme syntax:
                ;;
                ;; #!bwp injects (bwp-object) i.e. broken weak pair in token stream, with type 'atomic
                ;;
                ;; #!eof injects (eof-object) in token stream, with type 'eof simulating an actual end-of-file in input port.
                ;; Reason: it is traditionally used to disable the rest of a file, to help debugging.
                (unless (eq? 'scheme flavor)
                  (syntax-errorf ctx (caller-for flavor)
                    "directive #!~a is not allowed in #!r6rs syntax, requires #!scheme syntax" value))
                (if (eq? 'bwp value)
                  (ast-wrap/2 (bwp-object) 'atomic ctx x y beg)
                  (ast-wrap/2 (eof-object) 'eof ctx x y beg)))
              (else
                ;; cannot switch to other parser here: just return it and let caller switch
                (values (get-parser ctx value (caller-for flavor)) 'parser)))

            ;; (parsectx-read-directive) skipped a whole line.
            ;; read again by calling (lex-lisp)
            (lex-lisp ctx flavor))))
      ((#\")
        (parsectx-read-char ctx) ; skip #\#
        (lex-bytestring ctx flavor))
      ((#\&)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'box 'box ctx x y beg))
      ((#\')
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'syntax 'quote ctx x y beg))
      ((#\()                   #|  )  |# ; help vscode
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'vparen 'vparen ctx x y beg))
      ((#\,)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (if (eqv? #\@ (parsectx-peek-char ctx))
          (begin
            (parsectx-read-char ctx)
            (ast-wrap/2 'unsyntax-splicing 'quote ctx x y beg))
          (ast-wrap/2 'unsyntax 'quote ctx x y beg)))
      ((#\;)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'datum-comment 'quote ctx x y beg))
      ((#\@)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'fasl 'fasl ctx x y beg))
      ((#\[)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'record-brack 'record-brack  ctx x y beg))
      ((#\\)
        (lex-character ctx flavor))
      ((#\`)
        (parsectx-read-char ctx)
        (parsectx-read-char ctx)
        (ast-wrap/2 'quasisyntax 'quote  ctx x y beg))
      ((#\|)
        ;; handle block comments #| ... |# ourselves, because they may be followed
        ;; by a token not supported by (lex-lisp-chezscheme)
        (parsectx-read-char ctx) ; skip #\#
        (parsectx-read-char ctx) ; skip #\|
        (lex-skip-block-comment ctx flavor)
        (lex-lisp ctx flavor))
      ((#\% #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\: #\F #\T #\b #\d #\e #\f #\i #\o #\t #\v #\x #\{)
        ;; #%foo      expands to value '($primitive foo)
        ;; #0... to #9... expand to one of:
        ;;              a sized vector type:
        ;;                 'vnparen       if parsing #NNN(
        ;;                 'vfxnparen     if parsing #NNNvfx(
        ;;                 'vflnparen     if parsing #NNNvfl(
        ;;                 'vsnparen      if parsing #NNNvs(
        ;;              a number value in user-specified radix,        if parsing #NNNrMMM
        ;;              type 'mark i.e. a graph mark,                  if parsing #NNN=
        ;;              type 'insert i.e. a graph reference,           if parsing #NNN#
        ;;              a value '($primitive optimize-level some-name) if parsing #2%... or #3%...
        ;; #:foo      expands to a gensym value
        ;; #F...      expands to the #f value
        ;; #T...      expands to the #t value
        ;; #b...      expands to a binary number value
        ;; #d...      expands to a decimal number value
        ;; #e...      expands to an exact number value
        ;; #f...      expands to the #f value
        ;; #i...      expands to an inexact number value
        ;; #o...      expands to an octal number value
        ;; #t...      expands to the #t value
        ;; #vfl(      expands to type 'vflparen
        ;; #vfx(      expands to type 'vfxparen
        ;; #vs(       expands to type 'vsparen
        ;; #vu8(      expands to type 'vu8paren
        ;; #x...      expands to an hexadecimal number value
        ;; #{foo bar} expands to a gensym value
        (lex-lisp-chezscheme ctx flavor x y beg))
      (else
        (syntax-errorf ctx (caller-for flavor) "invalid sharp-sign prefix #~a" ch)))))


;; read a lisp block comment starting with #| and ending with |#
;; note: block comments can be nested!
;;
;; return unspecified value
(define (lex-skip-block-comment ctx flavor)
  (let ((ch (parsectx-read-char ctx)))
    (unless (char? ch)
      (raise-eof-in-block-comment ctx flavor))
    (case ch
      ((#\#)
        (let ((ch2 (parsectx-read-char ctx)))
          (unless (char? ch)
            (raise-eof-in-block-comment ctx flavor))
          (when (eqv? #\| ch2)
            (lex-skip-block-comment ctx flavor)) ; recurse, read a nested block comment
          (lex-skip-block-comment ctx flavor)))  ; iterate
      ((#\|)
        (let ((ch2 (parsectx-read-char ctx)))
          (unless (char? ch2)
            (raise-eof-in-block-comment ctx flavor))
          (unless (eqv? #\# ch2)
            (lex-skip-block-comment ctx flavor)))) ; iterate, unless we found |#
      (else
        (lex-skip-block-comment ctx flavor)))))  ; iterate


(define (raise-eof-in-block-comment ctx flavor)
  (syntax-errorf ctx (caller-for flavor) "unexpected end-of-file reading block comment"))


;; read a lisp character literal starting with #\
;; also supports character literals #\x... representing valid UTF-8b codepoints
;;
;; returns two values:
;;   token value: the character value, possibly wrapped in an annotation object
;;   token type: 'atomic
(define (lex-character ctx flavor)
  (assert* 'lex-character (eqv? #\# (parsectx-read-char ctx)))
  (assert* 'lex-character (eqv? #\\ (parsectx-read-char ctx)))
  (let* ((ch (parsectx-peek-char ctx))
         (x   (parsectx-pos-x ctx))
         (y   (parsectx-pos-y ctx))
         (beg (parsectx-length ctx))
         (ret (if (parsectx-is-simple-identifier-char? ch)
                (let ((name (parsectx-read-simple-identifier ctx)))
                  (%char-name->char ctx flavor name))
                (parsectx-read-char ctx)))) ; consume and return peeked char
    (%assert-next-char-is-separator ctx flavor "character")
    (ast-wrap/2 ret 'atomic ctx x y beg)))


;; standard character names
(define %char-names (hashtable string-hash string=?
   "alarm" #\alarm "backspace" #\backspace "delete" #\delete "esc" #\esc
   "linefeed" #\linefeed "newline" #\newline "page" #\page "return" #\return
   "space" #\space "tab" #\tab "vtab" #\vtab))


;; if name contains exactly three octal digits in the range 000 ... 377,
;; the convert them to a number and return (integer->char) of such number.
;;
;; This is a Chez Scheme extension and should be enabled only in #!scheme syntax.
(define (%chezscheme-octal-char name)
  (and (fx=? 3 (string-length name))
       (char<=? #\0 (string-ref name 0) #\3)
       (char<=? #\0 (string-ref name 1) #\7)
       (char<=? #\0 (string-ref name 2) #\7)
       (integer->char (string->number name 8))))


;; convert character name stored in string
;; to non-standard character allowed by Chez Scheme (char-name)
(define (%chezscheme-char-name name)
  (char-name (string->symbol name)))


;; convert a character name into a character
(define (%char-name->char ctx flavor name)
  (let ((ch0 (string-ref name 0)))
    (cond
      ((fx=? 1 (string-length name))
        ch0)
      ((char=? #\x ch0)
        ;; (integer->char*) allows all valid UTF-8b codepoints,
        ;; which are a superset of valid UTF-8 codepoints.
        (integer->char* (%hex-digits->fixnum name 1 (string-length name))))
      (else
        (let* ((ret (hashtable-ref %char-names name #f))
               (ext (or ret
                        (%chezscheme-octal-char name)
                        (%chezscheme-char-name name))))
          (cond
            (ret ret)
            (ext
              (unless (eq? 'scheme flavor)
                (syntax-errorf ctx (caller-for flavor)
                  "character name #\\~a is not allowed in #!r6rs syntax, requires #!scheme syntax" name))
              ext)
            (else
              (syntax-errorf ctx (caller-for flavor) "invalid character name #\\~a" name))))))))


;; parse characters in range [start, end) of string str
;; as a hexadecimal number, and return such number.
;;
;; returns #f if range is empty or some character in specified range
;; is not a hexadecimal digit [0-9A-Fa-f]
(define (%hex-digits->fixnum str start end)
  (and (fx<? start end)
    (let ((ret 0))
      (do ((i start (fx1+ i)))
          ((or (fx>=? i end) (not ret))
            ret)
        (let ((n (%hex-digit->fixnum (string-ref str i))))
          (set! ret (and n (fxior n (fxarithmetic-shift-left ret 4)))))))))


;; convert a character containing a hexadecimal digit
;; to the numerical value of such digit:
;;   #\0 -> 0
;;   #\1 -> 1
;;   ...
;;   #\9 -> 9
;;   #\A or #\a -> 10
;;   #\B or #\b -> 11
;;   ...
;;   #\F or #\f -> 15
;;
;; returns #f in all other cases
(define (%hex-digit->fixnum ch)
  (let ((x (char->integer ch)))
    (cond
      ((char<=? #\0 ch #\9)
        (fx- x 48))
      ((char<=? #\A ch #\F)
        (fx- x 55))
      ((char<=? #\a ch #\f)
        (fx- x 87))
      (else
        #f))))

(define (%assert-next-char-is-separator ctx flavor label)
  (let ((ch (parsectx-peek-char ctx)))
    (case ch
      ((#\tab #\newline #\vtab #\page #\return #\space
        #\" #\# #\' #\( #\) #\, #\; #\[ #\] #\` #\{ #\})
       (void))
      (else
       (when (and (char? ch) (char>=? ch #\space))
         (syntax-errorf ctx (caller-for flavor) (string-append "invalid delimiter ~s for " label) ch))))))
