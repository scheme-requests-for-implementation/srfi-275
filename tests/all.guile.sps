;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6))
        (only (rename (srfi :1)
                      (take list-take)
                      (drop list-drop)
                      (remove list-remove))
              map! list-take list-drop list-remove last list-copy)
        (srfi :13)
        (srfi :14)
        (srfi :28)

        (srfi :64)
        #;(srfi srfi-158)
        #;(srfi srfi-194)
        #;(srfi srfi-252)

        (srfi :275 iri)
        (srfi :275 uri)
        (srfi :275 normalize)
        (srfi :275 path)
        (srfi :275 utils))

#| Inline internal utility procedures which aren't exported
   in the (srfi :275) namespace: |#

(define (list-set-with! lst k proc)
  (let ([x (list-ref lst k)])
    (list-set! lst k (proc x))))

(define (reverse+length lst)
  (let loop ([lst lst] [k 0] [acc '()])
    (if (null? lst)
        (values acc k)
        (loop (cdr lst) (fx+ k 1) (cons (car lst) acc)))))

#| The sample implementation now gets the init directly, rather than using
   this procedure, but it's advantageous to compare it to behaviour defined
   with this procedure, when testing merge-paths: |#
(define (list-index-right pred? lst)
  (let-values ([(rev len) (reverse+length lst)])
    (let loop ([rev rev] [k (fx- len 1)])
      (cond [(null? rev) #f]
            [(pred? (car rev)) k]
            [else (loop (cdr rev) (fx- k 1))]))))

(define (list-init+last lst)
  (if (null? lst)
      (assertion-violation 'list-init+last "list was empty" lst)
      (let* ([last #f]
             [init (let loop ([pool lst])
                     (cond [(not (pair? pool))
                            (assertion-violation 'list-init+last "not a proper list" lst)]
                           [(null? (cdr pool))
                            (set! last (car pool))
                            '()]
                           [else
                            (cons (car pool) (loop (cdr pool)))]))])
        (values init last))))

(define (replicate n f)
  (cond [(not (and (fixnum? n) (fx>=? n 0)))
         (assertion-violation 'replicate "not a non-negative integer" n)]
        [(not (procedure? f))
         (assertion-violation 'replicate "not a procedure" f)]
        [else
         (let loop ([k 0])
           (if (fx=? k n)
               '()
               (cons (f) (loop (fx+ k 1)))))]))

(define uri-path-string (compose path->string uri-path))
(define iri-path-string (compose path->string iri-path))

(define (shift-percent-encoding k) (fx+ k 256))

(define char->u8-list
  (compose bytevector->u8-list string->utf8 string))

(define (hex-digit n)
  (if (fx<? n 10)
      (fx+ 48 n)
      (fx+ 55 n)))

(define (percent-encoding->u8-list %enc)
  (call-with-values (lambda () (fxdiv-and-mod %enc 16))
    (lambda (char0 char1)
      (list #x25 (hex-digit char0) (hex-digit char1)))))

(define u8-list->string
  (compose utf8->string u8-list->bytevector))

(define percent-encoding->string
  (compose u8-list->string percent-encoding->u8-list))

(define (char->percent-encoded-string char)
  (let* ([octets (char->u8-list char)]
         [encoded (map percent-encoding->string octets)])
    (string-concatenate encoded)))

;; Call proc over path segments
(define (path-ap path proc)
  (if (relative-path? path)
      (list->relative-path (proc (path-segments path)))
      (list->absolute-path (proc (path-segments path)))))

(include "test-misc.sps")
(include "test-parse.sps")
(include "test-path.sps")
(include "test-normalize.sps")
(include "test-relative.sps")
(include "test-setters.sps")

#|
   Test properties which generalise the test cases above
|#
#;(define *length* 12)
#;(define *iterations* 2500)

#;(include "test/properties.sps")
#;(include "test/test-parse-properties.sps")
#;(include "test/test-escaped-properties.sps")
#;(include "test/test-path-properties.sps")
#;(include "test/test-normalize-properties.sps")
#;(include "test/test-relative-properties.sps")
