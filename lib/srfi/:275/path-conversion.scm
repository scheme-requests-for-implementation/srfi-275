;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define (string->raw-segment str escape-these who par idx)
  (cond
   [(not (string? str)) (assertion-violation who "segment is not a string" str idx par)]
   [(string-null? str)  (u16vector)]
   [else
    (let ([port (open-string-input-port str)])
      (let loop ([acc '()])
        (let ([curr (get-char port)])
          (cond
           [(eof-object? curr)
            (reverse-list->u16vector acc)]
           [(char=? curr #\%)
            (loop (append (consume-escapes port who) acc))]
           [(char=? curr #\/)
            (loop (cons 303 acc))]
           [(char-set-contains? escape-these curr)
            (loop (append (reverse-escape-utf8-octets curr) acc))]
           [(char-set-contains? char-set:reserved curr)
            (loop (cons (char->integer curr) acc))]
           [(char-set-contains? char-set:uri-unreserved curr)
            (loop (cons (char->integer curr) acc))]
           [(char-set-contains? char-set:ucschar curr)
            (loop (append (char->reverse-u8-list curr) acc))]
           [else
            (loop (append (reverse-escape-utf8-octets curr) acc))]))))]))

(define (consume-string-segments port acc who mkpath)
  (let loop ([rsegment '()] [acc acc])
    (let ([curr (get-char port)])
      (cond
        [(eof-object? curr)
         (if (and (null? acc) (null? rsegment))
             (mkpath '())
             (mkpath (reverse (cons (reverse-list->u16vector rsegment)
                                    acc))))]
        [(char=? curr #\%)
         (loop (append (consume-escapes port who) rsegment) acc)]
        [(char=? curr #\/)
         (loop '() (cons (reverse-list->u16vector rsegment) acc))]
        [(char-set-contains? char-set:reserved curr)
         (loop (cons (char->integer curr) rsegment) acc)]
        [(char-set-contains? char-set:uri-unreserved curr)
         (loop (cons (char->integer curr) rsegment) acc)]
        [(char=? curr #\@)
         (loop (cons #x40 rsegment) acc)]
        [(char-set-contains? char-set:ucschar curr)
         (loop (append (char->reverse-u8-list curr) rsegment) acc)]
        [else
         (loop (append (reverse-escape-utf8-octets curr) rsegment) acc)]))))

#|
   This variant throws an error if we land on a colon, since the
   path's first segment could otherwise be mistaken for scheme.
|#
(define (consume-string-segments/noscheme port who)
  (let loop ([rsegment '()] [acc '()])
    (let ([curr (get-char port)])
      (cond
        [(eof-object? curr)
         (if (and (null? acc) (null? rsegment))
             (make-raw-relative-path '())
             (make-raw-relative-path (reverse (cons (reverse-list->u16vector rsegment)
                                                    acc))))]
        [(char=? curr #\%)
         (loop (append (consume-escapes port who) rsegment) acc)]
        [(char=? curr #\/)
         (consume-string-segments port
                                  (cons (reverse-list->u16vector rsegment) acc)
                                  who
                                  make-raw-relative-path)]
        [(char=? curr #\:)
         #| Check this after whether to escape, because if it's in the
            clear, then we need to prefix the path with dot+slash |#
         (loop (cons #x3A rsegment) (list (u16vector #x2E)))]
        [(char-set-contains? char-set:reserved curr)
         (loop (cons (char->integer curr) rsegment) acc)]
        [(char-set-contains? char-set:uri-unreserved curr)
         (loop (cons (char->integer curr) rsegment) acc)]
        [(char-set-contains? char-set:ucschar curr)
         (loop (append (char->reverse-u8-list curr) rsegment) acc)]
        [else
         (loop (append (reverse-escape-utf8-octets curr) rsegment) acc)]))))

(define string->absolute-path
  (case-lambda
   [(str)
    (string->absolute-path str #f)]
   [(str nonempty-ini?)
    (cond [(not (string? str))
           (assertion-violation 'string->absolute-path "not a string" str)]
          [(string-null? str)
           (error 'string->absolute-path "string was empty" str)]
          [else
           (let* ([port (open-string-input-port str)]
                  [ini (get-char port)])
             (cond [(or (eof-object? ini) (not (char=? ini #\/)))
                    (error 'string->absolute-path "string did not start with slash" str)]
                   [(and nonempty-ini? (equal? (lookahead-char port) #\/))
                    (error 'string->absolute-path "initial segment was empty" str)]
                   [else
                    (consume-string-segments port '()
                                             'string->absolute-path make-raw-absolute-path)]))])]))

(define string->relative-path
  (case-lambda
   [(str)
    (string->relative-path str #f)]
   [(str noscheme?)
    (cond [(not (string? str))
           (assertion-violation 'string->relative-path "not a string" str)]
          [(string-null? str)
           (error 'string->relative-path "string was empty" str)]
          [else
           (let* ([port (open-string-input-port str)]
                  [fwd (lookahead-char port)])
             (if (or (eof-object? fwd) (not (char=? fwd #\/)))
                 (if noscheme?
                     (consume-string-segments/noscheme port 'string->relative-path)
                     (consume-string-segments port '() 'string->relative-path make-raw-relative-path))
                 (error 'string->relative-path "string started with a slash" str)))])]))

(define (string->path str)
  (cond [(not (string? str))
         (assertion-violation 'string->path "not a string" str)]
        [(string-null? str)
         (make-raw-relative-path '())]
        [(char=? (string-ref str 0) #\/)
         (string->absolute-path str)]
        [else
         (string->relative-path str)]))

(define (%list->absolute-path segments nonempty-ini? who)
  (cond [(null? segments)
         (make-raw-absolute-path '())]
        [(not (pair? segments))
         (assertion-violation who "not a proper list of string segments" segments)]
        [(not (string? (car segments)))
         (error who "segment is not a string" (car segments) 0 segments)]
        [(and nonempty-ini? (string-null? (car segments)))
         (error who "segment is empty" (car segments) 0 segments)]
        [else
         (let loop ([pool segments] [k 0] [acc '()])
           (cond [(null? pool)
                  (make-raw-absolute-path (reverse acc))]
                 [(not (pair? pool))
                  (assertion-violation who "not a proper list of string segments" segments)]
                 [else
                  (let ([curr (string->raw-segment (car pool)
                                                   char-set:empty who segments k)])
                    (loop (cdr pool) (fx+ k 1) (cons curr acc)))]))]))

(define (%list->relative-path segments noscheme? who)
  (cond [(null? segments)
         (make-raw-relative-path '())]
        [(not (pair? segments))
         (assertion-violation who "not a proper list of string segments" segments)]
        [else
         (let ([ini (string->raw-segment (car segments)
                                         char-set:empty who segments 0)])
           (if (u16vector-empty? ini)
               (error who "segment is empty" (car segments) 0 segments)
               (let loop ([pool segments] [k 0] [acc '()])
                 (cond [(null? pool)
                        (if (and noscheme? (u16vector-any (lambda (x) (fx=? x #x3A)) ini))
                            (make-raw-relative-path (cons (u16vector #x2E) (reverse acc)))
                            (make-raw-relative-path (reverse acc)))]
                       [(not (pair? pool))
                        (assertion-violation who "not a proper list of string segments" segments)]
                       [else
                        (let ([curr (string->raw-segment (car pool)
                                                         char-set:empty who segments k)])
                          (loop (cdr pool) (fx+ k 1) (cons curr acc)))]))))]))

(define list->absolute-path
  (case-lambda
   [(lst)                (%list->absolute-path lst #f 'list->absolute-path)]
   [(lst nonempty-init?) (%list->absolute-path lst nonempty-init? 'list->absolute-path)]))

(define list->relative-path
  (case-lambda
   [(lst)           (%list->relative-path lst #f 'list->relative-path)]
   [(lst noscheme?) (%list->relative-path lst noscheme? 'list->relative-path)]))
