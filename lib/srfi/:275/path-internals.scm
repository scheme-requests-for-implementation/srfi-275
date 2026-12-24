;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   Path record type
|#
(define-record-type path
  (fields (mutable raw-segments path-raw-segments set-path-raw-segments!))
  (sealed #f) (opaque #t))

(define-record-type (relative-path make-raw-relative-path relative-path?)
  (parent path) (sealed #t) (opaque #t))

(define-record-type (absolute-path make-raw-absolute-path absolute-path?)
  (parent path) (sealed #t) (opaque #t))

(define (empty-path) (make-raw-relative-path '()))
(define (empty-absolute-path) (make-raw-absolute-path '()))

(define (copy-path path)
  (if (absolute-path? path)
      (make-raw-absolute-path (map u16vector-copy (path-raw-segments path)))
      (make-raw-relative-path (map u16vector-copy (path-raw-segments path)))))

(define (path-ref path k)
  (guard (ex [(and (who-condition? ex)
                   (eq? (condition-who ex) 'list-ref))
              (assertion-violation 'path-ref "not a valid index for path" k path)]
             [else
              (raise-continuable ex)])
    (if (path? path)
        (let ([raw-segment (list-ref (path-raw-segments path) k)])
          (decode-raw-component->string raw-segment 'path-ref #f))
        (assertion-violation 'path-ref "not a path" path))))

(define (%path-set! path k x who)
  (guard (ex [(and (who-condition? ex)
                   (eq? (condition-who ex) 'list-set!))
              (apply assertion-violation
                     who
                     (condition-message ex)
                     (condition-irritants ex))]
             [else
              (raise-continuable ex)])
    (if (path? path)
        (let ([raw-segment (string->raw-segment x char-set:empty 'path-set! path k)])
          (list-set! (path-raw-segments path)
                     k raw-segment))
        (assertion-violation 'path-set! "not a path" path))))

(define (path-set! path k x)
  (%path-set! path k x 'path-set!))

(define (path-update path k x)
  (if (not (path? path))
      (assertion-violation "not a path" path)
      (let ([tgt (copy-path path)])
        (%path-set! tgt k x 'path-update)
        tgt)))

(define (path-length path)
  (if (path? path)
      (length (path-raw-segments path))
      (assertion-violation 'path-length "not a path" path)))

(define (%path=? A B)
  (cond [(not (path? A))
         (assertion-violation 'path=? "not a path" A)]
        [(not (path? B))
         (assertion-violation 'path=? "not a path" B)]
        [else
         (list=
          u16vector=
          (path-raw-segments A)
            (path-raw-segments B))]))

(define path=?
  (case-lambda
   [(path1 path2)
    (%path=? path1 path2)]
   [(path1 path2 . path*)
    (let loop ([curr path1] [pool (cons path2 path*)])
      (or (null? pool)
          (and (%path=? curr (cdr pool))
               (loop (car pool) (cdr pool)))))]))

#|
   Paths admit the repertoire of URIs and the UCS
|#
(define char-set:path
  (char-set-union char-set:uri char-set:ucschar))

#|
   Like the Racket procedure, but we generalise the check from non-null to
   char-set:path, which is the union of char-set:uri and char-set:ucschar.
|#
(define (path-string? path)
  (or (path? path)
      (and (string? path)
           (string-every (lambda (char)
                           (char-set-contains? char-set:path char))
                         path))))

#|
   Helper procedures for path shape
|#
(define (empty-initial-segment? segments)
  (and (not (null? segments))
       (u16vector-empty? (car segments))))

(define (pseudo-absolute-path? path)
  (and (relative-path? path)
       (empty-initial-segment? (path-raw-segments path))))

(define (empty-path? x)
  (and (relative-path? x)
       (null? (path-raw-segments x))))

(define (rfc3987-path-abempty? x)
  (or (absolute-path? x)
      (empty-path? x)))

(define (rfc3987-path-absolute? x)
  (and (absolute-path? x)
       (or (null? (path-raw-segments x))
           (not (u16vector-empty?
                 (car (path-raw-segments x)))))))

(define (rfc3987-path-rootless? x)
  (and (relative-path? x)
       (not (null? (path-raw-segments x)))
       (not (u16vector-empty?
             (car (path-raw-segments x))))))

(define (rfc3987-path-noscheme? x)
  (and (relative-path? x)
       (not (null? (path-raw-segments x)))
       (not (u16vector-any
             (lambda (x) (fx=? x #x3A))
             (car (path-raw-segments x))))))

#|
   String conversion
|#
(define (path->string path)
  (if (not (path? path))
      (assertion-violation 'path->string "not a path" path)
      (let ([segments
             (map (lambda (segment)
                    (decode-raw-component->string segment 'path->string #f))
                  (path-raw-segments path))])
        (cond
         [(relative-path? path)
          (string-join segments "/")]
         [(and (absolute-path? path)
               (not (null? segments)))
          (string-join (cons "" segments) "/")]
         [else
          "/"]))))

(define (path-segments path)
  (if (not (path? path))
      (assertion-violation 'path-segments "not a path" path)
      (map (lambda (segment)
             (decode-raw-component->string segment 'path-segments #f))
           (path-raw-segments path))))
