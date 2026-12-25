;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   No nice way to vary the character set in a variadic procedure like this,
   so the URI and IRI-specific versions of these are preferable, or the
   above `vector->*-path' procedures.

   Procedure input is similar to the following Racket procedure:

   https://docs.racket-lang.org/reference/Manipulating_Paths.html#%28def._%28%28quote._~23~25kernel%29._build-path%29%29

   However, the `base' initial argument, if it's a path, is merged using
   the above `merge-paths' procedure, so that it's similar to how relative
   references are resolved against a base.
|#
(define build-path
  (let ([shim-relative-path
         (lambda (segments)
           (make-raw-relative-path
            (path-raw-segments
             (%list->absolute-path segments #f 'build-path))))])
    (case-lambda
     [()
      (make-raw-relative-path '())]
     [(base . segments)
      (cond
       [(empty-path? base) (%list->relative-path segments #f 'build-path)]
       [(path? base)       (merge-paths base (shim-relative-path segments) #f)]
       [(string? base)     (%list->relative-path (cons base segments) #f 'build-path)]
       [else
        (assertion-violation 'build-path
                             "initial segment is not a path or string segment" base)])])))
#|
   Dot segments removal
|#
(define (remove-dot-segments path)
  (if (not (path? path))
      (assertion-violation 'remove-dot-segments "not a path" path)
      (let ([undotted (remove-dot-segments* (path-raw-segments path))])
        (cond [(null? undotted)
               (if (relative-path? path)
                   (make-raw-relative-path '())
                   (make-raw-absolute-path '()))]
              [(null? (cdr undotted))
               (cond [(and (relative-path? path)
                           (u16vector-empty? (car undotted)))
                      (make-raw-relative-path '())]
                     [(and (absolute-path? path)
                           (u16vector-empty? (car undotted)))
                      (make-raw-absolute-path '())]
                     [(relative-path? path)
                      (make-raw-relative-path `(,(car undotted)))]
                     [else
                      (make-raw-absolute-path `(,(car undotted)))])]
              [(absolute-path? path)
               (make-raw-absolute-path undotted)]
              [(and (relative-path? path)
                    (u16vector-empty? (car undotted)))
               (let ([candidate (cdr undotted)])
                 (if (and (pair? candidate)
                          (null? (cdr candidate))
                          (u16vector-empty? (car candidate)))
                     (make-raw-absolute-path '())
                     (make-raw-absolute-path candidate)))]
              [else
               (make-raw-relative-path undotted)]))))

(define (current-wd) (u16vector #x2E))
(define (parent-wd) (u16vector #x2E #x2E))

(define (current-wd? seq) (u16vector= seq (current-wd)))
(define (parent-wd? seq) (u16vector= seq (parent-wd)))

(define (remove-dot-segments* segments)
  (let loop ([segments segments]
             [trailing-slash? #f]
             [acc '()])
    (cond [(null? segments)
           (if trailing-slash?
               (reverse (cons (u16vector) acc))
               (reverse acc))]
          [(current-wd? (car segments))
           (loop (cdr segments) #t acc)]
          [(parent-wd? (car segments))
           (loop (cdr segments) #t (if (pair? acc) (cdr acc) acc))]
          [else
           (loop (cdr segments) #f (cons (car segments) acc))])))

(define merge-paths
  (case-lambda
   [(base-path ref-path)
    (merge-paths base-path ref-path #f)]
   [(base-path ref-path base-has-auth?)
    (cond [(not (path? ref-path))
           (assertion-violation 'merge-paths "not a path" ref-path)]
          [(and base-has-auth? (empty-path? base-path))
           (make-raw-absolute-path (path-raw-segments (copy-path ref-path)))]
          [(empty-path? base-path)
           (copy-path ref-path)]
          [(not (path? base-path))
           (assertion-violation 'merge-paths "base is not a path" base-path)]
          [(and (absolute-path? base-path)
                (null? (path-raw-segments base-path)))
           #| An empty absolute path still has a leading slash, that is there
              really is a slash at position 0, unlike for relative paths: |#
           (make-raw-absolute-path (path-raw-segments ref-path))]
          [else
           (call-with-values (lambda () (list-init+last (path-raw-segments base-path)))
             (lambda (init _)
               (if (absolute-path? base-path)
                   (make-raw-absolute-path (append init (path-raw-segments ref-path)))
                   (make-raw-relative-path (append init (path-raw-segments ref-path))))))])]))
