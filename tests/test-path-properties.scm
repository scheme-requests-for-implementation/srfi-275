;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define-syntax (run-path-tests stx)
  (syntax-case stx ()
    [(_ cs:segment n iter)
     #'(begin
         (define (insert-colon segment)
           (insert-somewhere segment ":"))

         (define gen-range make-random-integer-generator)

         (test-begin (format "rfc3987-path-abempty? predicate (~a)" 'cs:segment))

         (test-property rfc3987-path-abempty?
                        (list (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property rfc3987-path-abempty?
                        (list (make-absolute-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (test-property rfc3987-path-abempty?
                        (list (make-abempty-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property rfc3987-path-abempty?
                        (list (make-absolute-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-end)



         (test-begin (format "rfc3987-path-absolute? predicate (~a)" 'cs:segment))

         (test-property rfc3987-path-absolute?
                        (list (make-absolute-path-generator (gen-range 0 n) (gen-range 0 n)cs:segment #t #t))
                        iter)
         (test-property-expect-fail rfc3987-path-absolute?
                                    (list (gmap (lambda (segs) (list->absolute-path (cons "" (cdr segs))))
                                                (make-absolute-path-generator (gen-range 0 n) (gen-range 0 n)cs:segment #t #t)))
                                    iter)

         (test-property rfc3987-path-absolute?
                        (list (make-absolute-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property-expect-fail rfc3987-path-absolute?
                                    (list (gmap (lambda (segs) (list->absolute-path (cons "" (cdr segs))))
                                                (make-absolute-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t)))
                                    iter)
         (test-end)



         (test-begin (format "rfc3987-path-rootless? predicate (~a)" 'cs:segment))

         (test-property rfc3987-path-rootless?
                        (list (make-rootless-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property rfc3987-path-rootless?
                        (list (make-noscheme-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (test-property rfc3987-path-rootless?
                        (list (make-rootless-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property rfc3987-path-rootless?
                        (list (make-noscheme-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-end)



         (test-begin (format "rfc3987-path-noscheme? predicate (~a)" 'cs:segment))

         (test-property rfc3987-path-noscheme?
                        (list (make-noscheme-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property rfc3987-path-noscheme?
                        (list (make-noscheme-path-string-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property-expect-fail rfc3987-path-noscheme?
                                    (list (gmap (lambda (segs) (list->relative-path (cons (insert-colon (car segs)) (cdr segs))))
                                                (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n)
                                                                                  (char-set-delete cs:segment #\:) #f #t)))
                                    iter)
         (test-property rfc3987-path-noscheme?
                        (list (gmap (lambda (segs) (list->relative-path (cons (car segs) (map insert-colon (cdr segs)))))
                                    (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n)
                                                                      (char-set-delete cs:segment #\:) #f #t)))
                        iter)
         (test-property-expect-fail rfc3987-path-noscheme?
                                    (list (gmap (lambda (segs) (string->relative-path (string-join (cons (insert-colon (car segs)) (cdr segs)) "/")))
                                                (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n)
                                                                                  (char-set-delete cs:segment #\:) #f #t)))
                                    iter)
         (test-property rfc3987-path-noscheme?
                        (list (gmap (lambda (segs) (string->relative-path (string-join (cons (car segs) (map insert-colon (cdr segs))) "/")))
                                    (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n)
                                                                      (char-set-delete cs:segment #\:) #f #t)))
                        iter)
         (test-end)

       ;;;

         (test-begin (format "build-path (~a)" 'cs:segment))

         ;; call build-path on an arbitrary set of segments
         (test-property (lambda (lst) (equal? lst (path-segments (apply build-path lst))))
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         ;; reject path with empty initial segment
         (test-property-expect-fail (lambda (lst) (apply build-path "" (cdr lst)))
                                    (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)
         (test-property-expect-fail (lambda (lst) (apply build-path (empty-path) "" (cdr lst)))
                                    (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)
         (test-end)



         (test-begin (format "list->relative-path (~a)" 'cs:segment))

         (test-property (lambda (lst) (equal? lst (path-segments (list->relative-path lst))))
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; reject empty initial segment (implies leading slash)
         (test-property-expect-fail (lambda (lst) (list->relative-path (cons "" lst)))
                                    (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)

         (define (prefixed-dot-property lst)
           (let ([segs0 (cons (insert-colon (car lst)) (cdr lst))])
             (equal? (cons "." segs0)
                     (path-segments (list->relative-path segs0 #t)))))

         (define (nonini-dot-property lst)
           (let* ([segs0 (cons (car lst) (map insert-colon (cdr lst)))]
                  [repr (list->relative-path segs0 #t)])
             (equal? segs0 (path-segments repr))))

         (test-property prefixed-dot-property
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         ;; accept any non-initial segments with colons in them
         (test-property nonini-dot-property
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)
         (test-end)



         (test-begin (format "list->absolute-path (~a)" 'cs:segment))

         (test-property (lambda (lst) (equal? lst (path-segments (list->absolute-path lst))))
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; list->absolute-path when second argument is (default) #f permits empty initial segment
         (test-property (lambda (lst) (equal? (cons "" lst) (path-segments (list->absolute-path (cons "" lst)))))
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; whereas errors if second argument is #t
         (test-property-expect-fail (lambda (lst) (equal? (cons "" lst) (path-segments (list->absolute-path (cons "" lst) #t))))
                                    (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)
         (test-end)



         (test-begin (format "escape of slashes within segment (~a)" 'cs:segment))

         (define (insert-slash segment)
           (if (fxzero? (random 2)) segment (insert-somewhere segment "/")))

         (define (segment-slash segment)
           (let ([a (string-fold-right (lambda (char prev)
                                         (if (char=? char #\/)
                                             (cons* #\% #\2 #\F prev)
                                             (cons char prev)))
                                       '() segment)])
             (list->string a)))

         (define (escaped-slash-property proc . args)
           (lambda (lst)
             (let* ([with-bare (map insert-slash lst)]
                    [with-nonbare (map segment-slash with-bare)]
                    [res (apply proc with-bare args)])
               (equal? (path-segments res)
                       with-nonbare))))

         (test-property (escaped-slash-property (lambda (lst) (apply build-path lst)))
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         (test-property (escaped-slash-property list->relative-path)
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         (test-property (escaped-slash-property list->relative-path #t)
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         (test-property (escaped-slash-property list->absolute-path)
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         (test-property (escaped-slash-property list->absolute-path #t)
                        (list (make-absolute-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         (test-end)



         (test-begin (format "string->relative-path (~a)" 'cs:segment))

         (define (string->relative-path-property lst . args)
           (let ([repr (apply string->relative-path (string-join lst "/") args)])
             (equal? lst (path-segments repr))))

         (test-property string->relative-path-property
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; reject empty initial segment (implies leading slash)
         (test-property-expect-fail (lambda (lst) (string->relative-path-property  (cons "" lst)))
                                    (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)

         (define (noscheme-prefixed-property lst)
           (let* ([segs0 (cons (insert-colon (car lst)) (cdr lst))]
                  [repr (string->relative-path (string-join segs0 "/") #t)])
             (equal? (cons "." segs0) (path-segments repr))))

         (define (noscheme-nonini-property lst)
           (let* ([segs0 (cons (car lst) (map insert-colon (cdr lst)))]
                  [repr (string->relative-path (string-join segs0 "/") #t)])
             (equal? segs0 (path-segments repr))))

         (test-property noscheme-prefixed-property
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)

         ;; accept any non-initial segments with colons in them
         (test-property noscheme-nonini-property
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t))
                        iter)
         (test-end)



         (test-begin (format "string->absolute-path (~a)" 'cs:segment))

         (define (string->absolute-path-property lst . args)
           (let* ([str (string-append "/" (string-join lst "/"))]
                  [repr (apply string->absolute-path str args)])
             (equal? lst (path-segments repr))))

         (define (rfc3987-absolute-path-property lst . args)
           (let* ([str (string-append "//" (string-join lst "/"))]
                  [repr (apply string->absolute-path str args)])
             #| This is special-cased for a null list of generated segments, as if the
                generated segments are non-null, the first segment is of that generated,
                not "". |#
             (if (null? lst)
                 (equal? (path-segments repr) '("" ""))
                 (equal? (path-segments repr) (cons "" lst)))))

         (test-property string->absolute-path-property
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; list->absolute-path when second argument is (default) #f permits empty initial segment
         (test-property rfc3987-absolute-path-property
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         ;; whereas errors if second argument is #t
         (test-property-expect-fail (lambda (lst) (rfc3987-absolute-path-property lst #t))
                                    (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                                    iter)
         (test-end)



         (test-begin (format "path serialisation (~a)" 'cs:segment))

         (define (path-serialise-property lst . args)
           (let ([repr (apply list->relative-path lst args)]
                 [tgt (string-join lst "/")])
             (string=? tgt (path->string repr))))

         (define (path-serialise-property/abs lst . args)
           (let ([repr (apply list->absolute-path lst args)]
                 [tgt (string-append "/" (string-join lst "/"))])
             (string=? tgt (path->string repr))))

         (test-property path-serialise-property
                        (list (make-rootless-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (test-property (lambda (lst) (path-serialise-property lst #t))
                        (list (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (test-property path-serialise-property/abs
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (test-property (lambda (lst) (path-serialise-property/abs lst #t))
                        (list (make-absolute-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-end)



         (test-begin (format "merge-paths (~a)" 'cs:segment))

         (define (merge-base+empty-property ref)
           (let ([merged (merge-paths (empty-path) ref #t)])
             (and (absolute-path? merged)
                  (equal? (path-segments merged)
                          (path-segments ref)))))

         (test-property merge-base+empty-property
                        (list (make-rootless-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-property merge-base+empty-property
                        (list (make-noscheme-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)

         (define (merge-other-property base ref)
           (let ([merged (merge-paths base ref)]
                 [target-segments (append (path-segments base) (path-segments ref))]
                 [up-to (if (null? (path-segments base))
                            0
                            (list-index-right string? (path-segments base)))])
             (if (not up-to)
                 (path=? merged ref)
                 (let ([lead (list-take (path-segments base) up-to)]
                       [rest (path-segments ref)])
                   (if (absolute-path? base)
                       (path=? merged (list->absolute-path (append lead rest)))
                       (path=? merged (list->relative-path (append lead rest))))))))

         (test-property merge-other-property
                        (list (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t)
                              (make-rootless-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t))
                        iter)
         (test-end)



         (test-begin (format "remove-dot-segments (~a)" 'cs:segment))

         (define (rmdots-unchanged-property path)
           (path=? path (remove-dot-segments path)))

         #| Path without dotted segments remains unchanged |#
         (test-property rmdots-unchanged-property
                        (list (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #f))
                        iter)
         (test-property rmdots-unchanged-property
                        (list (make-rootless-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #f))
                        iter)

         #| Single-dot segments only eliminates the dotted segments |#

         (define (rmdots-sg-dot-property mkpath)
           (lambda (segments)
             (let* ([segments (ensure-dotted-init/sg segments)]
                    [expected (list-remove (lambda (seg) (string=? "." seg)) segments)]
                    [pruned (remove-dot-segments (mkpath segments))])
               (path=? pruned (mkpath expected)))))

         (test-property (rmdots-sg-dot-property list->absolute-path)
                        (list (make-abempty-segments-generator (gen-range 1 12) (gen-range 1 12) cs:segment #f #f))
                        iter)

         (test-property (rmdots-sg-dot-property list->relative-path)
                        (list (make-rootless-segments-generator (gen-range 1 12) (gen-range 1 12) cs:segment #f #f))
                        iter)

         #| Empty segments treated like non-empty segment segment (same number)

         FIXME: The relative case is special-cased as there doesn't seem to be a
         good way to deal with removal of dot segments with a non-empty initial
         segment. Will have to think about the right behaviour here.
         |#
         (define (rmdots-some-nil-property mkpath rel?)
           (lambda (segments)
             (call-with-values (lambda () (list-init+last segments))
               (lambda (init last)
                 (let* ([middle
                         (ensure-dotted-init (cdr segments))]
                        [middle/some-nil
                         (map segment-maybe-to-nil middle)]
                        [path
                         (mkpath (cons (car segments) (append middle (list last))))]
                        [path/some-nil
                         (mkpath (cons (car segments) (append middle/some-nil (list last))))]
                        [undotted
                         (remove-dot-segments path)]
                        [undotted/some-nil
                         (remove-dot-segments path/some-nil)]
                        [diff
                         (fx- (path-length undotted)
                              (path-length undotted/some-nil))])
                   (if (and rel? (fx=? diff 1))
                       (expected-with-nil? (path-ap undotted cdr) undotted/some-nil)
                       (and (fx=? (path-length undotted)
                                  (path-length undotted/some-nil))
                            (expected-with-nil? undotted undotted/some-nil))))))))

         (test-property (rmdots-some-nil-property list->absolute-path #f)
                        (list (make-abempty-segments-generator (gen-range 2 12) (gen-range 2 12) cs:segment #f #f))
                        iter)

         (test-property (rmdots-some-nil-property list->relative-path #t)
                        (list (make-rootless-segments-generator (gen-range 2 12) (gen-range 2 12) cs:segment #f #f))
                        iter)

         (define (rmdots-elim-sg-property mkpath)
           (lambda (segments rep)
             (let ([extra (replicate rep (lambda () ""))]
                   [dotted (replicate rep (lambda () "."))])
               (path=? (mkpath (append segments extra))
                       (remove-dot-segments (mkpath (append segments (cdr extra) dotted)))))))

         (test-property (rmdots-elim-sg-property list->absolute-path)
                        (list (make-abempty-segments-generator (gen-range 2 12) (gen-range 2 12) cs:segment #f #f)
                              (gen-range 1 12))
                        iter)

         (test-property (rmdots-elim-sg-property list->relative-path)
                        (list (make-rootless-segments-generator (gen-range 2 12) (gen-range 2 12) cs:segment #f #f)
                              (gen-range 1 12))
                        iter)

         (define (rmdots-final-property mkpath)
           (lambda (segments w rep)
             (let* ([interspersed
                     (append segments
                             (replicate rep (lambda ()
                                              (if (fxzero? (random 2)) "." "..")))
                             (list w))]
                    [pruned
                     (remove-dot-segments (mkpath interspersed))])
               (if (fxzero? (path-length pruned))
                   (string-null? w)
                   (string=? w (last (path-segments pruned)))))))

         (test-property (rmdots-final-property list->absolute-path)
                        (list (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #f)
                              (make-segment-generator (cset-generator cs:segment) (gen-range 0 n) #f #f #f)
                              (gen-range 0 24))
                        iter)

         (test-property (rmdots-final-property list->absolute-path)
                        (list (make-rootless-segments-generator (gen-range 1 12) (gen-range 1 12) cs:segment #f #f)
                              (make-segment-generator (cset-generator cs:segment) (gen-range 0 n) #f #f #f)
                              (gen-range 0 24))
                        iter)
         (test-end)

         (test-begin (format "remove-dot-segments is clamped at root (~a)" 'cs:segment))
         #|
            N.B. This is independent of empty segments described above
         |#
         (define (rmdots-clamped-property mkpath)
           (lambda (segments rep)
             (let* ([lhs (list-take segments rep)]
                    [rhs (list-drop segments rep)]
                    [some-dots (replicate (fx+ rep (random rep)) (lambda () ".."))]
                    [path (mkpath (append lhs some-dots rhs))])
               (path=? (remove-dot-segments path)
                       (mkpath rhs)))))

         (test-property (rmdots-clamped-property list->relative-path)
                        (list (make-rootless-segments-generator (gen-range (fx/ n 2) n) (gen-range (fx/ n 2) n) cs:segment #f #f)
                              (gen-range 1 (fx/ n 2)))
                        iter)

         (test-property (rmdots-clamped-property list->absolute-path)
                        (list (make-abempty-segments-generator (gen-range (fx/ n 2) n) (gen-range (fx/ n 2) n) cs:segment #f #f)
                              (gen-range 1 (fx/ n 2)))
                        iter)
         (test-end)
         ;;;
         )])); define-syntax

(run-path-tests char-set:uri-segment *length* *iterations*)
(run-path-tests char-set:iri-segment *length* *iterations*)
