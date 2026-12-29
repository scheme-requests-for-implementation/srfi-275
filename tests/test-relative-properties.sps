;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define-syntax (run-relative-tests stx)
  (define (format-id tid fmt . args)
    (datum->syntax tid
                   (string->symbol
                    (apply format fmt (map syntax->datum args)))))
  (syntax-case stx ()
    [(ka typ n iter)
     (with-syntax ([from-string (format-id #'ka "string->~a" #'typ)]
                   [=? (format-id #'ka "~a=?" #'typ)]
                   [relative? (format-id #'ka "relative-~a?" #'typ)]
                   [non-relative? (format-id #'ka "non-relative-~a?" #'typ)]
                   ;;
                   [get-scheme (format-id #'ka "~a-scheme" #'typ)]
                   [get-user (format-id #'ka "~a-user" #'typ)]
                   [get-host (format-id #'ka "~a-host" #'typ)]
                   [get-port (format-id #'ka "~a-port" #'typ)]
                   [get-path (format-id #'ka "~a-path" #'typ)]
                   [get-query (format-id #'ka "~a-query" #'typ)]
                   [get-fragment (format-id #'ka "~a-fragment" #'typ)]
                   [get-authority (format-id #'ka "~a-authority" #'typ)]
                   [update-scheme (format-id #'ka "update-~a-scheme" #'typ)]
                   [update-user (format-id #'ka "update-~a-user" #'typ)]
                   [update-host (format-id #'ka "update-~a-host" #'typ)]
                   [update-port (format-id #'ka "update-~a-port" #'typ)]
                   [update-path (format-id #'ka "update-~a-path" #'typ)]
                   [update-query (format-id #'ka "update-~a-query" #'typ)]
                   [update-fragment (format-id #'ka "update-~a-fragment" #'typ)]
                   [update-authority (format-id #'ka "update-~a-authority" #'typ)]
                   ;;
                   [cs:userinfo (format-id #'ka "char-set:~a-userinfo" #'typ)]
                   [cs:reg-name (format-id #'ka "char-set:~a-reg-name" #'typ)]
                   [cs:segment (format-id #'ka "char-set:~a-segment" #'typ)]
                   [cs:query (format-id #'ka "char-set:~a-query" #'typ)]
                   [cs:fragment (format-id #'ka "char-set:~a-fragment" #'typ)]
                   ;;
                   [user-generator (format-id #'ka "make-~a-user-generator" #'typ)]
                   [host-generator (format-id #'ka "make-~a-host-generator" #'typ)]
                   [query-generator (format-id #'ka "make-~a-query-generator" #'typ)]
                   [fragment-generator (format-id #'ka "make-~a-fragment-generator" #'typ)]
                   ;;
                   [resolve (format-id #'ka "resolve-~a" #'typ)]
                   [relativize (format-id #'ka "relativize-~a" #'typ)])
       #'(begin
           (define label (string-upcase (symbol->string 'typ)))

           (define gen-range make-random-integer-generator)

           (define (ensure-dotted-path path)
             (if (or (empty-path? path)
                     (and (absolute-path? path)
                          (fxzero? (path-length path))))
                 path
                 (path-ap path ensure-dotted-init)))

           (define (base-generator/authority allow-nil? incl-escapes?)
             (let ([gen-scheme (make-scheme-generator (gen-range 0 n))]
                   [gen-user (user-generator (gen-range 0 n) #f incl-escapes?)]
                   [gen-host (host-generator (gen-range 0 n) 0 8 #t #f incl-escapes?)]
                   [gen-port (make-port-generator #f)]
                   [gen-path (if allow-nil?
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #f)
                                 (make-abempty-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #f))]
                   [gen-query (query-generator (gen-range 0 n) allow-nil? incl-escapes?)]
                   [gen-fragment (fragment-generator (gen-range 0 n) allow-nil? incl-escapes?)])
               (lambda ()
                 (from-string
                  (flat-string (gen-scheme)
                               (gen-user) (gen-host) (gen-port)
                               (gen-path)
                               (gen-query) (gen-fragment))))))

           (define (base-generator/rootless allow-nil? incl-escapes?)
             (let ([gen-scheme (make-scheme-generator (gen-range 0 n))]
                   [gen-path
                    (if allow-nil?
                        (gsampling empty-path
                                   (make-absolute-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #f)
                                   (make-rootless-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #f))
                        (gsampling empty-path
                                   (make-absolute-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #f)
                                   (make-rootless-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #f)))]
                   [gen-query (query-generator (gen-range 0 n) allow-nil? incl-escapes?)]
                   [gen-fragment (fragment-generator (gen-range 0 n) allow-nil? incl-escapes?)])
               (lambda ()
                 (from-string
                  (flat-string (gen-scheme)
                               #f #f #f
                               (gen-path)
                               (gen-query) (gen-fragment))))))

           (define (base-generator allow-nil? incl-escapes?)
             (gsampling (base-generator/authority allow-nil? incl-escapes?)
                        (base-generator/rootless allow-nil? incl-escapes?)))

           (define (reference-generator/authority allow-nil? incl-escapes?)
             (let ([gen-user (user-generator (gen-range 0 n) #f incl-escapes?)]
                   [gen-host (host-generator (gen-range 0 n) 0 8 #t #f incl-escapes?)]
                   [gen-port (make-port-generator #f)]
                   [gen-path (if allow-nil?
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #t)
                                 (make-abempty-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #t))]
                   [gen-query (query-generator (gen-range 0 n) allow-nil? incl-escapes?)]
                   [gen-fragment (fragment-generator (gen-range 0 n) allow-nil? incl-escapes?)])
               (lambda ()
                 (from-string
                  (flat-string #f
                               (gen-user) (gen-host) (gen-port)
                               (ensure-dotted-path (gen-path))
                               (gen-query) (gen-fragment))))))

           (define (reference-generator/absolute allow-nil? incl-escapes?)
             (let ([gen-path (if allow-nil?
                                 (make-absolute-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #t)
                                 (make-absolute-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #t))]
                   [gen-query (query-generator (gen-range 0 n) allow-nil? incl-escapes?)]
                   [gen-fragment (fragment-generator (gen-range 0 n) allow-nil? incl-escapes?)])
               (lambda ()
                 (from-string
                  (flat-string #f
                               #f #f #f
                               (ensure-dotted-path (gen-path))
                               (gen-query) (gen-fragment))))))

           (define (reference-generator/noscheme allow-nil? incl-escapes?)
             #| This generator as I'd previously implemented it chose between the empty
                path and a noscheme path using gsampling. This is wrong - since the reference
                resolution procedure behaves differently for empty and non-empty paths. |#
             (let ([gen-path (if allow-nil?
                                 (make-noscheme-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment incl-escapes? #t)
                                 (make-noscheme-path-generator (gen-range 1 n) (gen-range 1 n) cs:segment incl-escapes? #t))]
                   [gen-query (query-generator (gen-range 0 n) allow-nil? incl-escapes?)]
                   [gen-fragment (fragment-generator (gen-range 0 n) allow-nil? incl-escapes?)])
               (lambda ()
                 (from-string
                  (flat-string #f
                               #f #f #f
                               (ensure-dotted-path (gen-path))
                               (gen-query) (gen-fragment))))))

           (define (scheme=? ident1 ident2)
             (and (non-relative? ident1)
                  (non-relative? ident2)
                  (equal? (get-scheme ident1) (get-scheme ident2))))

           (define (^scheme=? ident1 ident2)
             (if (and (non-relative? ident1) (non-relative? ident2))
                 (not (equal? (get-scheme ident1) (get-scheme ident2)))
                 (or (and (non-relative? ident1) (relative? ident2))
                     (and (relative? ident1) (non-relative? ident2)))))

           (define (authority=? ident1 ident2)
             (and (equal? (get-host ident1) (get-host ident2))
                  (equal? (get-user ident1) (get-user ident2))
                  (eq? (get-port ident1) (get-port ident2))))

           (define (has-authority? ident)
             (call-with-values (lambda () (get-authority ident))
                               (lambda (u h p) (and u h p))))

           (define (shim-get-scheme ident)
             (if (relative? ident)
                 #f
                 (get-scheme ident)))

           (define (=?/excl-path ident1 ident2)
             (and (equal? (shim-get-scheme ident1) (shim-get-scheme ident2))
                  (authority=? ident1 ident2)
                  (equal? (get-query ident1) (get-query ident2))
                  (equal? (get-fragment ident1) (get-fragment ident2))))

           (define (=?/path-norm ident1 ident2)
             (or (=? ident1 ident2)
                 (and (=?/excl-path ident1 ident2)
                      (let ([orig-path1 (get-path ident1)]
                            [orig-path2 (get-path ident2)])
                        (path=? (remove-dot-segments orig-path1)
                                (remove-dot-segments orig-path2))))))

           #|
              Test properties for relative reference resolution
           |#

           (define (resolve-ref-scheme-property base ref)
             (=? ref (resolve base ref)))

           (test-begin (format "resolve-~a given non-nil reference scheme" 'typ))
           (test-property resolve-ref-scheme-property
                          (list (base-generator #t #f) (base-generator #t #f))
                          iter)
           (test-end)

           (define (resolve-ref-authority-property base ref)
             (let ([target (resolve base ref)])
               (and (authority=? target ref)
                    (path=? (get-path target) (remove-dot-segments (get-path ref)))
                    (equal? (get-query target) (get-query ref))
                    (equal? (get-fragment target) (get-fragment ref)))))

           (test-begin (format "resolve-~a given non-nil reference authority" 'typ))
           (test-property resolve-ref-authority-property
                          (list (base-generator #t #f) (reference-generator/authority #t #f))
                          iter)
           (test-end)

           (define (resolve-ref-path-property/nil base ref)
             (let* ([ref (update-path ref (empty-path))]
                    [target (resolve base ref)])
               (and (path=? (get-path target) (get-path base))
                    (if (get-query ref)
                        (equal? (get-query target) (get-query ref))
                        (equal? (get-query target) (get-query base)))
                    (equal? (get-fragment target) (get-fragment ref)))))

           (test-begin (format "resolve-~a given empty path" 'typ))
           (test-property resolve-ref-path-property/nil
                          (list (base-generator #t #f) (reference-generator/noscheme #t #f))
                          iter)
           (test-end)

           (define (maybe-prefixed-path target expected-path)
             (let ([target-has-authority?
                    (or (get-host target) (get-user target) (get-port target))])
               (if (and (not target-has-authority?)
                        (absolute-path? expected-path)
                        (not (rfc3987-path-absolute? expected-path)))
                   (list->relative-path
                    (cons* "." "" (path-segments expected-path)))
                   expected-path)))

           (define (resolve-ref-path-property/absolute base ref)
             (let ([target (resolve base ref)]
                   [expected-path (remove-dot-segments (get-path ref))])
               (and (path=? (get-path target) (maybe-prefixed-path target expected-path))
                    (equal? (get-query target) (get-query ref)))))

           (test-begin (format "resolve-~a given absolute path" 'typ))
           (test-property resolve-ref-path-property/absolute
                          (list (base-generator #t #f) (reference-generator/absolute #t #f))
                          iter)
           (test-end)

           (define (resolve-ref-path-property/noscheme base ref)
             (let* ([target (resolve base ref)]
                    [base-has-authority?
                     (or (get-host base) (get-user base) (get-port base))]
                    [expected-path
                     (remove-dot-segments
                      (merge-paths (get-path base)
                                   (get-path ref)
                                   base-has-authority?))])
               (and (path=? (get-path target) (maybe-prefixed-path target expected-path))
                    (equal? (get-query target) (get-query ref)))))

           (test-begin (format "resolve-~a given any other (noscheme) path" 'typ))
           (test-property resolve-ref-path-property/noscheme
                          (list (base-generator #t #f) (reference-generator/noscheme #t #f))
                          iter)
           (test-end)

           #|
              Test properties for relativization
           |#
           (define (relativize-scheme-property base nonbase)
             (or (scheme=? base nonbase)
                 (=? nonbase (relativize base nonbase))))

           (test-begin (format "relativize-~a given differing scheme" 'typ))
           (test-property relativize-scheme-property
                          (list (base-generator/authority #t #f) (base-generator/authority #t #f))
                          iter)
           (test-end)

           (define (relativize-authority-property base nonbase)
             (let ([nonbase
                    ;; first, ensure the schemes are the same
                    (update-scheme nonbase (get-scheme base))])
               (and (not (authority=? base nonbase))
                    (let ([ref (relativize base nonbase)])
                      (and (relative? ref)
                           (authority=? ref nonbase)
                           (path=? (get-path ref) (get-path nonbase))
                           (equal? (get-query ref) (get-query nonbase))
                           (equal? (get-fragment ref) (get-fragment nonbase)))))))

           (test-begin (format "relativize-~a given differing authority" 'typ))
           (test-property relativize-authority-property
                          (list (base-generator/authority #t #f) (base-generator/authority #t #f))
                          iter)
           (test-end)

           (define (relativize-query-property base nonbase)
             (let* ([nonbase (update-scheme nonbase (get-scheme base))]
                    [nonbase (call-with-values (lambda () (get-authority base))
                                               (lambda (u h p) (update-authority nonbase u h p)))]
                    [nonbase (update-path nonbase (get-path base))]
                    [base (if (equal? (get-query base) (get-query nonbase))
                              (update-query base (string-append (get-query base) "-query"))
                              base)]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (empty-path? (get-path ref))
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (test-begin (format "relativize-~a given differing query" 'typ))
           (test-property relativize-query-property
                          (list (base-generator/authority #f #f) (base-generator/authority #f #f))
                          iter)
           (test-end)

           (define (relativize-path=-property/sg base fragment)
             (let* ([base (update-path base (empty-absolute-path))]
                    [nonbase (update-fragment base fragment)]
                    [ref (relativize base nonbase)]
                    [ref-path (get-path ref)])
               ;; FIXME: check the fragment
               (and (relative? ref)
                    (not (has-authority? ref))
                    (rfc3987-path-abempty? ref-path)
                    (fxzero? (path-length ref-path)))))

           (test-begin (format "relativize-~a given equal path /" 'typ))
           (test-property relativize-path=-property/sg
                          (list (base-generator/authority #t #f)
                                (fragment-generator (gen-range 0 n) #t #f))
                          iter)
           (test-end)

           (define (relativize-path=-property/trailing base fragment)
             (let* ([base-path (path-ap (get-path base)
                                        (lambda (segments) `(,@segments "")))]
                    [base (update-path base base-path)]
                    [nonbase (update-fragment base fragment)]
                    [ref (relativize base nonbase)]
                    [ref-path (get-path ref)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (relative-path? ref-path)
                    (equal? (path-segments ref-path) '(".")))))

           (test-begin (format "relativize-~a given equal path (trailing slash)" 'typ))
           (test-property relativize-path=-property/trailing
                          (list (base-generator/authority #t #f)
                                (fragment-generator (gen-range 0 n) #t #f))
                          iter)
           (test-end)

           (define (relativize-path=-property base segment fragment)
             (let* ([base-path (get-path base)]
                    [base (if (string-null? (last (path-segments base-path)))
                              (update-path base
                                           (path-ap base-path (lambda (segments) `(,@segments ,segment))))
                              base)]
                    [nonbase (update-fragment base fragment)]
                    [final-segment (last (path-segments (get-path base)))]
                    [ref (relativize base nonbase)]
                    [ref-path (get-path ref)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (relative-path? ref-path)
                    (equal? (path-segments ref-path) `(,final-segment)))))

           (test-begin (format "relativize-~a given equal path (any other path)" 'typ))
           (test-property relativize-path=-property
                          (list (gremove (lambda (base) (fxzero? (path-length (get-path base))))
                                         (base-generator/authority #t #f))
                                (make-segment-generator (cset-generator cs:segment)
                                                        (gen-range 1 n)
                                                        #f #f #f)
                                (fragment-generator (gen-range 0 n) #t #f))
                          iter)
           (test-end)

           ;;;;

           (define (relativize-^path=-property/nil-base base path)
             (let* ([nonbase (update-path base path)]
                    [base (update-path base (empty-path))]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (path=? (get-path ref) (get-path nonbase))
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (test-begin (format "relativize-~a given non-equal path (empty base path)" 'typ))
           (test-property relativize-^path=-property/nil-base
                          (list (gremove (lambda (base) (fx<? (path-length (get-path base)) 2))
                                         (base-generator/authority #t #f))
                                (gremove empty-path?
                                         (make-abempty-path-generator (gen-range 1 n)
                                                                      (gen-range 1 n)
                                                                      cs:segment #f #f)))
                          iter)
           (test-end)

           (define (relativize-^path=-property/nil-nonbase base path)
             (let* ([nonbase (update-path base (empty-path))]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (empty-path? (get-path ref))
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (test-begin (format "relativize-~a given non-equal path (empty non-base path)" 'typ))
           (test-property relativize-^path=-property/nil-base
                          (list (gremove (lambda (base) (fx<? (path-length (get-path base)) 2))
                                         (base-generator/authority #t #f))
                                (gremove empty-path?
                                         (make-abempty-path-generator (gen-range 1 n)
                                                                      (gen-range 1 n)
                                                                      cs:segment #f #f)))
                          iter)
           (test-end)

           #|
               The complicated bit is partitioning the two paths into initial and final,
               and then looking to find the number of common segments in the initial sets.

               It is feasible for the number of common segments to be empty (i.e. the paths
               are completely unequal, but then for the final segments to be equal.

               Test cases:
               1a. No common initial segments, equal final segments => candidate path ""
               1b. No common initial segments, empty nonbase final segment => candidate path "."
               1c. No common initial segments, nonequal final segments => final nonbase segment
           |#
           (define (uncommon-final=-property nonbase)
             (call-with-values (lambda () (list-init+last (path-segments (get-path nonbase))))
               (lambda (init0 final0)
                 (let* ([base-path
                         (list->absolute-path `(,@init0 "base"))]
                        [base (update-path nonbase base-path)]
                        [ref (relativize base nonbase)]
                        [ref-path (get-path ref)])
                   (and (relative? ref)
                        (not (has-authority? ref))
                        (relative-path? ref-path)
                        (equal? (path-segments ref-path) `(,final0))
                        (equal? (get-query ref) (get-query nonbase))
                        (equal? (get-fragment ref) (get-fragment nonbase)))))))

           (define (uncommon-final-nil-property base)
             (let* ([path0 (get-path base)]
                    [nonbase-path
                     (path-ap
                      path0
                      (lambda (orig)
                        (call-with-values (lambda () (list-init+last orig))
                                          (lambda (init _) `(,@init "")))))]
                    [nonbase (update-path base nonbase-path)]
                    [ref (relativize base nonbase)]
                    [ref-path (get-path ref)])
               (and (relative? ref)
                    (not (has-authority? ref))
                    (relative-path? ref-path)
                    (equal? (path-segments ref-path) '("."))
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (define (uncommon-final-rest-property base)
             (let ([path0 (get-path base)])
               (call-with-values (lambda () (list-init+last (path-segments path0)))
                 (lambda (init0 last0)
                   (let* ([expected-last (string-append last0 "-fini")]
                          [nonbase-path (path-ap path0 (lambda _ `(,@init0 ,expected-last)))]
                          [nonbase (update-path base nonbase-path)]
                          [ref (relativize base nonbase)]
                          [ref-path (get-path ref)])
                     (and (relative-path? ref-path)
                          (equal? (path-segments ref-path)
                                  `(,expected-last))
                          (equal? (get-query ref) (get-query nonbase))
                          (equal? (get-fragment ref) (get-fragment nonbase))))))))

           (define (trailing-slash? path)
             (let ([segments (path-segments path)])
               (and (not (null? segments))
                    (string-null? (last segments)))))

           (define (trailing-slash/final-colon? path)
             (let ([segments (path-segments path)])
               (and (not (null? segments))
                    (let ([final (last segments)])
                      (or (string-null? final)
                          (string-any (lambda (char) (char=? char #\:)) final))))))

           (test-begin (format "relativize-~a: non-equal final segments" 'typ))
           (test-property uncommon-final=-property
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 2)
                                                 (trailing-slash/final-colon? path))))
                                         (base-generator/authority #t #f)))
                          iter)
           (test-property uncommon-final-nil-property
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 2)
                                                 (trailing-slash? path))))
                                         (base-generator/authority #t #f)))
                          iter)
           (test-property uncommon-final-rest-property
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 2)
                                                 (trailing-slash/final-colon? path))))
                                         (base-generator/authority #t #f)))
                          iter)
           (test-end)

           (define (common-trailing-property base base-extra)
             (let* ([path0 (get-path base)]
                    [len0 (length base-extra)]
                    [base-path (path-ap path0 (lambda (orig) `(,@orig ,@base-extra "base")))]
                    [nonbase-path (path-ap path0 (lambda (orig) `(,@orig "")))]
                    [candidate-sequence (replicate len0 (lambda () ".."))]
                    [expected-path (list->relative-path candidate-sequence)]
                    [base (update-path base base-path)]
                    [nonbase (update-path base nonbase-path)]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (path=? (get-path ref) expected-path)
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (define (common-rest-property base base-extra)
             (let* ([path0 (get-path base)]
                    [len0 (length base-extra)]
                    [base-path (path-ap path0 (lambda (orig) `(,@orig ,@base-extra "base")))]
                    [nonbase-path (path-ap path0 (lambda (orig) `(,@orig "nonbase")))]
                    [candidate-sequence (replicate len0 (lambda () ".."))]
                    [expected-path (list->relative-path `(,@candidate-sequence "nonbase"))]
                    [base (update-path base base-path)]
                    [nonbase (update-path base nonbase-path)]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (path=? (get-path ref) expected-path)
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))


           (test-begin (format "relativize-~a: equal initial segments" 'typ))
           (test-property common-trailing-property
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 3)
                                                 (trailing-slash? path))))
                                         (base-generator/authority #t #f))
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f))
                          iter)
           (test-property common-rest-property
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 3)
                                                 (trailing-slash? path))))
                                         (base-generator/authority #t #f))
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f))
                          iter)
           (test-end)

           #|
              Variants of the previous two properties, except we have have more than one
              segment in non-base which isn't in the base path.
           |#
           (define (common-trailing-property+ base base-extra nonbase-extra)
             (let* ([path0 (get-path base)]
                    [len0 (length base-extra)]
                    [base-path (path-ap path0 (lambda (orig) `(,@orig ,@base-extra "base")))]
                    [nonbase-path (path-ap path0 (lambda (orig) `(,@orig ,@nonbase-extra "")))]
                    [candidate-sequence
                     `(,@(replicate len0 (lambda () ".."))
                       ,@nonbase-extra
                       "")]
                    [expected-path (list->relative-path candidate-sequence)]
                    [base (update-path base base-path)]
                    [nonbase (update-path base nonbase-path)]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (path=? (get-path ref) expected-path)
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))

           (define (common-rest-property+ base base-extra nonbase-extra)
             (let* ([path0 (get-path base)]
                    [len0 (length base-extra)]
                    [base-path (path-ap path0 (lambda (orig) `(,@orig ,@base-extra "base")))]
                    [nonbase-path (path-ap path0 (lambda (orig) `(,@orig ,@nonbase-extra "nonbase")))]
                    [candidate-sequence
                     (append (replicate len0 (lambda () ".."))
                             nonbase-extra)]
                    [expected-path (list->relative-path `(,@candidate-sequence "nonbase"))]
                    [base (update-path base base-path)]
                    [nonbase (update-path base nonbase-path)]
                    [ref (relativize base nonbase)])
               (and (relative? ref)
                    (path=? (get-path ref) expected-path)
                    (equal? (get-query ref) (get-query nonbase))
                    (equal? (get-fragment ref) (get-fragment nonbase)))))


           (test-begin (format "relativize-~a: equal initial segments, more than one uncommon segments in non-base" 'typ))
           (test-property common-trailing-property+
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 3)
                                                 (trailing-slash? path))))
                                         (base-generator/authority #t #f))
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f)
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f))
                          iter)
           (test-property common-rest-property+
                          (list (gremove (lambda (base)
                                           (let ([path (get-path base)])
                                             (or (fx<? (path-length path) 3)
                                                 (trailing-slash? path))))
                                         (base-generator/authority #t #f))
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f)
                                (make-abempty-segments-generator (gen-range 3 n)
                                                                 (gen-range 1 n)
                                                                 cs:segment #f #f))
                          iter)
           (test-end)

           #|
              Now, the properties that relativization is the inverse of resolution,
              and vice versa.

              From Java:

              u.relativize(u.resolve(v)).equals(v)

               u.resolve(u.relativize(v)).equals(v)
           |#
           (define (relativize-cf-resolve-property base ident)
             (let ([ref (relativize base ident)])
               (=? ident (resolve base ref))))

           (define (resolve-cf-relativize-property base ref)
             (let* ([ident (resolve base ref)]
                    [ref* (relativize base ident)])
               (or (=?/path-norm ref ref*)
                   (=?/path-norm ident (resolve base ref*)))))

           (test-begin (format "relativize-~a is the inverse of resolve-~a" 'typ 'typ))

           (test-property relativize-cf-resolve-property
                          (list (base-generator/authority #t #f)
                                (base-generator/authority #t #f))
                          iter)

           (test-property resolve-cf-relativize-property
                          (list (base-generator/authority #t #f)
                                (reference-generator/authority #t #f))
                          iter)

           (test-property resolve-cf-relativize-property
                          (list (base-generator/authority #t #f)
                                (reference-generator/noscheme #t #f))
                          iter)

           (test-property resolve-cf-relativize-property
                          (list (base-generator/authority #t #f)
                                (gremove (lambda (base)
                                           (fx<? (path-length (get-path base)) 2))
                                         (reference-generator/absolute #t #f)))
                          iter)
           (test-end)
           ;;;
           ))])); define-syntax

(run-relative-tests uri *length* *iterations*)
(run-relative-tests iri *length* *iterations*)
