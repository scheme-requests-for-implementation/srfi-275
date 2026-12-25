;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define (modify-case str ci?)
  #| This is a basic test helper which simply assumes that input
     percent-encodings are well-formed |#
  (and str
       (let ([port (open-string-input-port str)])
         (let loop ([acc '()])
           (let ([curr (get-char port)])
             (cond [(eof-object? curr)
                    (reverse-list->string acc)]
                   [(char=? curr #\%)
                    (let* ([b (get-char port)]
                           [a (get-char port)])
                      (loop (cons* (char-upcase a)
                                   (char-upcase b)
                                   #\%
                                   acc)))]
                   [(and ci? (char-set-contains? char-set:ascii curr))
                    (loop (cons (char-downcase curr) acc))]
                   [else
                    (loop (cons curr acc))]))))))

(define-syntax (run-normalization-tests stx)
  (define (format-id tid fmt . args)
    (datum->syntax tid
                   (string->symbol
                    (apply format fmt (map syntax->datum args)))))
  (syntax-case stx ()
    [(ka typ n iter)
     (with-syntax ([from-string (format-id #'ka "string->~a" #'typ)]
                   [ident=? (format-id #'ka "~a=?" #'typ)]
                   [ident-path (format-id #'ka "~a-path" #'typ)]
                   [normalize-case (format-id #'ka "normalize-~a-case" #'typ)]
                   [normalize-escape (format-id #'ka "normalize-~a-escape" #'typ)]
                   [normalize-path (format-id #'ka "normalize-~a-path" #'typ)]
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
                   [fragment-generator (format-id #'ka "make-~a-fragment-generator" #'typ)])
       #'(begin
           (define label (string-upcase (symbol->string 'typ)))

           (define gen-range make-random-integer-generator)

           (define cs:userinfo/reserved (char-set-intersection cs:userinfo char-set:reserved))
           (define cs:reg-name/reserved (char-set-intersection cs:reg-name char-set:reserved))
           (define cs:query/reserved (char-set-intersection cs:query char-set:reserved))
           (define cs:fragment/reserved (char-set-intersection cs:fragment char-set:reserved))

           (define cs:userinfo^reserved (char-set-difference cs:userinfo char-set:reserved))
           (define cs:reg-name^reserved (char-set-difference cs:reg-name char-set:reserved))
           (define cs:query^reserved (char-set-difference cs:query char-set:reserved))
           (define cs:fragment^reserved (char-set-difference cs:fragment char-set:reserved))

           (define (preserved-property normalize)
             (lambda (scheme user host port path query fragment)
               (let* ([string-repr  (flat-string scheme user host port path query fragment)]
                      [encoded-repr (from-string string-repr)]
                      [normalized (normalize encoded-repr)])
                 (ident=? encoded-repr normalized))))

           (define (case-normalization-property scheme user host port path query fragment)
             (let* ([verbatim (flat-string scheme user host port path query fragment)]
                    [updated (flat-string (modify-case scheme #t)
                                          (modify-case user #f)
                                          (modify-case host #t)
                                          port
                                          path
                                          (modify-case query #f)
                                          (modify-case fragment #f))]
                    [expected (from-string updated)]
                    [normalized (normalize-case (from-string verbatim))])
               (ident=? expected normalized)))

           (test-begin (format "~a case normalization" label))
           (test-property case-normalization-property
                          (list (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-end)

           (define (ins/clear cset)
             (let ([gen-reserved (cset-generator cset)])
               (lambda (str)
                 (insert-somewhere str (string (gen-reserved))))))

           (define (ins/esc cset)
             (let ([gen-reserved (cset-generator cset)])
               (lambda (str)
                 (insert-somewhere str (char->percent-encoded-string (gen-reserved))))))

           (test-begin (format "~a reserved characters preserve both clear/escaped" label))
           (test-property (preserved-property normalize-escape)
                          (list (make-scheme-generator (gen-range 0 n))
                                (gmap (ins/clear cs:userinfo/reserved) (user-generator (gen-range 0 n) #f #f))
                                (gmap (ins/clear cs:reg-name/reserved) (host-generator (gen-range 0 n) 0 8 #f #f #f))
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (gmap (ins/clear cs:query/reserved) (query-generator (gen-range 0 n) #f #f))
                                (gmap (ins/clear cs:fragment/reserved) (fragment-generator (gen-range 0 n) #f #f)))
                          iter)
           (test-property (preserved-property normalize-escape)
                          (list (make-scheme-generator (gen-range 0 n))
                                (gmap (ins/esc cs:userinfo/reserved) (user-generator (gen-range 0 n) #f #f))
                                (gmap (ins/esc cs:reg-name/reserved) (host-generator (gen-range 0 n) 0 8 #f #f #f))
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (gmap (ins/esc cs:query/reserved) (query-generator (gen-range 0 n) #f #f))
                                (gmap (ins/esc cs:fragment/reserved) (fragment-generator (gen-range 0 n) #f #f)))
                          iter)
           (test-end)

           #| Insert some escape, expect it to be decoded
              Perhaps we also need a more involved property which inserts a large number of escapes which may be decoded |#

           (define (inserted-escape str cset)
             (let ([gen-char (cset-generator cset)])
               (if (string-null? str)
                   (values "" "")
                   (let* ([pos (fx+ 1 (random (string-length str)))]
                          [lhs (string-take str pos)]
                          [rhs (string-drop str pos)]
                          [ins (gen-char)]
                          [pcts (char->percent-encoded-string ins)])
                     (values (string-append lhs pcts rhs)
                             (string-append lhs (string ins) rhs))))))

           (define (decode-permissible-property on-this)
             (lambda args
               (let*-values ([(args*) (list-copy args)]
                             [(k cset) (case on-this
                                         [(user) (values 1 cs:userinfo^reserved)]
                                         [(host) (values 2 cs:reg-name^reserved)]
                                         [(query) (values 5 cs:query^reserved)]
                                         [(fragment) (values 6 cs:fragment^reserved)]
                                         [else (values #f #f)])])
                 (or (not k)
                     (call-with-values (lambda () (inserted-escape (list-ref args k) cset))
                       (lambda (inserted expected)
                         (list-set! args k inserted)
                         (list-set! args* k expected)
                         (let ([inserted (from-string (apply flat-string args))]
                               [expected (from-string (apply flat-string args*))])
                           (ident=? (normalize-escape inserted)
                                    expected))))))))

           (define (decode-preserved-property on-this cs:comp-with)
             (lambda args
               (let-values ([(k cset)
                             (case on-this
                               [(user)     (values 1 (char-set-difference cs:comp-with cs:userinfo))]
                               [(host)     (values 2 (char-set-difference cs:comp-with cs:reg-name))]
                               [(query)    (values 5 (char-set-difference cs:comp-with cs:query))]
                               [(fragment) (values 6 (char-set-difference cs:comp-with cs:fragment))]
                               [else (values #f #f)])])
                 (or (not k)
                     (call-with-values (lambda () (inserted-escape (list-ref args k) cset))
                       (lambda (inserted _)
                         (list-set! args k inserted)
                         (let* ([string-repr (apply flat-string args)]
                                [inserted (from-string string-repr)]
                                [expected (from-string string-repr)]
                                [normalized (normalize-escape inserted)])
                           (define res
                             (ident=? normalized expected))
                           (unless res
                             (display (format "Expected: ~s\nNormalized: ~s\n"
                                              expected normalized)))
                           res)))))))

           (test-begin (format "~a other permissible characters" label))
           (let* ([generators0
                   (list (make-scheme-generator (gen-range 0 n))
                         (user-generator (gen-range 0 n) #f #f)
                         (host-generator (gen-range 0 n) 0 8 #f #f #f)
                         (make-port-generator #f)
                         (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                         (query-generator (gen-range 0 n) #f #f)
                         (fragment-generator (gen-range 0 n) #f #f))])

             ;; valid in the clear characters not in reserved are decoded
             (test-property (decode-permissible-property 'user) generators0 iter)
             (test-property (decode-permissible-property 'host) generators0 iter)
             (test-property (decode-permissible-property 'query) generators0 iter)
             (test-property (decode-permissible-property 'fragment) generators0 iter)

             ;; invalid in the clear characters in U.S. ASCII remain escaped
             (test-property (decode-preserved-property 'user char-set:ascii) generators0 iter)
             (test-property (decode-preserved-property 'host char-set:ascii) generators0 iter)
             (test-property (decode-preserved-property 'query char-set:ascii) generators0 iter)
             (test-property (decode-preserved-property 'fragment char-set:ascii) generators0 iter)

             ;; invalid in the clear characters in ucschar remain escaped
             (test-property (decode-preserved-property 'user char-set:ucschar) generators0 iter)
             (test-property (decode-preserved-property 'host char-set:ucschar) generators0 iter)
             (test-property (decode-preserved-property 'query char-set:ucschar) generators0 iter)
             (test-property (decode-preserved-property 'fragment char-set:ucschar) generators0 iter))
           (test-end)

           (test-begin (format "~a bare path references are not normalized at all" label))

           (define (path-generator mkgen mkpath)
             (let ([gen-segs (mkgen (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)])
               (gmap (lambda (segments)
                       (mkpath (map (lambda (seg)
                                      (let ([throw (random 3)])
                                        (cond [(fxzero? throw) seg]
                                              [(fx=? throw 1)  "."]
                                              [else           ".."])))
                                    segments)))
                     gen-segs)))

           (test-property (preserved-property normalize-path)
                          (list (circular-generator #f)
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (path-generator make-abempty-segments-generator list->absolute-path)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-property (preserved-property normalize-path)
                          (list (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (path-generator make-noscheme-segments-generator list->relative-path)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-end)



           (test-begin (format "~a path with dotted segments only eliminates those dots" label))

           (define (norm-sg-dot-property mkpath)
             (lambda (scheme user host port segments query fragment)
               (let* ([segments
                       (ensure-dotted-init/sg segments)]
                      [segments/expected
                       (list-remove (lambda (seg) (string=? "." seg)) segments)]
                      [expected
                       (from-string (flat-string scheme user host port (mkpath segments/expected) query fragment))]
                      [pruned
                       (normalize-path
                        (from-string
                         (flat-string scheme user host port (mkpath segments) query fragment)))])
                 (ident=? expected
                          pruned))))

           (test-property (norm-sg-dot-property list->absolute-path)
                          (list (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-segments-generator (gen-range 2 n) (gen-range 2 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-property (norm-sg-dot-property list->relative-path)
                          (list (make-scheme-generator (gen-range 0 n))
                                (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (make-noscheme-segments-generator (gen-range 2 n) (gen-range 2 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-end)



           (test-begin (format "~a empty segments treated like non-empty segments" label))

           (define (norm-some-nil-property mkpath rel?)
             (lambda (scheme user host port segments query fragment)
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
                           (normalize-path (from-string (flat-string scheme user host port path query fragment)))]
                          [undotted/some-nil
                           (normalize-path (from-string (flat-string scheme user host port path/some-nil query fragment)))]
                          [diff
                           (fx- (path-length (ident-path undotted))
                                (path-length (ident-path undotted/some-nil)))])
                     (cond [(and rel? (fx=? diff 1))
                            (expected-with-nil? (path-ap (ident-path undotted) cdr)
                                                (ident-path undotted/some-nil))]
                           [(fx=? diff 0)
                            (expected-with-nil? (ident-path undotted)
                                                (ident-path undotted/some-nil))]
                           [else
                            #f]))))))

           (test-property (norm-some-nil-property list->absolute-path #f)
                          (list (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-segments-generator (gen-range 2 n) (gen-range 2 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (define (norm-elim-sg-property mkpath)
             (lambda (rep scheme user host port segments query fragment)
               (let* ([extra (replicate rep (lambda () ""))]
                      [dotted (replicate rep (lambda () "."))]
                      [path (mkpath (append segments extra))]
                      [path/dotted (mkpath (append segments (cdr extra) dotted))])
                 (ident=?
                  (from-string (flat-string scheme user host port path query fragment))
                  (normalize-path
                   (from-string (flat-string scheme user host port path/dotted query fragment)))))))

           (test-property (norm-elim-sg-property list->absolute-path)
                          (list (gen-range 1 12)
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-segments-generator (gen-range 2 n) (gen-range 2 n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-property (norm-elim-sg-property list->relative-path)
                          (list (gen-range 1 12)
                                (make-scheme-generator (gen-range 0 n))
                                (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (make-noscheme-segments-generator (gen-range 2 n) (gen-range 2 n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (define (norm-final-property mkpath)
             (lambda (w rep scheme user host port segments query fragment)
               (let* ([interspersed
                       (append segments
                               (replicate rep (lambda ()
                                              (if (fxzero? (random 2)) "." "..")))
                               (list w))]
                      [ident
                       (from-string
                        (flat-string scheme user host port (mkpath interspersed) query fragment))]
                      [pruned
                       (normalize-path ident)])
                 (if (fxzero? (path-length (ident-path pruned)))
                     (string-null? w)
                     (string=? w (last (path-segments (ident-path pruned))))))))

           (test-property (norm-final-property list->absolute-path)
                          (list (make-segment-generator (cset-generator cs:segment)
                                                        (gen-range 0 n)
                                                        #f #f #f)
                                (gen-range 0 (fx* 2 n))
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-property (norm-final-property list->relative-path)
                          (list (make-segment-generator (cset-generator cs:segment)
                                                        (gen-range 0 n)
                                                        #f #f #f)
                                (gen-range 0 (fx* 2 n))
                                (make-scheme-generator (gen-range 0 n))
                                (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (make-noscheme-segments-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-end); Empty segments treated like non-empty segments



           (test-begin (format "~a normalization is clamped at root" label))

           (define (norm-clamped-property mkpath)
             (lambda (rep scheme user host port segments query fragment)
               (let* ([lhs (list-take segments rep)]
                      [rhs (list-drop segments rep)]
                      [some-dots (replicate (fx+ rep (random rep)) (lambda () ".."))]
                      [path (mkpath rhs)]
                      [path/some-dots (mkpath (append lhs some-dots rhs))]
                      [ident (from-string (flat-string scheme user host port path query fragment))]
                      [ident/some-dots (from-string (flat-string scheme user host port path/some-dots query fragment))])
                 (ident=? ident (normalize-path ident)))))

           (test-property (norm-clamped-property list->absolute-path)
                          (list (gen-range 1 (fx/ n 2))
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-segments-generator (gen-range (fx/ n 2) n) (gen-range (fx/ n 2) n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)

           (test-property (norm-clamped-property list->relative-path)
                          (list (gen-range 1 (fx/ n 2))
                                (make-scheme-generator (gen-range 0 n))
                                (circular-generator #f)
                                (circular-generator #f)
                                (circular-generator #f)
                                (make-noscheme-segments-generator (gen-range (fx/ n 2) n) (gen-range (fx/ n 2) n) cs:segment #f #f)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-end)

           (test-begin (format "~a normalization is indepodent" label))

           (define (indepodence-property normalize)
             (lambda (rep . args)
               (or (fxzero? rep)
                   (let* ([ident0 (from-string (apply flat-string args))]
                          [norm0 (normalize ident0)])
                     (let loop ([k 1] [prev norm0])
                       (or (fx=? k rep)
                           (let ([norm1 (normalize prev)])
                             (and (ident=? norm0 norm1)
                                  (loop (fx+ k 1) norm1)))))))))

           (test-property (indepodence-property normalize-case)
                          (list (gen-range 2 8)
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-property (indepodence-property normalize-escape)
                          (list (gen-range 2 8)
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-property (indepodence-property normalize-path)
                          (list (gen-range 2 8)
                                (make-scheme-generator (gen-range 0 n))
                                (user-generator (gen-range 0 n) #f #f)
                                (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                (make-port-generator #f)
                                (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                (query-generator (gen-range 0 n) #f #f)
                                (fragment-generator (gen-range 0 n) #f #f))
                          iter)
           (test-end)
           ;;;
           ))])); define-syntax

(run-normalization-tests uri *length* *iterations*)
(run-normalization-tests iri *length* *iterations*)
