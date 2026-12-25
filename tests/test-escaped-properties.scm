;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   Generators for overlong encodings of arbitrary characters
|#
(define (overlong-2byte-generator _) (circular-generator "%C0%A0"))
(define (overlong-3byte-generator _) (circular-generator "%E0%80%A0" "%E0%80%A9"))
(define (overlong-4byte-generator _) (circular-generator "%E0%80%80%A0"))
(define (incomplete-2byte-generator _) (circular-generator "%C0"))
(define (incomplete-3byte-generator _) (circular-generator "%E2%99"))
(define (incomplete-4byte-generator _) (circular-generator "%F0%9F%98"))
(define (non-continuation-byte-generator _) (circular-generator "%F0%9F%98"))
(define (non-continuation-byte-generator* _) (circular-generator "%A9"))

(define-syntax (run-escaped-tests stx)
   (define (format-id tid fmt . args)
     (datum->syntax tid
                    (string->symbol
                     (apply format fmt (map syntax->datum args)))))
   (syntax-case stx ()
     [(ka typ n iter)
      (with-syntax ([from-string (format-id #'ka "string->~a" #'typ)]
                    [=? (format-id #'ka "~a=?" #'typ)]
                    [get-scheme (format-id #'ka "~a-scheme" #'typ)]
                    [get-user (format-id #'ka "~a-user" #'typ)]
                    [get-host (format-id #'ka "~a-host" #'typ)]
                    [get-port (format-id #'ka "~a-port" #'typ)]
                    [get-path (format-id #'ka "~a-path" #'typ)]
                    [get-query (format-id #'ka "~a-query" #'typ)]
                    [get-fragment (format-id #'ka "~a-fragment" #'typ)]
                    [update-scheme (format-id #'ka "update-~a-scheme" #'typ)]
                    [update-user (format-id #'ka "update-~a-user" #'typ)]
                    [update-host (format-id #'ka "update-~a-host" #'typ)]
                    [update-port (format-id #'ka "update-~a-port" #'typ)]
                    [update-path (format-id #'ka "update-~a-path" #'typ)]
                    [update-query (format-id #'ka "update-~a-query" #'typ)]
                    [update-fragment (format-id #'ka "update-~a-fragment" #'typ)]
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

            (define (raises-on-sequence? insert-here path-shape)
              (lambda (seq . args)
                (define (ins str)
                  (insert-somewhere str seq))
                (case insert-here
                  [(user) (list-set-with! args 1 ins)]
                  [(host) (list-set-with! args 2 ins)]
                  [(path)
                   (let* ([segments (path-segments (list-ref args 4))]
                          [len (length segments)])
                     (if (fxzero? len)
                         (list-set! args 4 seq)
                         (let ([k (random len)])
                           (list-set-with! segments k ins)
                           (case path-shape
                             [(rfc3987-path-abempty)
                              (list-set! args 4 (string-append "/" (string-join segments "/")))]
                             [(rfc3987-path-absolute)
                              (list-set! args 4 (string-append "/" (string-join segments "/")))]
                             [(rfc3987-path-rootless)
                              (list-set! args 4 (string-join segments "/"))]
                             [(rfc3987-path-noscheme)
                              (list-set! args 4 (string-join segments "/"))]
                             [else
                              (error #f "invalid path type referenced in test invocation"
                                     path-shape)]))))]
                  [(query) (list-set-with! args 5 ins)]
                  [(fragment) (list-set-with! args 6 ins)]
                  [(#f) (void)]
                  [else
                   (error #f "invalid component referenced in test invocation"
                          insert-here )])
                (let ([string-repr (apply flat-string args)])
                  (guard (ex [(and (who-condition? ex)
                                   (eq? (condition-who ex) 'from-string))
                              #t]
                             [(who-condition? ex)
                              (display (format "Some other error ~s inserting ~s into <~a> ~a component\n"
                                               (condition-who ex)
                                               seq
                                               string-repr
                                               insert-here))
                              #f]
                             [else
                              (display "Some other error\n")
                              #f])
                    (not ; fail if this succeeds
                     (from-string string-repr))))))

            (define test-with-bad-escapes
              (case-lambda
                [(desc insert-here)
                 (test-with-bad-escapes desc insert-here 'rfc3987-path-abempty)]
                [(desc insert-here path-shape)
                 (let* ([gen-len (gen-range 0 n)]
                        [gen-path (case path-shape
                                    [(rfc3987-path-abempty)
                                     (make-abempty-path-generator gen-len gen-len cs:segment #f #t)]
                                    [(rfc3987-path-absolute)
                                     (make-absolute-path-generator gen-len gen-len cs:segment #f #t)]
                                    [(rfc3987-path-rootless)
                                     (make-rootless-path-generator gen-len gen-len cs:segment #f #t)]
                                    [(rfc3987-path-noscheme)
                                     (make-noscheme-path-generator gen-len gen-len cs:segment #f #t)]
                                    [else
                                     (error #f "invalid path type referenced in test invocation"
                                            path-shape)])]
                        [gen-comp* (list (make-scheme-generator gen-len)
                                         (user-generator gen-len #f #f)
                                         (host-generator gen-len 0 8 #f #f #f)
                                         (make-port-generator #f)
                                         gen-path
                                         (query-generator gen-len #f #f)
                                         (fragment-generator gen-len #f #f))])
                   (test-begin (format desc label))
                   (for-each (lambda (gen-olb)
                               (let ([generators (cons gen-olb gen-comp*)])
                                 (test-property (raises-on-sequence? insert-here path-shape)
                                                generators
                                                iter)))
                             (list (overlong-2byte-generator #f)
                                   (overlong-3byte-generator #f)
                                   (overlong-4byte-generator #f)
                                   (incomplete-2byte-generator #f)
                                   (incomplete-3byte-generator #f)
                                   (incomplete-4byte-generator #f)
                                   (non-continuation-byte-generator #f)
                                   (non-continuation-byte-generator* #f)))
                   (test-end))]))

            (test-with-bad-escapes "invalid percent sequences in ~a user" 'user)
            (test-with-bad-escapes "invalid percent sequences in ~a host" 'host)
            (test-with-bad-escapes "invalid percent sequences in ~a path" 'path 'rfc3987-path-abempty)
            (test-with-bad-escapes "invalid percent sequences in ~a path" 'path 'rfc3987-path-absolute)
            (test-with-bad-escapes "invalid percent sequences in ~a path" 'path 'rfc3987-path-rootless)
            (test-with-bad-escapes "invalid percent sequences in ~a path" 'path 'rfc3987-path-noscheme)
            (test-with-bad-escapes "invalid percent sequences in ~a query" 'query)
            (test-with-bad-escapes "invalid percent sequences in ~a fragment" 'fragment)

            (define-syntax raises-on-sequence?/setters
              (syntax-rules ()
                [(_ insert-here sub upd)
                 (lambda (seq . args)
                   (define (ins str)
                     (insert-somewhere str seq))
                   (let* ([string-repr (apply flat-string args)]
                          [ident (from-string string-repr)])
                     (guard (ex [(and (who-condition? ex)
                                      (eq? (condition-who ex) 'upd))
                                 #t]
                                [(who-condition? ex)
                                 (display (format "Some other error ~s inserting ~s into <~a> ~a component\n"
                                                  (condition-who ex)
                                                  seq
                                                  string-repr
                                                  'insert-here))
                                 #f]
                                [else
                                 (display "Some other error\n")
                                 #f])
                            (case 'insert-here
                              [(user host query fragment)
                               (let ([xs (sub ident)])
                                 (not (upd ident (insert-somewhere xs seq))))]
                              [(path #f)
                               #| Don't do anything for path because there's no way to construct a path
                                  to be inserted, which has an invalid sequence of percent encodings,
                                  in the first place: |#
                               #t]
                              [else
                               (error #f "invalid component referenced in test invocation"
                                      'insert-here)]))))]))

            (define-syntax test-with-bad-escapes/setters
              (syntax-rules ()
                [(_ desc insert-here sub upd)
                 (let* ([gen-len (gen-range 0 n)]
                        [gen-comp* (list (make-scheme-generator gen-len)
                                         (user-generator gen-len #f #f)
                                         (host-generator (gremove fxzero? gen-len) 0 8 #f #f #f);; special-cased
                                         (make-port-generator #f)
                                         (make-abempty-path-generator gen-len gen-len cs:segment #f #t)
                                         (query-generator gen-len #f #f)
                                         (fragment-generator gen-len #f #f))])
                   (test-begin (format desc label))
                   (for-each
                    (lambda (gen-olb)
                      (let ([generators (cons gen-olb gen-comp*)])
                        (test-property (raises-on-sequence?/setters insert-here sub upd)
                                       generators
                                       iter)))
                    (list (overlong-2byte-generator #f)
                          (overlong-3byte-generator #f)
                          (overlong-4byte-generator #f)
                          (incomplete-2byte-generator #f)
                          (incomplete-3byte-generator #f)
                          (incomplete-4byte-generator #f)
                          (non-continuation-byte-generator #f)
                          (non-continuation-byte-generator* #f)))
                   (test-end))]))

            (test-with-bad-escapes/setters "invalid percent sequences updating ~a user" user get-user update-user)
            (test-with-bad-escapes/setters "invalid percent sequences updating ~a host" host get-host update-host)
            (test-with-bad-escapes/setters "invalid percent sequences updating ~a query" query get-query update-query)
            (test-with-bad-escapes/setters "invalid percent sequences updating ~a fragment" fragment get-fragment update-fragment)

            (define (reserved-clear-property sub upd)
              (lambda (ins . args)
                (let* ([string-repr (apply flat-string args)]
                       [ident (from-string string-repr)]
                       [component (insert-somewhere (sub ident) (string ins))]
                       [ident/updated (upd ident component)])
                  (string=? (sub ident/updated)
                            component))))

            (define (other-escaped-property sub upd)
              (lambda (ins . args)
                (let* ([string-repr (apply flat-string args)]
                       [ident (from-string string-repr)]
                       [component0 (sub ident)])
                  (if (string-null? component0)
                      (let ([ident/updated (upd ident (string ins))]
                            [component/expected (char->percent-encoded-string ins)])
                        (string=? (sub ident/updated)
                                  component/expected))
                      (let* ([pos (fx+ 1 (random (string-length component0)))]
                             [lhs (string-take component0 pos)]
                             [rhs (string-drop component0 pos)]
                             [component1
                              (string-append lhs (string ins) rhs)]
                             [component/expected
                              (string-append lhs (char->percent-encoded-string ins) rhs)]
                             [ident/updated (upd ident component1)])
                        (string=? (sub ident/updated)
                                  component/expected))))))

            (test-begin (format "~a scheme character set not encoded" label))

            (test-property (reserved-clear-property get-scheme update-scheme)
                           (list (cset-generator char-set:scheme)
                                 (make-scheme-generator (gen-range 0 n))
                                 (user-generator (gen-range 0 n) #f #f)
                                 (host-generator (gen-range 0 n) 0 8 #f #f #f)
                                 (make-port-generator #f)
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                 (query-generator (gen-range 0 n) #f #f)
                                 (fragment-generator (gen-range 0 n) #f #f))
                           iter)
            (test-end)

            (define (test-escaped desc sub upd cset)
              (let* ([gen-relevant-reserved
                      (cset-generator (char-set-difference cset char-set:reserved))]
                     [gen-component-all (cset-generator cset)]
                     [gen-non-component (cset-generator (char-set-complement cset))]
                     [gen-len (make-random-integer-generator 0 n)]
                     [generators0
                      (list (make-scheme-generator gen-len)
                            (user-generator gen-len #f #f)
                            (host-generator (gremove fxzero? gen-len) 0 8 #f #f #f)
                            (make-port-generator #f)
                            (make-abempty-path-generator gen-len gen-len cs:segment #f #t)
                            (query-generator gen-len #f #f)
                            (fragment-generator gen-len #f #f))])
                (test-begin (format desc label))
                (test-property (reserved-clear-property sub upd) (cons gen-relevant-reserved generators0) iter)
                (test-property (reserved-clear-property sub upd) (cons gen-component-all generators0) iter)
                (test-property (other-escaped-property sub upd) (cons gen-non-component generators0) iter)
                (test-end)))

            (test-escaped "~a user update encoding/decoding" get-user update-user cs:userinfo)
            (test-escaped "~a host update encoding/decoding" get-host update-host cs:reg-name)
            (test-escaped "~a query update encoding/decoding" get-query update-query cs:query)
            (test-escaped "~a fragment update encoding/decoding" get-fragment update-fragment cs:fragment)
            ;;;
            ))]))

(run-escaped-tests uri *length* *iterations*)
(run-escaped-tests iri *length* *iterations*)

#| Basic test cases for escaped (percent-encoded data)

   The first two sets of non-property test cases are via Ivan Raikov. |#

(test-begin "direct encoding and decoding")

(test-equal "Encode all four byte lengths in a single call"
            "a%20b%C3%A9c%E2%99%82d%F0%9F%98%8Ee"
            (encode-string "a béc♂d😎e" (char-set-difference char-set:full char-set:uri)))

(test-equal "Decode everything except ♂ (U+2642, encoded as %E2%99%82)"
            "a béc%E2%99%82d😎e"
            (decode-string "a%20b%C3%A9c%E2%99%82d%F0%9F%98%8Ee"
                           (char-set-complement (char-set #\♂))))

(test-equal "Direct encoding treats percent as character"
            "foo%2520bar"
            (encode-string "foo%20bar" (char-set-difference char-set:full char-set:uri)))

(test-equal "Escaped percent round trip during direct decoding"
            "foo%20bar"
            (decode-string "foo%2520bar" char-set:full))

(test-end "direct encoding and decoding")

#| For direct encoding, the test properties are a bit different, because the character set is a parameter:

   a) encode-string will not encode any character outside of the character set
   b) encode-string will encode any character in the character set, including reserved
   c) encode-string will potentially encode the percent sign, interpreting it as a character

   d) decode-string will not decode any character outside of the character set
   e) decode-string will decode any character in the character set
   f) decode-string will decode an escaped percent sign to a character |#

(define (encode-clear-property encode-this)
  (lambda (str)
    (string=? str (encode-string str encode-this))))

(define (encode-escaped-property encode-this)
  (lambda (ins str)
    (if (string-null? str)
        (let ([updated (encode-string (string ins) encode-this)]
              [expected (char->percent-encoded-string ins)])
          (string=? updated expected))
        (let* ([pos (fx+ 1 (random (string-length str)))]
               [lhs (string-take str pos)]
               [rhs (string-drop str pos)]
               [updated  (string-append lhs (string ins) rhs)]
               [expected (string-append lhs (char->percent-encoded-string ins) rhs)])
          (string=? (encode-string updated encode-this)
                    expected)))))

(define (test-encode-string desc cset iter)
  (let* ([excluding (char-set->string (char-set-complement (char-set-union cset (char-set #\%))))]
         [generator (make-random-string-generator 12 excluding)])
    (test-begin desc)
    ;; a) Just generate a string we expect to be completely in the clear.
    (test-property (encode-clear-property cset) (list generator) iter)

    ;; b) Insert a single character in the reserved set we expect to be encoded, rest unencoded
    (test-property (encode-escaped-property cset) (list (cset-generator char-set:reserved) generator) iter)

    ;; c) Like (b), but test inserting a percent-sign explicitly
    (test-property (encode-escaped-property cset) (list (circular-generator #\%) generator) iter)

    (test-end)))

(define normalize-newline
  (let ([cs:nl (char-set #\x000A #\x000D #\x0085 #\x2028 #\x2029)])
    (lambda (char)
      (if (char-set-contains? cs:nl char)
          #\newline
          char))))

(define (decode-property decode-this)
  (lambda (str)
    (let* ([expected/chars
            ;; Start by going through the input string to generated data to be decoded:
            (string-fold-right (lambda (char acc)
                                 (if (char-set-contains? decode-this char)
                                     (cons char acc)
                                     (let ([str (char->percent-encoded-string
                                                 (normalize-newline char))])
                                       (append (string->list str) acc))))
                               '() str)]
           [expected
            (list->string expected/chars)]
           [all-encoded
            (string-concatenate
             (map char->percent-encoded-string
                  (string->list str)))]
           [some-decoded
            (decode-string all-encoded decode-this)])
      (string=? expected
                some-decoded))))

(define (test-decode-string desc cset iter)
  (let ([^cset (char-set-complement cset)])
    (test-begin desc)
    ;; (d)
    (test-property (decode-property cset)
                   (list (make-random-string-generator 12 (char-set->string ^cset)))
                   iter)
    ;; (e)
    (test-property (decode-property ^cset)
                   (list (make-random-string-generator 12 (char-set->string cset)))
                   iter)
    ;; Like (e), but test decoding a percent-sign explicitly
    (test-property (decode-property (char-set #\%))
                   (list (make-random-string-generator 12 (char-set->string (char-set-union cset (char-set #\%)))))
                   iter)
    (test-end)))

;;;
(test-encode-string "encode-string" char-set:uri *iterations*)
(test-encode-string "encode-string" char-set:iri *iterations*)
(test-decode-string "decode-string" char-set:uri *iterations*)
(test-decode-string "decode-string" char-set:iri *iterations*)
