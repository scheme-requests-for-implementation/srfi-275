;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define-syntax (run-parse-tests stx)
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
                    [test-ipv6-components (format-id #'ka "test-ipv6-components")])
        #'(begin
            (define label (string-upcase (symbol->string 'typ)))

            (define gen-range make-random-integer-generator)

            (define (expected-parse? scheme user host port path query fragment)
              (guard (ex [(and (who-condition? ex)
                               (eq? (condition-who ex) 'from-string))
                          #f]
                         [else (raise-continuable ex)])
                (let* ([str (flat-string scheme user host port path query fragment)]
                       [ident (from-string str)])
                  (and (or (not scheme) (equal? scheme (get-scheme ident)))
                       (equal? user (get-user ident))
                       (equal? host (get-host ident))
                       (equal? port (get-port ident))
                       (path=? path (get-path ident))
                       (equal? query (get-query ident))
                       (equal? fragment (get-fragment ident))))))

            (define (test-ipv6-components desc min-octets max-octets)
              (let ([gen-len (gen-range 0 n)])
                (test-begin (format desc label))
                (test-property expected-parse?
                               (list (make-scheme-generator gen-len)
                                     (user-generator gen-len #t #t)
                                     (make-ipv6-generator min-octets max-octets #t)
                                     (make-port-generator #t)
                                     (make-abempty-path-generator gen-len gen-len cs:segment #t #t)
                                     (query-generator gen-len #t #t)
                                     (fragment-generator gen-len #t #t))
                               iter)
                (test-end)))

            (test-ipv6-components "~a IPv6 address (seven segments)" 7 7)
            (test-ipv6-components "~a IPv6 address (six segments)"   6 6)
            (test-ipv6-components "~a IPv6 address (five segments)"  5 5)
            (test-ipv6-components "~a IPv6 address (four segments)"  4 4)
            (test-ipv6-components "~a IPv6 address (three segments)" 3 3)
            (test-ipv6-components "~a IPv6 address (two segments)"   2 2)
            (test-ipv6-components "~a IPv6 address (one segment)"    1 1)
            (test-ipv6-components "~a IPv6 address (:: alone)"       0 0)
            (test-ipv6-components "~a IPv6 address (1-8 segments)"   1 8)
            (test-ipv6-components "~a IPv6 address (IPv4 address)"   0 0)

            (define (test-ipv6-components/fail desc min-octets max-octets)
              (let ([gen-len (gen-range 0 n)])
                (test-begin (format desc label))
                (test-property-expect-fail expected-parse?
                                           (list (make-scheme-generator gen-len)
                                                 (user-generator gen-len #t #t)
                                                 (make-ipv6-generator min-octets max-octets #t)
                                                 (make-port-generator #t)
                                                 (make-abempty-path-generator gen-len gen-len cs:segment #t #t)
                                                 (query-generator gen-len #t #t)
                                                 (fragment-generator gen-len #t #t))
                                           iter)
                (test-end)))

            (test-ipv6-components/fail "~a reject more than nine IPv6 segments" 9 15)

            (test-begin (format "~a IPv4 address" label))
            (test-property expected-parse?
                           (list (make-scheme-generator (gen-range 0 n))
                                 (user-generator (gen-range 0 n) #t #f)
                                 (make-ipv4-generator)
                                 (make-port-generator #t)
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t)
                                 (query-generator (gen-range 0 n) #t #f)
                                 (fragment-generator (gen-range 0 n) #t #f))
                           iter)
            (test-end)

            (test-begin (format "~a IPvFuture address" label))
            (test-property expected-parse?
                           (list (make-scheme-generator (gen-range 0 n))
                                 (user-generator (gen-range 0 n) #t #f)
                                 (make-ipvfuture-generator (gen-range 1 n))
                                 (make-port-generator #t)
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #t #t)
                                 (query-generator (gen-range 0 n) #t #f)
                                 (fragment-generator (gen-range 0 n) #t #f))
                           iter)
            (test-end)

            (define (test-with-non-component desc zero-this incl-escapes?)
              (let* ([gen-len (gen-range 0 12)]
                     [generators (list (make-scheme-generator gen-len)
                                       (user-generator gen-len #f incl-escapes?)
                                       (host-generator gen-len 0 8 #f #t incl-escapes?)
                                       (make-port-generator #f)
                                       (make-abempty-path-generator gen-len gen-len cs:segment incl-escapes? #t)
                                       (query-generator gen-len #t incl-escapes?)
                                       (fragment-generator gen-len #t incl-escapes?))])
                (case zero-this
                  [(user) (list-set! generators 1 (circular-generator #f))]
                  [(host) (list-set! generators 2 (circular-generator #f))]
                  [(port) (list-set! generators 3 (circular-generator #f))]
                  [(path) (list-set! generators 4 empty-path)]
                  [(query) (list-set! generators 5 (circular-generator #f))]
                  [(fragment) (list-set! generators 6 (circular-generator #f))]
                  [(#f) (void)]
                  [else (error #f "no component supplied")])
                (test-begin (format desc label))
                (test-property expected-parse? generators iter)
                (test-end)))

            (test-with-non-component "all ~a components filled out" #f #f)
            (test-with-non-component "all ~a components except user filled out" 'user #f)
            (test-with-non-component "all ~a components except host filled out" 'host #f)
            (test-with-non-component "all ~a components except port filled out" 'port #f)
            (test-with-non-component "all ~a components except path filled out" 'path #f)
            (test-with-non-component "all ~a components except query filled out" 'query #f)
            (test-with-non-component "all ~a components except fragment filled out" 'fragment #f)

            (test-with-non-component "all ~a components filled out (escapes)" #f #t)
            (test-with-non-component "all ~a components except user filled out (escapes)" 'user #t)
            (test-with-non-component "all ~a components except host filled out (escapes)" 'host #t)
            (test-with-non-component "all ~a components except port filled out (escapes)" 'port #t)
            (test-with-non-component "all ~a components except path filled out (escapes)" 'path #t)
            (test-with-non-component "all ~a components except query filled out (escapes)" 'query #t)
            (test-with-non-component "all ~a components except fragment filled out (escapes)" 'fragment #t)

            (test-begin (format "~a empty host, nil user/port" label))
            (test-property expected-parse?
                           (list (make-scheme-generator (gen-range 0 n))
                                 (circular-generator #f)
                                 (circular-generator "")
                                 (circular-generator #f)
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                 (query-generator (gen-range 0 n) #t #f)
                                 (fragment-generator (gen-range 0 n) #t #f)))
            (test-end)

            (test-begin (format "~a empty user, nil host/port" label))
            (test-property expected-parse?
                           (list (make-scheme-generator (gen-range 0 n))
                                 (circular-generator "")
                                 (circular-generator #f)
                                 (circular-generator #f)
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                 (query-generator (gen-range 0 n) #t #f)
                                 (fragment-generator (gen-range 0 n) #t #f)))
            (test-end)

            (test-begin (format "~a empty port treated as #f and implies empty host" label))

            (define (expected-parse/nil-port? scheme path query fragment)
              (guard (ex [(and (who-condition? ex)
                               (eq? (condition-who ex) 'from-string))
                          #f]
                         [else (raise-continuable ex)])
                (let* ([str (flat-string scheme #f #f "" path query fragment)]
                       [ident (from-string str)])
                  (and
                   (or (not scheme) (equal? scheme (get-scheme ident)))
                   (not (get-user ident))
                   (equal? "" (get-host ident))
                   (not (get-port ident))
                   (path=? path (get-path ident))
                   (equal? query (get-query ident))
                   (equal? fragment (get-fragment ident))))))

            (test-property expected-parse/nil-port?
                           (list (make-scheme-generator (gen-range 0 n))
                                 (make-abempty-path-generator (gen-range 0 n) (gen-range 0 n) cs:segment #f #t)
                                 (query-generator (gen-range 0 n) #t #f)
                                 (fragment-generator (gen-range 0 n) #t #f))
                           iter)
            (test-end)
            ;;;
            ))]))

(run-parse-tests uri *length* *iterations*)
(run-parse-tests iri *length* *iterations*)
