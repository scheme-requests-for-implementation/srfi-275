;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define-syntax (define-resource-identifier stx)
  (define format-id
    (lambda (tid fmt . args)
      (datum->syntax tid
                     (string->symbol
                      (apply format fmt (map syntax->datum args))))))
  (define (upcase-type tid typ)
    (let ([lower (symbol->string (syntax->datum typ))])
      (datum->syntax tid
                     (string->symbol (string-upcase lower)))))
  (syntax-case stx ()
    [(ka rfc typ octetsr kons)
     (with-syntax ([upcased (upcase-type #'ka #'typ)]
                   [rtd (format-id #'ka "$~a" #'typ)]
                   [make-raw (format-id #'ka "make-raw-~a" #'typ)]
                   [make-empty (format-id #'ka "empty-~a" #'typ)]
                   [typ? (format-id #'ka "~a?" #'typ)]
                   [non-relative? (format-id #'ka "non-relative-~a?" #'typ)]
                   [relative? (format-id #'ka "relative-~a?" #'typ)]
                   [rfc-absolute? (format-id #'ka "~a-absolute-~a?" #'rfc #'typ)]
                   ;;
                   [=? (format-id #'ka "~a=?" #'typ)]
                   [copy-ident* (format-id #'ka "copy-~a" #'typ)]
                   ;;
                   [get-scheme (format-id #'ka "~a-scheme" #'typ)]
                   [set-scheme! (format-id #'ka "set-~a-scheme!" #'typ)]
                   [update-scheme (format-id #'ka "update-~a-scheme" #'typ)]
                   [get-user (format-id #'ka "~a-user" #'typ)]
                   [set-user! (format-id #'ka "set-~a-user!" #'typ)]
                   [update-user (format-id #'ka "update-~a-user" #'typ)]
                   [get-host (format-id #'ka "~a-host" #'typ)]
                   [set-host! (format-id #'ka "set-~a-host!" #'typ)]
                   [update-host (format-id #'ka "update-~a-host" #'typ)]
                   [get-port (format-id #'ka "~a-port" #'typ)]
                   [set-port! (format-id #'ka "set-~a-port!" #'typ)]
                   [update-port (format-id #'ka "update-~a-port" #'typ)]
                   [get-path (format-id #'ka "~a-path" #'typ)]
                   [set-path! (format-id #'ka "set-~a-path!" #'typ)]
                   [update-path (format-id #'ka "update-~a-path" #'typ)]
                   [get-query (format-id #'ka "~a-query" #'typ)]
                   [set-query! (format-id #'ka "set-~a-query!" #'typ)]
                   [update-query (format-id #'ka "update-~a-query" #'typ)]
                   [get-fragment (format-id #'ka "~a-fragment" #'typ)]
                   [set-fragment! (format-id #'ka "set-~a-fragment!" #'typ)]
                   [update-fragment (format-id #'ka "update-~a-fragment" #'typ)]
                   ;;
                   [user+pass (format-id #'ka "~a-username+password" #'typ)]
                   [get-authority (format-id #'ka "~a-authority" #'typ)]
                   [set-authority! (format-id #'ka "set-~a-authority!" #'typ)]
                   [update-authority (format-id #'ka "update-~a-authority" #'typ)]
                   ;;
                   [ident-path-segment-ref (format-id #'ka "~a-path-segment-ref" #'typ)]
                   [ident-path-segment-set! (format-id #'ka "~a-path-segment-set!" #'typ)]
                   [ident-path-segment-update (format-id #'ka "~a-path-segment-update" #'typ)]
                   ;;
                   [ident->string (format-id #'ka "~a->string" #'typ)]
                   [get-ident (format-id #'ka "get-~a" #'typ)]
                   [get-non-relative (format-id #'ka "get-non-relative-~a" #'typ)]
                   [get-rfc-absolute (format-id #'ka "get-~a-absolute-~a" #'rfc #'typ)]
                   [string->ident (format-id #'ka "string->~a" #'typ)]
                   [string->non-relative (format-id #'ka "string->non-relative-~a" #'typ)]
                   [string->rfc-absolute (format-id #'ka "string->~a-absolute-~a" #'rfc #'typ)]
                   ;;
                   [cs:unreserved (format-id #'ka "char-set:~a-unreserved" #'typ)]
                   [cs:userinfo (format-id #'ka "char-set:~a-userinfo" #'typ)]
                   [cs:regname (format-id #'ka "char-set:~a-reg-name" #'typ)]
                   [cs:segment (format-id #'ka "char-set:~a-segment" #'typ)]
                   [cs:query (format-id #'ka "char-set:~a-query" #'typ)]
                   [cs:fragment (format-id #'ka "char-set:~a-fragment" #'typ)]
                   [cs:pchar^esc (format-id #'ka "char-set:~a-pchar-unescaped" #'typ)])
       #'(begin
           (define non-ident-message (format "not an ~a or relative reference" 'upcased))
           (define get-scheme-message (format "not a non-relative ~a" 'upcased))
           (define abs-empty-message (format "EOF object indicated absolute ~a was empty" 'upcased))

           (define (raise-fragment port who)
             (error who "encountered fragment" #\# (last-port-position port)))

           (define cs:^segment (char-set-complement cs:segment))

           (define-record-type (rtd make-raw typ?)
             (parent ident)
             (opaque #t)
             (sealed #t))

           (define make-empty
             (let ([emp (make-raw #f #f #f #f
                                  (empty-path)
                                  #f #f)])
               (lambda () emp)))

           (define (non-relative? ident)
             (and (typ? ident)
                  (ident-raw-scheme ident)))

           (define (relative? ident)
             (and (typ? ident)
                  (not (ident-raw-scheme ident))))

           (define (rfc-absolute? ident)
             (and (non-relative? ident)
                  (not (ident-raw-fragment ident))))

           (define (copy-ident* who ident)
             (if (typ? ident)
                 (copy-ident make-raw ident)
                 (assertion-violation who non-ident-message ident)))

           (define =?
             (case-lambda
              [(ident1 ident2)
               (cond [(not (typ? ident1))
                      (assertion-violation '=? non-ident-message ident1)]
                     [(not (typ? ident2))
                      (assertion-violation '=? non-ident-message ident2)]
                     [else
                      (ident=? ident1 ident2)])]
              [(ident1 ident2 . ident*)
               (let loop ([curr ident1] [pool (cons ident2 ident*)])
                 (or (null? pool)
                     (and (=? curr (car pool))
                          (loop (car pool) (cdr pool)))))]))

           (define (get-scheme ident)
             (cond [(non-relative? ident)
                    (decode-raw-component->string (ident-raw-scheme ident) 'get-scheme #f)]
                   [(relative? ident)
                    (assertion-violation 'get-scheme "relative references have no scheme" ident)]
                   [else
                    (assertion-violation 'get-scheme get-scheme-message ident)]))

           (define (%set-scheme! who ident str)
             (cond [(non-relative? ident)
                    (set-ident-raw-scheme! ident (string->raw-scheme str ident who))]
                   [(relative? ident)
                    (assertion-violation who "relative references have no scheme" ident)]
                   [else
                    (assertion-violation who non-ident-message ident)]))

           (define (set-scheme! ident str) (%set-scheme! 'set-scheme! ident str))

           (define (update-scheme ident str)
             (let ([tgt (copy-ident* 'update-scheme ident)])
               (%set-scheme! 'update-scheme tgt str)
               tgt))

           (define (get-user ident)
             (if (typ? ident)
                 (and (ident-raw-user ident)
                      (decode-raw-component->string (ident-raw-user ident) 'get-user #f))
                 (assertion-violation 'get-user non-ident-message ident)))

           (define (%set-user! who ident str)
             (cond [(not (typ? ident))
                    (assertion-violation who non-ident-message ident)]
                   [(authority-settable? ident str user-sets-authority?)
                    (set-ident-raw-user! ident (string->raw-user str who))]
                   [else
                    (error who "cannot set user given path" str ident)]))

           (define (set-user! ident str) (%set-user! 'set-user! ident str))

           (define (update-user ident str)
             (let ([tgt (copy-ident* 'update-user ident)])
               (%set-user! 'update-user tgt str)
               tgt))

           (define (user+pass ident)
             (if (typ? ident)
                 (split-raw-userinfo (ident-raw-user ident) 'user+pass)
                 (assertion-violation 'user+pass non-ident-message ident)))

           (define (get-host ident)
             (if (typ? ident)
                 (and (ident-raw-host ident)
                      (decode-raw-component->string (ident-raw-host ident) 'get-host #f))
                 (assertion-violation 'get-host non-ident-message ident)))

           (define (%set-host! who ident str)
             (cond [(not (typ? ident))
                    (assertion-violation who non-ident-message ident)]
                   [(authority-settable? ident str host-sets-authority?)
                    (set-ident-raw-host! ident (string->raw-host str who))]
                   [else
                    (error who "cannot set host given path" str ident)]))

           (define (set-host! ident str) (%set-host! 'set-host! ident str))

           (define (update-host ident str)
             (let ([tgt (copy-ident* 'update-host ident)])
               (%set-host! 'update-host tgt str)
               tgt))

           (define (get-port ident)
             (if (typ? ident)
                 (ident-port ident)
                 (assertion-violation 'get-port non-ident-message ident)))

           (define (valid-port? port)
             (or (not port)
                 (and (fixnum? port) (fx>=? port 0))))

           (define (%set-port! who ident k)
             (cond [(not (valid-port? k))
                    (assertion-violation who "port to set is not a non-negative fixnum or #f" k)]
                   [(not (typ? ident))
                    (assertion-violation who non-ident-message ident)]
                   [(authority-settable? ident k port-sets-authority?)
                    (set-ident-port! ident k)]
                   [else
                    (error who "cannot set port given path" k ident)]))

           (define (set-port! ident k) (%set-port! 'set-port! ident k))

           (define (update-port ident k)
             (let ([tgt (copy-ident* 'update-port ident)])
               (%set-port! 'update-port tgt k)
               tgt))

           (define (get-path ident)
             (if (typ? ident)
                 (ident-path ident)
                 (assertion-violation 'get-path non-ident-message ident)))

           (define (%set-path! who ident path)
             (cond [(not (path? path))
                    (assertion-violation who "not a path object" path)]
                   [(not (typ? ident))
                    (assertion-violation who non-ident-message ident)]
                   [(path-settable? ident path)
                    (set-ident-path! ident (filter-path path))]
                   [else
                    (error who "cannot set path given authority" path ident)]))

           (define (set-path! ident path) (%set-path! 'set-path! ident path))

           (define (update-path ident path)
             (let ([tgt (copy-ident* 'update-path ident)])
               (%set-path! 'update-path tgt path)
               tgt))

           (define (get-query ident)
             (if (typ? ident)
                 (and (ident-raw-query ident)
                      (decode-raw-component->string (ident-raw-query ident) 'get-query #f))
                 (assertion-violation 'get-query non-ident-message ident)))

           (define (%set-query! who ident str)
             (if (typ? ident)
                 (set-ident-raw-query! ident (string->raw-query str who))
                 (assertion-violation who non-ident-message ident)))

           (define (set-query! ident str) (%set-query! 'set-query! ident str))

           (define (update-query ident str)
             (let ([tgt (copy-ident* 'update-query ident)])
               (%set-query! 'update-query tgt str)
               tgt))

           (define (get-fragment ident)
             (if (typ? ident)
                 (and (ident-raw-fragment ident)
                      (decode-raw-component->string (ident-raw-fragment ident) 'get-fragment #f))
                 (assertion-violation 'get-fragment non-ident-message ident)))

           (define (%set-fragment! who ident str)
             (if (typ? ident)
                 (set-ident-raw-fragment! ident (string->raw-fragment str who))
                 (assertion-violation who non-ident-message ident)))

           (define (set-fragment! ident str) (%set-fragment! 'set-fragment! ident str))

           (define (update-fragment ident str)
             (let ([tgt (copy-ident* 'update-fragment ident)])
               (%set-fragment! 'update-fragment tgt str)
               tgt))

           #|
              Compound authority procedures
           |#
           (define (get-authority ident)
             (let ([raw-user (ident-raw-user ident)]
                   [raw-host (ident-raw-host ident)])
               (values (and raw-user (decode-raw-component->string raw-user 'get-authority #f))
                       (and raw-host (decode-raw-component->string raw-host 'get-authority #f))
                       (ident-port ident))))

           (define (%set-authority! who ident user host port)
             (cond [(not (typ? ident))
                    (assertion-violation who non-ident-message ident)]
                   [(authority-settable? ident #f (lambda _ (or user host port)))
                    (set-ident-raw-user! ident (string->raw-user user who))
                    (set-ident-raw-host! ident (string->raw-host host who))
                    (set-ident-port! ident port)]
                   [else
                    (error who "cannot set authority components given path" user host port ident)]))

           (define (set-authority! ident user host port)
             (%set-authority! 'set-authority! ident user host port))

           (define (update-authority ident user host port)
             (let ([tgt (copy-ident* 'update-authority ident)])
               (%set-authority! 'update-authority tgt user host port)
               tgt))

           #|
              In the following string serialisations, there is separate treatment
              of authority because an empty authority is distinct from all three
              components being #f, in which case there is a // prefix
           |#
           (define get-authority-string
             (let ([if-exists
                    (lambda (field prefix suffix)
                      (if field
                          (string-append prefix field suffix)
                          ""))]
                   [port->string
                    (lambda (port)
                      (and port (number->string port)))])
               (lambda (ident)
                 (call-with-values (lambda () (get-authority ident))
                   (lambda (user host port)
                     (and (or user host port)
                          (string-append (if-exists user "" "@")
                                         (if-exists host "" "")
                                         (if-exists (port->string port) ":" ""))))))))

           (define (ident->string ident)
             (if (not (typ? ident))
                 (assertion-violation 'ident->string non-ident-message ident)
                 (let ([if-exists
                        (lambda (getter prefix suffix)
                          (let ([sought (getter ident)])
                            (if sought
                                (string-append prefix sought suffix)
                                "")))]
                       [non-raw-scheme
                        (if (not (ident-raw-scheme ident))
                            ""
                            (string-append
                             (decode-raw-component->string (ident-raw-scheme ident) 'get-scheme #f)
                             ":"))])
                   (string-append non-raw-scheme
                                  (if-exists get-authority-string "//" "")
                                  (path->string (get-path ident))
                                  (if-exists get-query    "?" "")
                                  (if-exists get-fragment "#" "")))))

           #|
              Readers from textual input port
           |#
           (define (%get-ident port stop-on who)
             (if (textual-port? port)
                 (let ([slots (make-raw #f #f #f #f (empty-path) #f #f)])
                   (let ([curr (get-char port)])
                     (cond [(stop-here? stop-on curr)
                            (with-eof port stop-on (make-raw #f #f #f #f (empty-path) #f #f))]
                           [(char=? curr #\:)
                            (error who "colon indicated that scheme was empty" #\: 0)]
                           [(char-set-contains? char-set:alpha curr)
                            (consume-scheme port curr slots stop-on who #f)]
                           [(char=? curr #\/)
                            (consume-authority port slots stop-on who #f)]
                           [(char=? curr #\?)
                            (consume-query port slots stop-on who #f)]
                           [(char=? curr #\#)
                            (consume-fragment port slots stop-on who #f)]
                           [(char=? curr #\%)
                            (consume-path/noscheme port (consume-escapes port who) slots stop-on who #f)]
                           [(char-set-contains? cs:segment curr)
                            (let ([ini* (kons (octetsr curr) '())])
                              (consume-path/noscheme port ini* slots stop-on who #f))]
                           [else
                            (error who "char is not valid within any segment" curr 0)]))
                   slots)
                 (assertion-violation who "not a textual input port" port)))

           (define (%get-non-relative port stop-on who)
             (if (textual-port? port)
                 (let ([slots (make-raw #f #f #f #f (empty-path) #f #f)])
                   (let ([curr (get-char port)])
                     (cond [(stop-here? stop-on curr)
                            (with-eof port stop-on (make-raw #f #f #f #f (empty-path) #f #f))]
                           [(char=? curr #\:)
                            (error who "colon indicated that scheme was empty" #\: 0)]
                           [(char-set-contains? char-set:alpha curr)
                            (consume-scheme port curr slots stop-on who #f)]
                           [else
                            (error who "char is not valid withine scheme" curr 0)]))
                   slots)
                 (assertion-violation who "not a textual input port" port)))

           (define (%get-rfc-absolute port stop-on who)
             (if (textual-port? port)
                 (let ([slots (make-raw #f #f #f #f (empty-path) #f #f)])
                   (let ([curr (get-char port)])
                     (cond [(stop-here? stop-on curr)
                            (error who abs-empty-message stop-on 0)]
                           [(char=? curr #\:)
                            (error who "colon indicated that scheme was empty" #\: 0)]
                           [(char=? curr #\#)
                            (raise-fragment port who)]
                           [(char-set-contains? char-set:alpha curr)
                            (consume-scheme port curr slots stop-on who #t)]
                           [else
                            (error who "char is not valid within scheme" curr 0)])
                   slots))
                 (assertion-violation who "not a textual input port" port)))

           #|
              Publicly-exported port-specific getters, string conversion procedures
           |#
           (define get-ident
             (case-lambda
              [(port) (%get-ident port (eof-object) 'get-ident)]
              [(port stop-on) (%get-ident port stop-on 'get-ident)]))

           (define get-non-relative
             (case-lambda
              [(port) (%get-non-relative port (eof-object) 'get-non-relative)]
              [(port stop-on) (%get-non-relative port stop-on 'get-non-relativeri)]))

           (define get-rfc-absolute
             (case-lambda
              [(port) (%get-rfc-absolute port (eof-object) 'get-rfc-absolute)]
              [(port stop-on) (%get-rfc-absolute port stop-on 'get-rfc-absolute)]))

           (define (string->ident str)
             (if (string? str)
                 (%get-ident (open-string-input-port str) (eof-object) 'string->ident)
                 (assertion-violation 'string->ident "not a string" str)))

           (define (string->non-relative str)
             (if (string? str)
                 (%get-non-relative (open-string-input-port str) (eof-object) 'string->non-relative)
                 (assertion-violation 'string->non-relative "not a string" str)))

           (define (string->rfc-absolute str)
             (if (string? str)
                 (%get-rfc-absolute (open-string-input-port str) (eof-object) 'string->rfc-absolute)
                 (assertion-violation 'string->rfc-absolute "not a string" str)))

           #|
              Recursive descent body
           |#
           (define (consume-scheme port ini slots stop-on who abs?)
             #;(display "consume scheme\n")
             (let loop ([acc `(,(char->integer ini))])
               (let ([curr (get-char port)])
                 (cond
                  [(stop-here? stop-on curr)
                   (let ([path #;(make-raw-relative-path ;
                                   `(,(reverse-list->u16vector acc)))
                               (finalise-path make-raw-relative-path '() acc)])
                     (with-eof port stop-on (set-ident-path! slots path)))]
                  [(char=? curr #\:)
                   (set-ident-raw-scheme! slots (reverse-list->u16vector acc))
                   (let ([curr2 (get-char port)])
                     (cond [(stop-here? stop-on curr2)
                            (with-eof port stop-on (void))]
                           [(char=? curr2 #\/) (consume-authority port slots stop-on who abs?)]
                           [(char=? curr2 #\?) (consume-query port slots stop-on who abs?)]
                           [(char=? curr2 #\#)
                            (if abs?
                                (raise-fragment port who)
                                (consume-fragment port slots stop-on who abs?))]
                           [else (consume-path/rootless port curr2 slots stop-on who abs?)]))]
                  [(char-set-contains? char-set:scheme curr)
                   (loop (cons (char->integer curr) acc))]
                  [(char=? curr #\/)
                   (let ([segment0 (reverse-list->u16vector acc)])
                     (consume-segments port '()
                                       `(,segment0) make-raw-relative-path slots stop-on who abs?))]
                  [(char=? curr #\%)
                   (let ([segment0/incomplete (append (consume-escapes port who) acc)])
                     (consume-path/noscheme port segment0/incomplete slots stop-on who abs?))]
                  [(char=? curr #\?)
                   (set-ident-path! slots (finalise-path make-raw-relative-path '() acc))
                   (consume-query port slots stop-on who abs?)]
                  [(char=? curr #\#)
                   (if abs?
                       (raise-fragment port who)
                       (let ([path (finalise-path make-raw-relative-path '() acc)])
                         (set-ident-path! slots path)
                         (consume-fragment port slots stop-on who abs?)))]
                  [(char-set-contains? cs:segment curr)
                   (let ([segment0/incomplete (cons (char->integer curr) acc)])
                     (consume-path/noscheme port segment0/incomplete slots stop-on who abs?))]
                  [else
                   (error who "char cannot be contained within scheme"
                          curr (last-port-position port))]))))

           (define (consume-authority port slots stop-on who abs?)
             #;(display "consume authority\n")
             (let ([curr (get-char port)])
               (cond [(stop-here? stop-on curr)
                      (with-eof port stop-on
                        (set-ident-path! slots (empty-absolute-path)))]
                     [(char=? curr #\/)
                      ;; second slash
                      (let ([fwd (lookahead-char port)])
                        (cond [(stop-here? stop-on fwd)
                               (set-ident-raw-host! slots (u16vector))]
                              [(char=? fwd #\:)
                               (next port
                                     (consume-user port (last-port-position port) '(#x3A) slots stop-on who abs?))]
                              [(char=? fwd #\@)
                               (set-ident-raw-user! slots (u16vector))
                               (next port (consume-host port slots stop-on who abs?))]
                              [(char=? fwd #\[)
                               #| Final catch-all actually hands over to consume-host-rest,
                                  so this special-cases treatment of the opening square bracket: |#
                               (consume-host port slots stop-on who abs?)]
                              [else
                               (consume-user port (port-position port) '() slots stop-on who abs?)]))]
                     [(char=? curr #\%)
                      (let ([lst (next port (consume-escapes port who))])
                        (consume-path/absolute port lst slots stop-on who abs?))]
                     [(char-set-contains? cs:pchar^esc curr)
                      (let ([lst (kons (octetsr curr) '())])
                        (consume-path/absolute port lst slots stop-on who abs?))]
                     [(char=? curr #\?)
                      (set-ident-path! slots (empty-absolute-path))
                      (consume-query port slots stop-on who abs?)]
                     [(char=? curr #\#)
                      (set-ident-path! slots (empty-absolute-path))
                      (consume-fragment port slots stop-on who abs?)]
                     [else
                      (error who "char cannot be contained in any component"
                             curr (last-port-position port))])))

           (define (consume-user port start acc slots stop-on who abs?)
             #;(display "consume user\n")
             (let loop ([acc acc])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (set-port-position! port start)
                        (consume-host port slots stop-on who abs?)]
                       [(or (char=? curr #\/)
                            (char=? curr #\?))
                        (set-port-position! port start)
                        (consume-host port slots stop-on who abs?)]
                       [(char=? curr #\#)
                        (if abs?
                            (raise-fragment port who)
                            (begin (set-port-position! port start)
                                   (consume-host port slots stop-on who abs?)))]
                       [(or (char=? curr #\:)
                            (char-set-contains? cs:unreserved curr))
                        (loop (kons (octetsr curr) acc))]
                       [(char=? curr #\%)
                        (loop (append (consume-escapes port who) acc))]
                       [(char-set-contains? char-set:sub-delims curr)
                        (loop (cons (char->integer curr) acc))]
                       [(char=? curr #\@)
                        (set-ident-raw-user! slots (reverse-list->u16vector acc))
                        (consume-host port slots stop-on who abs?)]
                       [(char-set-contains? cs:regname curr)
                        (set-port-position! port start)
                        (consume-host port slots stop-on who abs?)]
                       [else
                        (error who "char cannot be contained within user or host" curr (last-port-position port))]))))

           (define (consume-host port slots stop-on who abs?)
             #;(display "consume host\n")
             (let ([fwd (lookahead-char port)])
               (cond
                [(stop-here? stop-on fwd)
                 (finalise-host! slots '())]
                [(char=? fwd #\[)
                 (let* ([iplit (next port (consume-ip-literal port stop-on who))]
                        [curr (get-char port)])
                   (cond [(stop-here? stop-on curr)
                          (with-eof port stop-on
                                    (set-ident-raw-host! slots iplit))]
                         [(char=? curr #\:)
                          (set-ident-raw-host! slots iplit)
                          (consume-port port slots stop-on who abs?)]
                         [(char=? curr #\?)
                          (set-ident-raw-host! slots iplit)
                          (consume-query port slots stop-on who abs?)]
                         [(char=? curr #\#)
                          (if abs?
                              (raise-fragment port who)
                              (begin (set-ident-raw-host! slots iplit)
                                     (consume-fragment port slots stop-on who abs?)))]
                         [(char=? curr #\/)
                          (set-ident-raw-host! slots iplit)
                          (consume-path/abempty port slots stop-on who abs?)]
                         [else
                          (error who "char cannot be contained within host" curr (last-port-position port))]))]
                [else
                 (consume-host/rest port '() slots stop-on who abs?)])))

           (define (consume-host/rest port prev slots stop-on who abs?)
             #;(display "consume host/rest\n")
             (let loop ([acc prev])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (with-eof port stop-on
                                  (finalise-host! slots acc))]
                       [(char-set-contains? cs:regname curr)
                        (loop (kons (octetsr curr) acc))]
                       [(char=? curr #\%)
                        (loop (append (consume-escapes port who) acc))]
                       [(char=? curr #\:)
                        (finalise-host! slots acc)
                        (consume-port port slots stop-on who abs?)]
                       [(char=? curr #\?)
                        (finalise-host! slots acc)
                        (consume-query port slots stop-on who abs?)]
                       [(char=? curr #\#)
                        (if abs?
                            (raise-fragment port who)
                            (begin (finalise-host! slots acc)
                                   (consume-fragment port slots stop-on who abs?)))]
                       [(char=? curr #\/)
                        (finalise-host! slots acc)
                        (consume-path/abempty port slots stop-on who abs?)]
                       [else
                        (error who "char cannot be contained within host"
                               curr (last-port-position port))]))))

           (define (consume-port port slots stop-on who abs?)
             #;(display "consume port\n")
             (let loop ([acc '()])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (with-eof port stop-on
                                  (finalise-port! slots acc))]
                       [(char-set-contains? char-set:numeric curr)
                        (loop (cons curr acc))]
                       [(char=? curr #\/)
                        (finalise-port! slots acc)
                        (consume-path/abempty port slots stop-on who abs?)]
                       [(char=? curr #\?)
                        (finalise-port! slots acc)
                        (consume-query port slots stop-on who abs?)]
                       [(char=? curr #\#)
                        (if abs?
                            (raise-fragment port who)
                            (begin (finalise-port! slots acc)
                                   (consume-fragment port slots stop-on who abs?)))]
                       [else
                        (error who "char cannot be contained within (numeric) port"
                               curr (last-port-position port))]))))

           (define (consume-path/noscheme port rseg-lead slots stop-on who abs?)
             #;(display "consume path-noscheme\n")
             (let loop ([rsegment rseg-lead] [acc '()])
               (let ([curr (get-char port)])
                 (cond
                  [(stop-here? stop-on curr)
                   (with-eof port stop-on
                             (set-ident-path! slots
                                              (finalise-path make-raw-relative-path acc rsegment)))]
                  [(char=? curr #\/)
                   (let ([segment0 (reverse-list->u16vector rsegment)])
                     (consume-segments port '()
                                       `(,segment0) make-raw-relative-path slots stop-on who abs?))]
                  [(char=? curr #\?)
                   (set-ident-path! slots (finalise-path make-raw-relative-path acc rsegment))
                   (consume-query port slots stop-on who abs?)]
                  [(char=? curr #\#)
                   (if abs?
                       (raise-fragment port who)
                       (begin (set-ident-path! slots (finalise-path make-raw-relative-path acc rsegment))
                              (consume-fragment port slots stop-on who abs?)))]
                  [(char-set-contains? cs:unreserved curr)
                   (loop (kons (octetsr curr) rsegment) acc)]
                  [(char=? curr #\@)
                   (loop (cons #x40 rsegment) acc)]
                  [(char=? curr #\%)
                   (loop (append (consume-escapes port who)
                                 rsegment)
                         acc)]
                  [(char-set-contains? char-set:sub-delims curr)
                   (loop (cons (char->integer curr) rsegment) acc)]
                  [(char=? curr #\:)
                   (error who "colon is not valid in the first path segment"
                          #\: (last-port-position port))]
                  [else
                   (error who"char is not valid within a path segment"
                          curr (last-port-position port))]))))

           (define (consume-path/rootless port ini slots stop-on who abs?)
             #;(display "consume path-rootless\n")
             (cond [(stop-here? stop-on ini)
                    (with-eof port stop-on
                             (set-ident-path! slots
                                              (finalise-path make-raw-relative-path '() `(,ini))))]
                   [(char-set-contains? cs:unreserved ini)
                    (let ([ini* (kons (octetsr ini) '())])
                      (consume-segments port ini* '()
                                        make-raw-relative-path slots stop-on who abs?))]
                   [(or (char-set-contains? char-set:sub-delims ini)
                        (char=? ini #\:)
                        (char=? ini #\@))
                    (consume-segments port `(,(char->integer ini)) '()
                                      make-raw-relative-path slots stop-on who abs?)]
                   [(char=? ini #\%)
                    (consume-segments port (consume-escapes port who) '()
                                      make-raw-relative-path slots stop-on who abs?)]
                   [else
                    (error who
                           "initial char cannot lead a path-rootless path"
                           ini (last-port-position port))]))

           (define (consume-path/abempty port slots stop-on who abs?)
             #;(display "consume path-abempty\n")
             (consume-segments port '() '() make-raw-absolute-path slots stop-on who abs?))

           (define (consume-path/absolute port ini slots stop-on who abs?)
             #;(display "consume path-absolute\n")
             (consume-segments port ini '() make-raw-absolute-path slots stop-on who abs?))

           (define (consume-segments port rseg-lead complete mkpath slots stop-on who abs?)
             #;(display "common consume-segments\n")
             (let loop ([rsegment rseg-lead] [acc complete])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (with-eof port stop-on
                                  (set-ident-path! slots (finalise-path mkpath acc rsegment)))]
                       [(char-set-contains? cs:unreserved curr)
                        (loop (kons (octetsr curr) rsegment) acc)]
                       [(or (char-set-contains? char-set:sub-delims curr)
                            (char=? curr #\:)
                            (char=? curr #\@))
                        (loop (cons (char->integer curr) rsegment) acc)]
                       [(char=? curr #\%)
                        (loop (append (consume-escapes port who) rsegment) acc)]
                       [(char=? curr #\/)
                        (loop '() (cons (reverse-list->u16vector rsegment) acc))]
                       [(char=? curr #\?)
                        (set-ident-path! slots (finalise-path mkpath acc rsegment))
                        (consume-query port slots stop-on who abs?)]
                       [(char=? curr #\#)
                        (if abs?
                            (raise-fragment port who)
                            (begin (set-ident-path! slots (finalise-path mkpath acc rsegment))
                                   (consume-fragment port slots stop-on who abs?)))]
                       [else
                        (error who"char cannot be contained within segment"
                               curr (last-port-position port))]))))

           (define (consume-query port slots stop-on who abs?)
             #;(display "consume-query\n")
             (let loop ([acc '()])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (with-eof port stop-on
                                  (set-ident-raw-query! slots (reverse-list->u16vector acc)))]
                       [(or (char-set-contains? char-set:sub-delims curr)
                            (char=? curr #\:)
                            (char=? curr #\@))
                        (loop (cons (char->integer curr) acc))]
                       [(char=? curr #\%)
                        (loop (append (consume-escapes port who) acc))]
                       [(char-set-contains? cs:query curr)
                        (loop (kons (octetsr curr) acc))]
                       [(char=? curr #\#)
                        (if abs?
                            (raise-fragment port who)
                            (begin (set-ident-raw-query! slots (reverse-list->u16vector acc))
                                   (consume-fragment port slots stop-on who abs?)))]
                       [else
                        (error who"char cannot be contained within query"
                               curr (last-port-position port))]))))

           (define (consume-fragment port slots stop-on who abs?)
             #;(display "consume-fragment\n")
             (let loop ([acc '()])
               (let ([curr (get-char port)])
                 (cond [(stop-here? stop-on curr)
                        (with-eof port stop-on
                                  (set-ident-raw-fragment! slots (reverse-list->u16vector acc)))]
                       [(char-set-contains? cs:unreserved curr)
                        (loop (kons (octetsr curr) acc))]
                       [(or (char-set-contains? char-set:sub-delims curr)
                            (char=? curr #\:)
                            (char=? curr #\@))
                        (loop (cons (char->integer curr) acc))]
                       [(char=? curr #\%)
                        (loop (append (consume-escapes port who) acc))]
                       [(or (char=? curr #\/)
                            (char=? curr #\?))
                        (loop (cons (char->integer curr) acc))]
                       [else
                        (error who"char cannot be contained within fragment"
                               curr (last-port-position port))]))))

           #|
              Generic utilities for finalising specific components
           |#
           (define (finalise-host! slots rlist)
             (unless (and (null? rlist)
                          (ident-raw-user slots))
               (set-ident-raw-host! slots
                                    (reverse-list->u16vector rlist))))

           (define finalise-port!
             (let ([null-host?
                    (lambda (raw) (or (not raw) (u16vector-empty? raw)))])
               (lambda (slots rlist)
                 (if (and (null? rlist)
                          (and (not (ident-raw-user slots))
                               (null-host? (ident-raw-host slots))))
                     (set-ident-raw-host! slots (u16vector))
                     (let ([port (string->number
                                  (reverse-list->string rlist))])
                       (if (or (null-host? (ident-raw-host slots))
                               (u16vector-empty? (ident-raw-host slots)))
                           (begin (set-ident-raw-host! slots #f)
                                  (set-ident-port! slots port))
                           (set-ident-port! slots port)))))))

           (define (finalise-path mkpath rlist last-rseg)
             (if (and (null? rlist) (null? last-rseg))
                 (mkpath '())
                 (let ([last-segment (reverse-list->u16vector last-rseg)])
                   (mkpath
                    (reverse (cons last-segment rlist))))))

           #;(define (finalise-path mkpath rlist last-rseg)
             (let ([last-segment (reverse-list->u16vector last-rseg)])
               (mkpath
                (reverse (cons last-segment rlist)))))

           #|
              Path segment getters and setters
           |#
           (define (ident-path-segment-ref ident k)
             (if (typ? ident)
                 (guard (ex [(and (who-condition? ex) (eq? (condition-who ex) 'path-ref))
                             (assertion-violation 'ident-path-segment-ref "not a valid index for path of" k ident)]
                            [else
                             (raise-continuable ex)])
                   (path-ref (ident-path ident) k))
                 (assertion-violation 'ident-path-segment-ref non-ident-message ident)))

           (define (%ident-path-segment-set! ident k x who)
             (guard (ex [(and (who-condition? ex) (eq? (condition-who ex) 'list-set!))
                         (assertion-violation who "not a valid index for path of" k ident)]
                        [else
                         (raise-continuable ex)])
               (cond
                [(not (string? x))
                 (assertion-violation who "not a string" x)]
                [(and (non-relative? ident) (ident-has-authority? ident))
                 (list-set! (path-raw-segments (ident-path ident))
                            k
                            (string->raw-segment x cs:^segment who ident k))]
                [(non-relative? ident)
                 (if (and (fxzero? k) (string-null? x))
                     (error who "cannot set initial segment to empty in absence of authority" ident)
                     (list-set! (path-raw-segments (ident-path ident))
                                k
                                (string->raw-segment x cs:^segment who ident k)))]
                [(and (relative? ident) (ident-has-authority? ident))
                 (list-set! (path-raw-segments (ident-path ident))
                            k
                            (string->raw-segment x cs:^segment who ident k))]
                [(relative? ident)
                 (cond [(and (eq? k 0) (string-null? x))
                        (error who "cannot set initial segment to empty in absence of authority in relative reference" ident)]
                       [(and (eq? k 0) (string-any (lambda (c) (char=? c #\:)) x))
                        (error who "cannot set initial segment to contain a colon in absence of authority in relative reference" ident)]
                       [else
                        (list-set! (path-raw-segments (ident-path ident))
                                   k
                                   (string->raw-segment x cs:^segment who ident k))])]
                [else
                 (assertion-violation who non-ident-message ident)])))

           (define (ident-path-segment-set! ident k x)
             (%ident-path-segment-set! ident k x 'ident-path-segment-set!))

           (define (ident-path-segment-update ident k x)
             (let ([tgt (copy-ident* 'ident-path-segment-update ident)])
               (%ident-path-segment-set! tgt k x 'ident-path-segment-update)
               tgt))

           #|
              Internal string conversion procedures
           |#
           (define (string->raw-user str who)
             (cond [(not str) #f]
                   [(string? str)
                    (let ([port (open-string-input-port str)])
                      (let loop ([acc '()])
                        (let ([curr (get-char port)])
                          (cond [(eof-object? curr)
                                 (reverse-list->u16vector acc)]
                                [(char-set-contains? cs:userinfo curr)
                                 (loop (kons (octetsr curr) acc))]
                                [(char=? curr #\%)
                                 (loop (append (consume-escapes port who) acc))]
                                [else
                                 (loop (append (reverse-escape-utf8-octets curr) acc))]))))]
                   [else
                    (assertion-violation who "not a string" str)]))

           (define (string->raw-host str who)
             (cond [(not str) #f]
                   [(not (string? str))
                    (assertion-violation who "not a string" str)]
                   [(string-null? str)
                    (u16vector)]
                   [else
                    (let ([on-rest
                           (lambda (port)
                             (let loop ([acc '()])
                               (let ([curr (get-char port)])
                                 (cond [(eof-object? curr)
                                        (reverse-list->u16vector acc)]
                                       [(char-set-contains? cs:regname curr)
                                        (loop (kons (octetsr curr) acc))]
                                       [(char=? curr #\%)
                                        (loop (append (consume-escapes port who) acc))]
                                       [else
                                        (loop (append (reverse-escape-utf8-octets curr) acc))]))))]
                          [ini
                           (string-ref str 0)])
                      (if (char=? ini #\[)
                          (let* ([port (open-string-input-port str)]
                                 [iplit (next port (consume-ip-literal port (eof-object) who))]
                                 [curr (get-char port)])
                            (if (eof-object? curr)
                                iplit
                                (error who"extrenuous char following IP literal"
                                       curr (last-port-position port))))
                          (on-rest (open-string-input-port str))))]))

           (define (string->raw-query str who)
             (cond [(not str) #f]
                   [(string? str)
                    (let ([port (open-string-input-port str)])
                      (let loop ([acc '()])
                        (let ([curr (get-char port)])
                          (cond [(eof-object? curr)
                                 (reverse-list->u16vector acc)]
                                [(or (char-set-contains? char-set:sub-delims curr)
                                     (char=? curr #\:)
                                     (char=? curr #\@)
                                     (char=? curr #\/)
                                     (char=? curr #\?))
                                 (loop (cons (char->integer curr) acc))]
                                [(char=? curr #\%)
                                 (loop (append (consume-escapes port who) acc))]
                                [(char-set-contains? cs:query curr)
                                 (loop (kons (octetsr curr) acc))]
                                [else
                                 (loop (append (reverse-escape-utf8-octets curr) acc))]))))]
                   [else
                    (assertion-violation who "not a string" str)]))

           (define (string->raw-fragment str who)
             (cond [(not str) #f]
                   [(string? str)
                    (let ([port (open-string-input-port str)])
                      (let loop ([acc '()])
                        (let ([curr (get-char port)])
                          (cond [(eof-object? curr)
                                 (reverse-list->u16vector acc)]
                                [(char-set-contains? cs:fragment curr)
                                 (loop (kons (octetsr curr) acc))]
                                [(or (char-set-contains? char-set:sub-delims curr)
                                     (char=? curr #\:)
                                     (char=? curr #\@)
                                     (char=? curr #\/)
                                     (char=? curr #\?))
                                 (loop (cons (char->integer curr) acc))]
                                [(char=? curr #\%)
                                 (loop (append (consume-escapes port who) acc))]
                                [else
                                 (loop (append (reverse-escape-utf8-octets curr) acc))]))))]
                   [else
                    (assertion-violation who "not a string" str)]))

           (define (get-reencoded path)
             (map (lambda (seg) (encode-string seg cs:^segment)) (path-segments path)))

           (define (filter-path path)
             (cond [(empty-path? path)            (empty-path)]
                   [(absolute-path? path)         (list->absolute-path (get-reencoded path) #f)]
                   [(rfc3987-path-noscheme? path) (list->relative-path (get-reencoded path) #t)]
                   [(and (relative-path? path)
                         (u16vector-empty? (car (path-raw-segments path))))
                    (error 'filter-path "relative path had empty initial segment" path)]
                   [(relative-path? path)
                    (list->relative-path (get-reencoded path) #f)]
                   [else
                    (assertion-violation 'filter-path "not a path object" path)]))

           ;;;
           ))])); syntax-case
