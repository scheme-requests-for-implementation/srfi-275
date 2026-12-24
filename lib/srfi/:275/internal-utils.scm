;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define (char->u8-list ch)
  (bytevector->u8-list (string->utf8 (string ch))))

(define (char->reverse-u8-list ch)
  (bytevector->reverse-u8-list (string->utf8 (string ch))))

(define (u8-list->char u8l)
  (string-ref (u8-list->string u8l) 1))

#|
   list index setter
|#
(define (length=? lst len)
  (let loop ([k 0] [lst lst])
    (if (null? lst)
        (fx=? k len)
        (loop (fx+ k 1) (cdr lst)))))

(define (list-set! lst k x)
  (let loop ([pool lst] [j 0])
    (cond [(null? pool) (assertion-violation 'list-set! "not a valid index" k lst)]
          [(fx=? j k)   (set-car! pool x)]
          [else         (loop (cdr pool) (fx+ j 1))])))

(define (reverse+length lst)
  (let loop ([lst lst] [k 0] [acc '()])
    (if (null? lst)
        (values acc k)
        (loop (cdr lst) (fx+ k 1) (cons (car lst) acc)))))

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

;; FIXME: rebase on SRFI 281
(define (raise-overlong rlist who k)
  (guard (ex [(and (who-condition? ex)
                   (irritants-condition? ex)
                   (eq? (condition-who ex) 'bytevector->string))
              (let ([irritant (and (not (null? (condition-irritants ex)))
                                   (car (condition-irritants ex)))])
                (error who
                       "invalid UTF-8 encoding sequence of percent-encodings"
                       irritant k))]
             [else
              (error 'raise-overlong "internal error during conversion of sequence" k)])
    (let ([bv (reverse-u8-list->bytevector rlist)]
          [tx (make-transcoder (utf-8-codec)
                               (eol-style lf)
                               (error-handling-mode raise))])
      (bytevector->string bv tx))))

(define (bytevector->reverse-u8-list bv)
    (let loop ([k 0] [acc '()])
      (if (fx=? k (bytevector-length bv))
          acc
          (loop (fx+ k 1) (cons (bytevector-u8-ref bv k) acc)))))

(define (reverse-u8-list->bytevector rlist)
  (let* ([width (length rlist)]
         [slots (make-bytevector width)])
    (let loop ([in rlist] [k (fx- width 1)])
      (if (fxnegative? k)
          slots
          (begin (bytevector-u8-set! slots k (car in))
                 (loop (cdr in) (fx- k 1)))))))

(define (reverse-string->list str)
  (let ([width (string-length str)])
    (let loop ([k 0] [acc '()])
      (if (fx=? k width)
          acc
          (loop (fx+ k 1) (cons (string-ref str k) acc))))))

(define (u8-list->string lst)
  (utf8->string (u8-list->bytevector lst)))

(define (reverse-u8-list->string lst)
  (utf8->string (reverse-u8-list->bytevector lst)))

#|
   Serialisations of mixed character / percent-encoded parts
|#
(define (unshifted-percent-encoding? x)
  (and (fixnum? x)
       (fx<=? x 255)))

(define (shifted-percent-encoding? x)
  (and (fixnum? x)
       (fx<=? 256 x 511)))

(define (shift-percent-encoding %enc) (fx+ %enc 256))

(define (unshift-percent-encoding %enc) (fx- %enc 256))

(define (hex-digit n)
  (if (fx<? n 10) (fx+ 48 n) (fx+ 55 n)))

(define (percent-encoding->u8-list %enc)
  (call-with-values (lambda () (fxdiv-and-mod %enc 16))
    (lambda (char0 char1)
      (list #x25 (hex-digit char0) (hex-digit char1)))))

(define (percent-encoding->reverse-u8-list %enc)
  (call-with-values (lambda () (fxdiv-and-mod %enc 16))
    (lambda (char0 char1)
      (list (hex-digit char1) (hex-digit char0) #x25))))

(define (percent-encoding->string %enc)
  (u8-list->string (percent-encoding->u8-list %enc)))

(define (append-escape-chars ch acc)
  (let ([octets (char->reverse-u8-list ch)])
    (fold-right
     (lambda (octet prev)
       (append (percent-encoding->reverse-u8-list octet)
               prev))
     acc
     octets)))

(define (append-buffer escaped acc who k decode-these)
  (string-fold
   (lambda (curr prev)
     (if (char-set-contains? decode-these curr)
         (append (char->reverse-u8-list curr) prev)
         (append-escape-chars curr prev)))
   acc
   (raise-overlong escaped who k)))


#|
   The following has two code paths. If no set of characters we're allowed to
   decode are provided, then we avoid grouping percent encodings. This is more
   efficient as there's no conversion or string/list manipulation.

   The utility procedure above has similar behaviour, which helps with prototyping.
|#
(define decode-raw-component->string
  (case-lambda
   [(vec)
    (decode-raw-component->string vec 'decode-raw-component->string #f)]
   [(vec who)
    (decode-raw-component->string vec who #f)]
   [(vec who decode-these)
    (if decode-these
        (let loop ([k 0] [escaped '()] [acc '()])
          (if (fx=? k (u16vector-length vec))
              (if (null? escaped)
                  (reverse-u8-list->string acc)
                  (reverse-u8-list->string (append-buffer escaped acc who k decode-these)))
              (let ([codepoint (u16vector-ref vec k)])
                (cond
                 [(fx<? 255 codepoint 512)
                  (loop (fx+ k 1)
                        (cons (unshift-percent-encoding codepoint) escaped)
                        acc)]
                 [(and (fx<? codepoint 256) (null? escaped))
                  (loop (fx+ k 1)
                        escaped
                        (cons codepoint acc))]
                 [(fx<? codepoint 256)
                  (loop (fx+ k 1)
                        '(); clear the buffer
                        (cons codepoint
                              (append-buffer escaped acc who k decode-these)))]
                 [else
                  (error who
                         "octet did not represent a character (0-255) or percent-encoding (256-511)"
                         codepoint k)]))))
        (let loop ([k 0] [acc '()])
          (if (fx=? k (u16vector-length vec))
              (reverse-u8-list->string acc)
              (let ([codepoint (u16vector-ref vec k)])
                (cond
                 [(fx<? 255 codepoint 512)
                  (let ([pct (percent-encoding->reverse-u8-list
                              (unshift-percent-encoding codepoint))])
                    (loop (fx+ k 1) (append pct acc)))]
                 [(fx<? codepoint 256)
                  (loop (fx+ k 1) (cons codepoint acc))]
                 [else
                  (error who
                         "octet ~a at position ~a did not represent a character (0-255) or percent-encoding (256-511)"
                         codepoint k)])))))]))

(define (escape-utf8-octets char)
  (map shift-percent-encoding (char->u8-list char)))

(define (reverse-escape-utf8-octets char)
  (map shift-percent-encoding (char->reverse-u8-list char)))

(define (encode-raw-component str escape-these)
  (list->u16vector
   (string-fold-right
    (lambda (curr prev)
      (cond [(char=? curr #\%)
             (cons* #x25 #x32 #x35 prev)]
            [(char-set-contains? escape-these curr)
             (append (escape-utf8-octets curr) prev)]
            [else
             (append (char->u8-list curr) prev)]))
    '() str)))

(define (string->raw-scheme str par who)
  (cond [(not (string? str))
         (assertion-violation who "not a string" str)]
        [(string-null? str)
         (error who "scheme was empty" str par)]
        [else
         (let ([ini (string-ref str 0)])
           (if (char-set-contains? char-set:alpha ini)
               (let loop ([k 1]
                          [acc `(,(char->integer ini))])
                 (if (fx=? k (string-length str))
                     (reverse-list->u16vector acc)
                     (let ([curr (string-ref str k)])
                       (if (char-set-contains? char-set:scheme curr)
                           (loop (fx+ k 1) (cons (char->integer curr) acc))
                           (error who "char cannot be contained within scheme" curr k par)))))
               (error who "char cannot be contained within scheme" ini 0 par)))]))

(define (split-raw-userinfo seq who)
  (if (not seq)
      (values #f #f)
      (let ([colon@ (u16vector-index (lambda (k) (fx=? k #x3A)) seq)])
        (if (not colon@)
            (values (decode-raw-component->string seq who #f) #f)
            (values (decode-raw-component->string (u16vector-take seq colon@) who #f)
                    (decode-raw-component->string (u16vector-drop seq (fx+ colon@ 1)) who #f))))))

(define encode-string
  (let ([default-esc (char-set-complement char-set:iri-unreserved)])
    (case-lambda
      [(str)
       (encode-string str default-esc)]
      [(str escape-these)
       (cond [(not (string? str))
              (assertion-violation 'encode-string "not a string" str)]
             [(not (char-set? escape-these))
              (assertion-violation 'encode-string "not a character set" escape-these)]
             [else
              (decode-raw-component->string (encode-raw-component str escape-these) 'encode-string #f)])])))

(define decode-string
  (case-lambda
    [(str)
     (decode-string str char-set:full)]
    [(str decode-these)
     (cond [(not (string? str))
            (assertion-violation 'decode-string "not a string" str)]
           [(not (char-set? decode-these))
            (assertion-violation 'decode-string "not a character set" decode-these)]
           [else
            (let ([port (open-string-input-port str)])
              (let loop ([acc '()])
                (let ([curr (get-char port)])
                  (cond [(eof-object? curr)
                         (decode-raw-component->string (reverse-list->u16vector acc)
                                                       'decode-string decode-these)]
                        [(char=? curr #\%)
                         (loop (append (consume-escapes port 'string->uri-raw-user)
                                       acc))]
                        [else
                         (loop (append (char->reverse-u8-list curr) acc))]))))])]))

#|
   port-manipulation procedures and syntax
|#
(define (increment-port-position! port incr)
  (let ([new-position
         (fx+ (port-position port) incr)])
    (set-port-position! port new-position)))

(define last-port-position
  (case-lambda
   [(port) (fx- (port-position port) 1)]
   [(port decr) (fx- (port-position port) decr)]))

(define-syntax next
  (syntax-rules ()
    [(_ port body ...)
     (begin
       (increment-port-position! port 1)
       body ...)]
    [(_ (port incr) body ...)
     (begin
       (increment-port-position! port incr)
       body ...)]))

(define-syntax with-eof
  (syntax-rules ()
    [(_ port stop-on body0 body* ...)
     (if (eof-object? stop-on)
         (begin
           body0 body* ...)
         (begin
           (set-port-position! port (last-port-position port))
           body0 body* ...))]))

(define (stop-here? stop-on char/eof)
  (eq? stop-on char/eof))

(define (raise-fragment port who)
  (error who "hash character indicated fragment" #\# (last-port-position port)))

#|
   Consume a percent encoding, or multiple.

   For this internal procedure, an additional procedure is required which
   checks whether a given sequence is valid. This is the mechanism by which
   overlong UTF-8 sequences are detected, _but_ this may be too strict, or
   unnecessary for non-UTF-8 encodings.

   FIXME: these procedures don't currently reliably raise the required octets
   given as part of the SRFI proposal. Probably just need to rebase this on
   SRFI 281 as suggested, rather than getting the car of the irritants.
|#
(define (consume-escapes port who)
  (let ([start (last-port-position port)])
    (let loop ([acc '()])
      (let* ([acc* (cons (consume-single-escape port who) acc)]
             [fwd (lookahead-char port)])
        (if (and (not (eof-object? fwd)) (char=? fwd #\%))
            (next port (loop acc*))
            (guard (ex [(and (who-condition? ex)
                             (irritants-condition? ex)
                             (eq? (condition-who ex) 'bytevector->string))
                        (let ([irritant
                               (and (not (null? (condition-irritants ex)))
                                    (car (condition-irritants ex)))])
                          (error who"invalid escape in string of escapes after position"
                                 irritant start))])
              (raise-overlong acc* who start)
              (map shift-percent-encoding acc*)))))))

(define (consume-single-escape port who)
  (let ([char0 (get-char port)])
    (if (and (not (eof-object? char0))
             (char-set-contains? char-set:hex-digit char0))
        (let ([char1 (get-char port)])
          (if (and (not (eof-object? char1))
                   (char-set-contains? char-set:hex-digit char1))
              (string->number (string char0 char1) 16)
              (error who "non-hexadecimal digit in percent-encoding"
                     char1 (last-port-position port 2))))
        (error who
               "non-hexadecimal digit in percent-encoding"
               char0 (last-port-position port)))))

#|
   IP addresses
|#
(define (dec-octet tally)
  (string->number (reverse-list->string tally)))

(define (valid-dec-octet? tally)
  (let ([octet (dec-octet tally)])
    (and octet
         (fx<=? octet 255))))

(define (consume-ipv4-address port acc stop-on who)
  (let loop ([octet 0] [k 0] [tally '()] [acc acc])
    (let ([fwd (lookahead-char port)])
      (cond [(and (char? fwd) (char-set-contains? char-set:numeric fwd))
             (if (fx<? k 3)
                 (next port
                       (loop octet (fx+ k 1)
                             (cons fwd tally) (cons (char->integer fwd) acc)))
                 (error who "digit elicited IPv4 address with greater than three digits"
                        fwd (last-port-position port)))]
            [(and (char? fwd) (char=? fwd #\.))
             (if (valid-dec-octet? tally)
                 (next port
                       (loop (fx+ octet 1) 0 '() (cons #x2E acc)))
                 (error who "last digit elicited IPv4 address octet greater than 255"
                        (car tally) (last-port-position port)))]
            [(and (fx=? octet 3) (valid-dec-octet? tally))
             acc]
            [(and (fx=? octet 3) (not (null? tally)))
             (error who"last digit elicited IPv4 address octet greater than 255"
                    (car tally) (last-port-position port))]
            [(stop-here? stop-on fwd)
             (error who"EOF object indicated premature end to IPv4 address"
                    fwd (last-port-position port))]
            [else
             (error who"char is not permissible within IPv4 address octet"
                    fwd (port-position port))]))))

(define (enough-octets? seen-::? octets n)
  (if seen-::?
      (fx<? octets n)
      (fx=? octets n)))

(define (consume-ipv6-address port acc stop-on who)
  (let loop ([octet 0]     ; IPv6 octets proper (up to four hex digits)
             [k 0]         ; number of digits within current octet
             [seen-::? #f] ; have we encountered the :: separator already?
             [acc acc])
    #;(display (format "Octet: ~s, k: ~s, seen-::? ~s, acc ~s\n"
                     octet k seen-::? acc))
    (if (fx>? octet 8)
        (error who "char elicited more than 8 IPv6 address octets" (car acc) (last-port-position port))
        (let ([curr (get-char port)])
          (cond [(stop-here? stop-on curr)
                 (error who "EOF object implied premature end to IPv6 address" curr (last-port-position port))]
                [(char=? curr #\])
                 (if (enough-octets? seen-::? octet 8)
                     (cons #x5D acc)
                     (error who "char elicited more than 8 IPv6 address octets" (car acc) (last-port-position port)))]
                [(char-set-contains? char-set:hex-digit curr)
                 (if (fx=? k 4)
                     (error who "more than four hexadecimal chars per segment" curr (last-port-position port))
                     (if (fxzero? octet)
                         (loop (fx+ octet 1) (fx+ k 1) seen-::? (cons (char->integer curr) acc))
                         (loop octet (fx+ k 1) seen-::? (cons (char->integer curr) acc))))]
                [(char=? curr #\:)
                 (if (or (fx>? k 0) (fxzero? octet))
                     (let ([fwd (lookahead-char port)])
                       (cond [(stop-here? stop-on fwd)
                              (error who "EOF object implied premature end to IPv6 address"
                                     fwd (last-port-position port))]
                             [(and seen-::? (char=? fwd #\:))
                              (error who "extrenuous ::" (last-port-position port))]
                             [(char=? fwd #\:)
                              (next port (loop octet 0 #t (cons* #x3A #x3A acc)))]
                             [(char-set-contains? char-set:hex-digit fwd)
                              (loop (fx+ octet 1) 0 seen-::? (cons #x3A acc))]
                             [(char-set-contains? char-set:hex-digit fwd)
                              (loop (fx+ octet 1) 0 seen-::? (cons #x3A acc))]
                             [else
                              (error who "char is not hexadecimal" fwd (last-port-position port))]))
                     (error who "expected at least one character per segment"))]
                [(char=? curr #\.)
                 (cond [(and (enough-octets? seen-::? octet 7)
                             (fx<=? 1 k 3))
                        (set-port-position! port (fx- (port-position port) (fx+ 1 k)))
                        (let* ([acc (consume-ipv4-address port (list-tail acc k) stop-on who)]
                               [curr2 (get-char port)])
                          ;; let* here is needed!
                          (if (and (not (stop-here? stop-on curr2))
                                   (char=? curr2 #\]))
                              (cons #x5D acc)
                              (error who "expected closing bracket `]'" curr2 (last-port-position port))))]
                       [else
                        (error who"char is not valid within first six IPv6 segments"
                               #\. (last-port-position port))])]
                [else
                 (error who "char is not hexadecimal" curr (last-port-position port))])))))

(define (format-ipvfuture str seen-vsn?)
  (if seen-vsn?
      (format str "version")
      (format str "address")))

(define (consume-ipvfuture-address port acc stop-on who)
  (define (loop-rest k acc)
    (let ([curr (get-char port)])
      (cond [(stop-here? stop-on curr)
             (error who "EOF object implied premature end to IPvFuture address" stop-on (last-port-position port))]
            [(char=? curr #\])
             (if (fxzero? k)
                 (error who "char indicated empty IPvFuture address portion" #\. (last-port-position port))
                 (cons #x5D acc))]
            [(char-set-contains? char-set:ipvfuture curr)
             (loop-rest (fx+ k 1) (cons (char->integer curr) acc))]
            [else
             (error who "char is not permissible within IPvFuture address portion" curr (last-port-position port))])))
  (let loop-vsn ([k 0] [acc acc])
    (let ([curr (get-char port)])
      (cond [(or (stop-here? stop-on curr)
                 (char=? curr #\]))
             (error who "EOF object implied premature end to IPvFuture address" stop-on (last-port-position port))]
            [(char=? curr #\.)
             (if (fxzero? k)
                 (error who "char indicated empty IPvFuture version portion" #\. (last-port-position port))
                 (loop-rest 0 (cons #x2E acc)))]
            [(char-set-contains? char-set:hex-digit curr)
             (loop-vsn (fx+ k 1) (cons (char->integer curr) acc))]
            [else
             (error who "char is not permissible within IPvFuture version portion" curr (last-port-position port))]))))

(define (consume-ip-literal port stop-on who)
  (let ([fwd (lookahead-char port)])
    (cond [(stop-here? stop-on fwd)
           (error who "EOF object indicated premature end" stop-on (port-position port))]
          [(char=? fwd #\])
           (error who "closing bracket implied empty IP literal" #\] (port-position port))]
          [(char=? fwd #\v)
           (next port
                 (reverse-list->u16vector (consume-ipvfuture-address port '(#x76 #x5B) stop-on who)))]
          [(or (char=? fwd #\:)
               (char-set-contains? char-set:hex-digit fwd))
           (reverse-list->u16vector (consume-ipv6-address port '(#x5B) stop-on who))]
          [else
           (error who "char cannot be contained within IP literal" fwd (port-position port))])))
