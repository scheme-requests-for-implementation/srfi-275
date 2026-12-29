;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

(define (insert-somewhere str ins)
  (if (string-null? str)
      ins
      (let ([pos (fx+ 1 (random (string-length str)))])
        (string-append (string-take str pos)
                       ins
                       (string-drop str pos)))))

(define (if-exists field prefix suffix)
  (if field
      (string-append prefix field suffix)
      ""))

(define (flat-auth-string user host port)
  (if (and (not user) (not host) (not port))
      ""
      (let ([port (if (integer? port) (number->string port) port)])
        (string-append "//" (if-exists user "" "@")
                            (if-exists host "" "")
                            (if-exists port ":" "")))))

(define (flat-string scheme user host port path query fragment)
  (let ([flat-path (if (path? path) (path->string path) path)])
    (string-append (if-exists scheme   "" ":")
                   (flat-auth-string user host port)
                   flat-path
                   (if-exists query "?" "")
                   (if-exists fragment "#" ""))))

#|
   Miscellaneous generators
|#

(define (cset-generator cset)
  (let ([cs (char-set->string cset)])
    (make-random-char-generator cs)))

(define char-set:alpha (char-set-intersection char-set:ascii char-set:letter))

(define letters (char-set->string char-set:letter))

(define (make-octets-generator gen-n)
  (let* ([gen-n (gremove fxzero? gen-n)]
         [gen-str (make-random-string-generator (gen-n) letters)])
    (gmap (lambda (str)
            (let* ([octets/bv (string->utf8 str)]
                   [octets (bytevector->u8-list octets/bv)]
                   [shifted (map percent-encoding->string octets)])
              (string-concatenate shifted)))
          gen-str)))

(define (make-flat-generator gen-char gen-n incl-escapes?)
  (if (not incl-escapes?)
      (lambda ()
        (let ([n (gen-n)])
          (do ([k 0 (fx+ k 1)]
               [acc '() (cons (string (gen-char)) acc)])
              ((fx=? k n)
               (string-concatenate-reverse acc)))))
      (let ([gen (gsampling gen-char (make-octets-generator gen-n))])
        (lambda ()
          (let ([n (gen-n)])
            (do ([k 0 (fx+ k 1)]
                 [acc '()
                      (let ([escs (gen)])
                        (cond [(char? escs)
                               (cons (string escs) acc)]
                              [(string-null? escs)
                               (cons (string (gen-char)) escs)]
                              [else
                               (cons escs acc)]))])
                ((fx=? k n)
                 (string-concatenate-reverse acc))))))))

(define (include-nil allow-nil? . generators)
  (if allow-nil?
      (apply gsampling (circular-generator #f) generators)
      (apply gsampling generators)))

#|
   Generators for correctly-formed components
|#

(define (make-scheme-generator gen-n)
  (let ([initgen (cset-generator char-set:alpha)]
        [restgen (cset-generator char-set:scheme)])
    (lambda ()
      (let* ([n (gen-n)]
             [n (if (fxzero? n) 1 n)])
        (do ([k 1 (fx+ k 1)]
             [acc `(,(initgen)) `(,(restgen) . ,acc)])
            ((fx=? k n) (reverse-list->string acc)))))))

(define (make-uri-user-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:uri-userinfo)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

(define (make-iri-user-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:iri-userinfo)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

(define (make-uri-reg-name-generator gen-n incl-escapes?)
  (let ([gen-char (cset-generator char-set:uri-reg-name)])
    (make-flat-generator gen-char gen-n incl-escapes?)))

(define (make-iri-reg-name-generator gen-n incl-escapes?)
  (let ([gen-char (cset-generator char-set:iri-reg-name)])
    (make-flat-generator gen-char gen-n incl-escapes?)))

(define (make-ipv4-generator)
  (let ([gen-octet (make-random-integer-generator 0 256)])
    (lambda ()
      (format "~a.~a.~a.~a" (gen-octet) (gen-octet) (gen-octet) (gen-octet)))))

(define (make-ipv6-segment-generator)
  (let ([gen (gmap list->string
                   (gdrop (list-generator-of (cset-generator char-set:hex-digit) 5)
                          1))])
    (lambda () (gen))))

(define (pre+post n-octets gen-segment)
  (let ([break-at (random n-octets)])
    (let-values ([(pre:: post::)
                  (partition (lambda (k) (fx<? k break-at))
                             (iota n-octets))])
      (values (map! (lambda _ (gen-segment)) pre::)
              (map! (lambda _ (gen-segment)) post::)))))

(define (make-ipv6-generator min-octets max-octets with-v4?)
  (let ([gen-segment (make-ipv6-segment-generator)]
        [gen-n (if (fx=? min-octets max-octets)
                   (lambda () max-octets)
                   (make-random-integer-generator min-octets max-octets))]
        [gen-ls32 (make-ipv4-generator)])
    (lambda ()
      (let ([n-octets (gen-n)])
        (cond [(fxzero? n-octets)
               "[::]"]
              [(fx=? n-octets 8)
               (string-append "[" (string-join (replicate 8 gen-segment) ":") "]")]
              [else
               #| Generate n octets, then split them at some point |#
               (let-values ([(pre:: post::) (pre+post n-octets gen-segment)])
                 (let ([pre:: (string-join pre:: ":")]
                       [post:: (cond [(and with-v4? (fx=? (length post::) 2))
                                      (gen-ls32)]
                                     [(and with-v4? (fx>? (length post::) 2))
                                      (string-append (string-join (list-tail post:: 2) ":")
                                                     ":"
                                                     (gen-ls32))]
                                     [else
                                      (string-join post:: ":")])])
                   (string-append "[" pre:: "::" post:: "]")))])))))

(define (make-ipvfuture-generator gen-n)
  (let* ([cs:addr-part (char-set-union char-set:uri-unreserved
                                       char-set:sub-delims
                                       (char-set #\:))]
         [gen-vsn (cset-generator char-set:hex-digit)]
         [gen-addr (make-flat-generator (cset-generator cs:addr-part) gen-n #f)])
    (lambda ()
      (format "[v~a.~a]" (gen-vsn) (gen-addr)))))

(define (make-uri-host-generator gen-len min-octets max-octets allow-nil? incl-ip-literals? incl-escapes?)
  (if (not incl-ip-literals?)
      (include-nil allow-nil? (make-uri-reg-name-generator gen-len incl-escapes?))
      (include-nil allow-nil? (make-ipv6-generator min-octets max-octets #t)
                              (make-ipvfuture-generator (gremove fxzero? gen-len)))))

(define (make-iri-host-generator gen-len min-octets max-octets allow-nil? incl-ip-literals? incl-escapes?)
  (if (not incl-ip-literals?)
      (include-nil allow-nil? (make-iri-reg-name-generator gen-len incl-escapes?))
      (include-nil allow-nil? (make-ipv6-generator min-octets max-octets #t)
                              (make-ipvfuture-generator (gremove fxzero? gen-len)))))

(define (make-port-generator allow-nil?)
  (include-nil allow-nil? (make-random-u32-generator)))

(define (make-uri-query-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:uri-query)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

(define (make-uri-fragment-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:uri-fragment)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

(define (make-iri-query-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:iri-query)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

(define (make-iri-fragment-generator gen-n allow-nil? incl-escapes?)
  (let ([gen-char (cset-generator char-set:iri-fragment)])
    (include-nil allow-nil? (make-flat-generator gen-char gen-n incl-escapes?))))

#|
   Generators for paths.

   path-abempty: leading slash or empty
   path-absolute: leading slash, non-empty initial segment
   path-rootless: non-leading slash
   path-noscheme: initial segment does not contain colon

   The generator of individual abempty segments is special cased as we aren't actually
   invoking the path conversion procedures, which never emit raw segments (#u16())
|#
(define (nonempty-segments-of base allow-nil?)
  (if allow-nil?
      base
      (gremove string-null? base)))

(define (make-segment-generator gen-char gen-seg-len allow-nil? incl-escapes? incl-dots?)
  (let ([base (make-flat-generator gen-char gen-seg-len incl-escapes?)])
    (if incl-dots?
        (nonempty-segments-of base allow-nil?)
        (nonempty-segments-of (gremove (lambda (seg) (member seg '("." ".."))) base)
                              allow-nil?))))

(define (make-abempty-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (let* ([gen-char (cset-generator cset)]
         [gen-segment (make-segment-generator gen-char gen-seg-len #t incl-escapes? incl-dots?)])
    (lambda ()
      (let ([res (replicate (gen-len) gen-segment)])
        (if (and (pair? res)
                 (string-null? (car res))
                 (null? (cdr res)))
            '()
            res)))))

(define (make-abempty-path-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap list->absolute-path
        (make-abempty-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-abempty-path-string-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap (lambda (lst) (string->absolute-path (string-append "/" (string-join lst "/"))))
        (make-abempty-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-absolute-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (let* ([gen-len (gremove fxzero? gen-len)]
         [gen-char (cset-generator cset)]
         [gen-segment0 (make-segment-generator gen-char gen-seg-len #f incl-escapes? incl-dots?)]
         [gen-segment (make-segment-generator gen-char gen-seg-len #t incl-escapes? incl-dots?)])
    (lambda ()
      (cons (gen-segment0)
            (replicate (fx- (gen-len) 1) gen-segment)))))

(define (make-absolute-path-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap list->absolute-path
        (make-absolute-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-absolute-path-string-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap (lambda (lst) (string->absolute-path (string-append "/" (string-join lst "/"))))
        (make-absolute-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (%make-relative-segments-generator gen-seg-len gen-len cset0 cset* incl-escapes? incl-dots?)
  (let* ([gen-len (gremove fxzero? gen-len)]
         [gen-char0 (cset-generator cset0)]
         [gen-char* (cset-generator cset*)]
         [gen-segment0 (make-segment-generator gen-char0 gen-seg-len #f incl-escapes? incl-dots?)]
         [gen-segment* (make-segment-generator gen-char* gen-seg-len #t incl-escapes? incl-dots?)])
    (lambda ()
      (cons (gen-segment0)
            (replicate (fx- (gen-len) 1) gen-segment*)))))

(define (make-rootless-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (%make-relative-segments-generator gen-seg-len gen-len cset cset incl-escapes? incl-dots?))

(define (make-rootless-path-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap list->relative-path
        (make-rootless-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-rootless-path-string-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap (lambda (lst) (string->relative-path (string-join lst "/")))
        (make-rootless-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-noscheme-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (%make-relative-segments-generator gen-seg-len gen-len (char-set-delete cset #\:) cset incl-escapes? incl-dots?))

(define (make-noscheme-path-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap list->relative-path
        (make-noscheme-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))

(define (make-noscheme-path-string-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)
  (gmap (lambda (lst) (string->relative-path (string-join lst "/")))
        (make-noscheme-segments-generator gen-seg-len gen-len cset incl-escapes? incl-dots?)))


(define (ensure-dotted-init/sg segments)
  (call-with-values (lambda () (list-init+last segments))
    (lambda (init last)
      `(,@(map (lambda (segment)
                 (if (fxzero? (random 2)) "." segment))
               init)
        ,last))))

(define (ensure-dotted-init segments)
  (call-with-values (lambda () (list-init+last segments))
    (lambda (init last)
      `(,@(map (lambda (segment)
                     (let ([throw (random 3)])
                       (cond [(fxzero? throw) "."]
                             [(fx=? throw 1) ".."]
                             [else        segment])))
                   init)
        ,last))))

(define (dotted? segment)
  (or (string=? segment ".") (string=? segment "..")))

(define (segment-maybe-to-nil segment)
  (cond [(dotted? segment)    segment]
        [(fxzero? (random 2)) ""]
        [else segment]))

(define (expected-with-nil? undotted some-nil)
  (for-all (lambda (seg1 seg2)
             (and (not (dotted? seg1))
                  (not (dotted? seg2))
                  (or (string=? seg1 seg2) (string-null? seg2))))
           (path-segments undotted)
           (path-segments some-nil)))
