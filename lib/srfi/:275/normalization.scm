;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   We can rely on this working for both URIs and IRIs because in UTF-8,
   ASCII is always represented as the codepoint in question.
|#
(define (normalize-ascii-case! seq)
  (let ([size (u16vector-length seq)])
    (let loop ([k 0])
      (unless (fx=? k size)
        (let ([octet (u16vector-ref seq k)])
          (when (fx<=? #x41 octet #x7A)
            (let ([down (char-downcase (integer->char octet))])
              (u16vector-set! seq k (char->integer down))))
          (loop (fx+ k 1)))))))

(define %normalize-case!
  (let ([normalize-component! (lambda (seq)
                                (when seq (normalize-ascii-case! seq)))])
    (lambda (res)
      (if (ident-raw-scheme res)
          (begin (normalize-component! (ident-raw-scheme res))
                 (normalize-component! (ident-raw-host res)))
          (normalize-component! (ident-raw-host res))))))

#|
   Escape (percent-encoding) normalization
|#
(define char-set:uri-host-clear (char-set-union char-set:sub-delims char-set:uri-unreserved))

#|
   Need to add test vectors for the following, and I'm not sure it's quite
   right. We proceed as follows:
   a) If any character is reserved, don't touch it.
   b) Then, if the character is in the allowed range, maybe convert.
|#
(define (uri-initial-reencode! vec k cd allowed-range)
  (if (shifted-percent-encoding? cd)
      (let* ([octet (unshift-percent-encoding cd)]
             [pst (integer->char octet)])
        (cond [(char-set-contains? char-set:reserved pst)
               (void)]
              [(char-set-contains? allowed-range pst)
               (u16vector-set! vec k octet)]
              [else
               (void)]))
      (let ([pst (integer->char cd)])
        (unless (char-set-contains? allowed-range pst)
          (u16vector-set! vec k (shift-percent-encoding cd))))))

(define (reinterpret-uri-octets! seq allowed-range)
  (let ([size (u16vector-length seq)])
    (let loop ([k 0])
      (unless (fx=? k size)
        (uri-initial-reencode! seq k (u16vector-ref seq k) allowed-range)
        (loop (fx+ k 1))))))

(define (%normalize-uri-escape! res)
  (define (normalize-component! seq allowed-range)
    (when seq (reinterpret-uri-octets! seq allowed-range)))
  (define (normalize-path! pth)
    (for-each
     (lambda (seg) (reinterpret-uri-octets! seg char-set:uri-segment))
     (path-raw-segments pth)))
  (normalize-component! (ident-raw-user res) char-set:uri-userinfo)
  (normalize-component! (ident-raw-host res) char-set:uri-host-clear)
  (normalize-path! (ident-path res))
  (normalize-component! (ident-raw-query res) char-set:uri-query)
  (normalize-component! (ident-raw-fragment res) char-set:uri-fragment))



(define iri-initial-reencode!
  (let* ([char-set:uri-disallowed; subset of U.S. ASCII chars disallowed in URIs
          (char-set-difference char-set:ascii char-set:uri)]
         [char-set:uri-reserved+disallowed
          (char-set-union (char-set #\%) char-set:reserved char-set:uri-disallowed)])
    (lambda (vec k cd)
      #| This procedure corresponds to step 2 of RFC 3987 section 3.2.
         (the steps after "... or any algorithm which produces the same result") |#
      (when (shifted-percent-encoding? cd)
        (let ([octet (unshift-percent-encoding cd)])
          (unless (char-set-contains? char-set:uri-reserved+disallowed
                                      (integer->char octet))
            (u16vector-set! vec k octet)))))))

(define (check-octet-sequence! seq)
  (let ([size (u16vector-length seq)])
    (let recur ([k 0] [buffer '()])
      (if (fx=? k size)
          (begin (raise-overlong buffer 'normalize-iri-escape! k)
                 (void))
          (let ([octet (u16vector-ref seq k)])
            (if (shifted-percent-encoding? octet)
                (if (null? buffer)
                    (recur (fx+ k 1) '())
                    (begin (raise-overlong buffer 'normalize-iri-escape! k)
                           (recur (fx+ k 1) '())))
                (recur (fx+ k 1) (cons octet buffer))))))))

(define (iri-final-reencode buffer cs:allowed-range)
  (let ([interpr (reverse-u8-list->string buffer)])
    (string-fold
     (lambda (char prev)
       (if (char-set-contains? cs:allowed-range char)
           (append (char->reverse-u8-list char) prev)
           (append (map shift-percent-encoding (char->reverse-u8-list char)) prev)))
     '()
     interpr)))

(define (final-octet-sequence seq cs:allowed-range)
  (let ([size (u16vector-length seq)])
    (let recur ([k 0] [buffer '()] [acc '()])
      (if (fx=? k size)
          (let ([acc (if (null? buffer)
                         acc
                         (append (iri-final-reencode buffer cs:allowed-range)
                                 acc))])
            (reverse-list->u16vector acc))
          (let ([octet (u16vector-ref seq k)])
            (if (shifted-percent-encoding? octet)
                (if (null? buffer)
                    (recur (fx+ k 1)
                           '() (cons octet acc))
                    (let ([reencoded
                           (iri-final-reencode buffer cs:allowed-range)])
                      (recur (fx+ k 1)
                             '() (cons octet (append reencoded acc)))))
                (recur (fx+ k 1)
                       (cons (u16vector-ref seq k) buffer)
                       acc)))))))

(define (reinterpret-iri-octets seq cs:allowed-range)
  (let ([size (u16vector-length seq)])
    (let loop ([k 0])
      (if (fx=? k size)
          (check-octet-sequence! seq)
          (begin (iri-initial-reencode! seq k (u16vector-ref seq k))
                 (loop (fx+ k 1)))))
    (final-octet-sequence seq cs:allowed-range)))

(define %normalize-iri-escape!
  (let ([char-set:iri-host-clear
         (char-set-union char-set:uri-host-clear char-set:iri-unreserved)])
    (lambda (res)
      (define (normalize-component! getter setter! allowed-range)
        (let ([seq (getter res)])
          (when seq
            (setter! res (reinterpret-iri-octets seq allowed-range)))))
      (define (normalize-path!)
        (let ([path (ident-path res)])
          (set-path-raw-segments!
           path
           (map (lambda (seg)
                  (reinterpret-iri-octets seg char-set:iri-segment))
                (path-raw-segments path)))))
      (normalize-component! ident-raw-user set-ident-raw-user! char-set:iri-userinfo)
      (normalize-component! ident-raw-host set-ident-raw-host! char-set:iri-host-clear)
      (normalize-path!)
      (normalize-component! ident-raw-query set-ident-raw-query! char-set:iri-query)
    (normalize-component! ident-raw-fragment set-ident-raw-fragment! char-set:iri-fragment))))

(define (%normalize-path-segments! res)
  (let ([new-path (remove-dot-segments (ident-path res))])
    (cond [(path-settable? res new-path)
           #| Authority component is defined, and we have the expected
              `path-abempty' path structure; or authority component is
              undefined, and we have the expected relative path. |#
           (set-ident-path! res new-path)]
          [(absolute-path? new-path)
           #| We have a path which would be mistaken for `//', but we
              can't extract a non-absolute path in this case. The meaning
              can be preserved by adding ./ after the initial slash. |#
           (let ([prefixed-segments
                  (append `(,(u16vector #x2E) ,(u16vector))
                          (path-raw-segments new-path))])
             (set-ident-path! res (make-raw-relative-path prefixed-segments)))]
          [else
           (error '%normalize-path-segments!
                  "internal error eliciting path candidate: host unexpectedly set"
                  new-path (iri-host res) res)])))

#|
   Conversion and equivalence
|#
(define (uri->iri res)
  (if (uri? res)
      (let ([upgraded-structure (copy-ident make-raw-iri res)])
        (normalize-iri! upgraded-structure)
        upgraded-structure)
      (assertion-violation 'uri->iri "not an URI" res)))

(define (iri->uri res)
  (if (iri? res)
      (let ([downgraded-structure (copy-ident make-raw-uri res)])
        (normalize-uri! downgraded-structure)
        downgraded-structure)
      (assertion-violation 'iri->uri "not an IRI" res)))

#|
   First, make no assumptions about the scheme in the reference, when it is
   identical to that of the base.

   The way the algorithm works is to proceed in checking all the way down
   to the path:
   1. If the scheme is defined for the reference IRI, use it verbatim.
   2. If the authority is defined for the reference IRI, use the base
      scheme + rest of the reference
   3. If reference's path is empty, then target path is base, then query
      is either the reference (if defined) or the base's.
   4. If reference's path has leading slash, use it. Otherwise, merge the
      paths. The query is the reference's.

   In all cases, the fragment is that of the reference's.

   This is necessarily in-place since we're transforming a relative
   reference into a non-relative resource identifier, calling `set!'
   or similar would be quite unexpected.
|#
(define (%resolve-reference base ref copy)
  (if (ident-raw-scheme ref)
      (let ([tgt (copy #f ref)])
        (%normalize-path-segments! tgt)
        tgt)
      (let ([tgt (copy #f ref)])
        (cond [(ident-has-authority? tgt)
               (set-ident-raw-scheme! tgt (copy-raw-component (ident-raw-scheme base)))
               (%normalize-path-segments! tgt)
               tgt]
              [else
               (let ([base-path (ident-path base)]
                     [base-query (ident-raw-query base)]
                     [tgt-path (ident-path tgt)]
                     [tgt-query (ident-raw-query tgt)])
                 (set-ident-raw-scheme! tgt (copy-raw-component (ident-raw-scheme base)))
                 (set-ident-raw-host! tgt (copy-raw-component (ident-raw-host base)))
                 (set-ident-raw-user! tgt (copy-raw-component (ident-raw-user base)))
                 (set-ident-port! tgt (ident-port base))
                 (cond [(and (empty-path? tgt-path) (not tgt-query))
                        (set-ident-path! tgt (copy-path base-path))
                        (set-ident-raw-query! tgt (copy-raw-component base-query))]
                       [(empty-path? tgt-path)
                        (set-ident-path! tgt (copy-path base-path))]
                       [(not (absolute-path? tgt-path))
                        ;; Set it to the merged path, then normalize that merged path:
                        (let ([concatenated
                               (merge-paths (ident-path base)
                                            (ident-path tgt)
                                            (ident-has-authority? base))])
                          (set-ident-path! tgt concatenated)
                          (%normalize-path-segments! tgt))]
                       [(absolute-path? tgt-path)
                        (%normalize-path-segments! tgt)])
                 tgt)]))))

(define (resolve-iri base ref)
  (cond [(not (non-relative-iri? base))
         ;; https://www.rfc-editor.org/info/rfc3986/#section-5.1
         (error 'resolve-iri "base is not a non-relative IRI" base)]
        [(not (iri? ref))
         (error 'resolve-iri "reference is not an IRI or relative reference" ref)]
        [else
         (%resolve-reference base ref copy-iri)]))

(define (resolve-uri base ref)
  (cond [(not (non-relative-uri? base))
         ;; https://www.rfc-editor.org/info/rfc3986/#section-5.1
         (error 'resolve-uri "base is not a non-relative URI" base)]
        [(not (uri? ref))
         (error 'resolve-uri "reference is not an URI or relative reference" ref)]
        [else
         (%resolve-reference base ref copy-uri)]))

#|
   Elicit a relative reference between two URIs or IRIs.
   This corresponds to the Chicken uri-generic procedure `relative-from'
|#
(define (authority-equal? a b)
  (and (raw-component-equal? (ident-raw-user a) (ident-raw-user b))
       (raw-component-equal? (ident-raw-host a) (ident-raw-host b))
       (eq? (ident-port a) (ident-port b))))

(define (finalise-extracted-path u h p old-path copy-path)
  (cond [(and (not u) (not h) (not p)
              (or (rfc3987-path-absolute? old-path)
                  (rfc3987-path-noscheme? old-path)
                  (empty-path? old-path)))
         (copy-path old-path)]
        [(and (not u) (not h) (not p)
              (rfc3987-path-rootless? old-path))
         (make-raw-relative-path
          (append `(,(current-wd)) (path-raw-segments old-path)))]
        [else
         (copy-path old-path)]))

(define (%relativize base ident who maker copy)
  (cond [(not (u16vector= (ident-raw-scheme ident)
                          (ident-raw-scheme base)))
         (copy #f ident)]
        [(not (authority-equal? ident base))
         (let ([next-path (finalise-extracted-path
                           (ident-raw-user ident) (ident-raw-host ident) (ident-port ident)
                           (ident-path ident)
                           copy-path)])
           (maker #f
                  (copy-raw-component (ident-raw-user ident))
                  (copy-raw-component (ident-raw-host ident) )
                  (ident-port ident)
                  next-path
                  (copy-raw-component (ident-raw-query ident))
                  (copy-raw-component (ident-raw-fragment ident))))]
        [(empty-path? (ident-path ident))
         (let ([next-path (finalise-extracted-path
                           (ident-raw-user ident) (ident-raw-host ident) (ident-port ident)
                           (ident-path ident)
                           copy-path)])
           (maker #f
                  (copy-raw-component (ident-raw-user ident))
                  (copy-raw-component (ident-raw-host ident) )
                  (ident-port ident)
                  next-path
                  (copy-raw-component (ident-raw-query ident))
                  (copy-raw-component (ident-raw-fragment ident))))]
        [(not (path=? (ident-path ident)
                      (ident-path base)))
         (let ([next-path (finalise-extracted-path
                           #f #f #f
                           (relativize-path (remove-dot-segments (ident-path base))
                                            (remove-dot-segments (ident-path ident))
                                            base ident who)
                           (lambda (x) x))])
           (maker #f
                  #f #f #f
                  next-path
                  (copy-raw-component (ident-raw-query ident))
                  (copy-raw-component (ident-raw-fragment ident))))]
        [(not (raw-component-equal? (ident-raw-query ident)
                                    (ident-raw-query base)))
         (maker #f
                #f #f #f
                (empty-path)
                (copy-raw-component (ident-raw-query ident))
                (copy-raw-component (ident-raw-fragment ident)))]
        [(absolute-path? (ident-path ident))
         (let ([raw-segments (path-raw-segments (ident-path ident))])
           (if (null? raw-segments)
               (maker #f
                      #f #f #f
                      (empty-absolute-path)
                      #f
                      (copy-raw-component (ident-raw-fragment ident)))
               (let* ([final (last raw-segments)]
                      [next-path (if (u16vector-empty? final)
                                     (make-raw-relative-path `(,(current-wd)))
                                     (make-raw-relative-path `(,(u16vector-copy final))))])
                 ;; Is non-nil fragment here correct?
                 (maker #f
                        #f #f #f
                        next-path
                        #f
                        (copy-raw-component (ident-raw-fragment ident))))))]
        [else
         (error who "internal error: relative path case for non-base argument is not implemented" ident)]))

(define (relativize-iri base ident)
  (cond [(not (non-relative-iri? base))
         (assertion-violation 'relativize-iri "base is not a non-relative IRI" base)]
        [(not (non-relative-iri? ident))
         (assertion-violation 'relativize-iri "non-base is not a non-relative IRI" ident)]
        [else
         (%relativize base ident 'relativize-iri make-raw-iri copy-iri)]))

(define (relativize-uri base ident)
  (cond [(not (non-relative-uri? base))
         (assertion-violation 'relativize-uri "base is not a non-relative URI" base)]
        [(not (non-relative-uri? ident))
         (assertion-violation 'relativize-uri "non-base is not a non-relative URI" ident)]
        [else
         (%relativize base ident 'relativize-uri make-raw-uri copy-uri)]))

;; based on Chicken uri-generic rel-path-from
(define relativize-path
  (let ([shim-raw-segments
         (lambda (path); FIXME
           (if (null? (path-raw-segments path))
               (list (u16vector))
               (path-raw-segments path)))])
    (lambda (base-path path base-par par who)
      (cond [(not (rfc3987-path-abempty? base-path))
             (error who "normalized base path is not RFC 3987 abempty" base-path base-par)]
            [(not (rfc3987-path-abempty? path))
             (error who "normalized path is not RFC 3987 abempty" path par)]
            [(empty-path? base-path) (copy-path path)]
            [(empty-path? path)      (empty-path)]
            [else
             (let* ([raw-extracted
                     (relativize-path/segments (shim-raw-segments base-path)
                                               (shim-raw-segments path))])
               (if (empty-initial-segment? raw-extracted)
                   (make-raw-relative-path `(,(current-wd) . ,raw-extracted))
                   (make-raw-relative-path raw-extracted)))]))))

(define (dotted? segment)
  (or (parent-wd? segment) (current-wd? segment)))

;; based on Chicken uri-generic rel-path-from1
(define (relativize-path/segments base-segments segments)
  (let-values ([(base-final base-init) (car+cdr (reverse base-segments))]
               [(final init)           (car+cdr (reverse segments))])
    (let ([relative-segments
           (relative-segments-from (reverse base-init)
                                   (reverse init))])
      (cond [(null? relative-segments)
             (cond [(u16vector= final base-final)  '()]
                   [(u16vector-empty? final)       `(,(current-wd))]
                   [else                           `(,(u16vector-copy final))])]
            [(dotted? (last relative-segments))
             (if (u16vector-empty? final)
                 relative-segments
                 (append relative-segments (list final)))]
            [else
             (append relative-segments (list final))]))))

;; based on Chicken uri-generic rel-segs-from
(define (relative-segments-from base-init init)
  (cond [(and (null? base-init) (null? init))  '()]
        [(null? base-init) (diff-segments '() init)]
        [(null? init)      (diff-segments base-init '())]
        [else
         (let-values ([(sb1 rb1) (car+cdr base-init)]
                      [(sa1 ra1) (car+cdr init)])
           (if (u16vector= sb1 sa1)
	       (relative-segments-from rb1 ra1)
	       (diff-segments base-init init)))]))

;; based on Chicken uri-generic dif-segs-from
(define (diff-segments base-init init)
  (if (null? base-init)
      init
      (diff-segments (cdr base-init)
                     (cons (parent-wd) init))))

#|
   RFC 3986: Universal resource identifiers (IRIs)
|#
(define (normalize-uri-escape! ident)
  (if (uri? ident)
      (%normalize-uri-escape! ident)
      (assertion-violation 'normalize-uri-escape! "not an URI or relative reference" ident)))

(define (normalize-uri-escape ident)
  (let ([tgt (copy-uri 'normalize-uri-escape ident)])
    (%normalize-uri-escape! ident)
    ident))

(define (normalize-uri-case! ident)
  (if (uri? ident)
      (%normalize-case! ident)
      (assertion-violation 'normalize-uri-case! "not an URI or relative reference" ident)))

(define (normalize-uri-case ident)
  (let ([tgt (copy-uri 'normalize-uri-case ident)])
    (%normalize-case! tgt)
    tgt))

(define (normalize-uri-path! ident)
  (cond [(non-relative-uri? ident) (%normalize-path-segments! ident)]
        [(relative-uri? ident)     (void)]
        [else (assertion-violation 'normalize-uri-path! "not an URI or relative reference" ident)]))

(define (normalize-uri-path ident)
  (cond [(non-relative-uri? ident)
         (let ([tgt (copy-uri #f ident)])
           (%normalize-path-segments! tgt)
           tgt)]
        [(relative-uri? ident) ident]
        [else (assertion-violation 'normalize-uri-path "not an URI or relative reference" ident)]))

(define (normalize-uri! ident)
  (cond [(non-relative-uri? ident)
         (%normalize-uri-escape! ident)
         (%normalize-case! ident)
         (%normalize-path-segments! ident)]
        [(relative-uri? ident)
         (%normalize-uri-escape! ident)
         (%normalize-case! ident)]
        [else
         (assertion-violation 'normalize-uri! "not an URI or relative reference" ident)]))

(define (normalize-uri ident)
  (let ([tgt (copy-uri 'normalize-uri ident)])
    (%normalize-uri-escape! tgt)
    (%normalize-case! tgt)
    (%normalize-path-segments! tgt)
    tgt))

#|
   RFC 3987: Internationalised identource identifiers (IRIs)
|#
(define (normalize-iri-escape! ident)
  (if (iri? ident)
      (%normalize-iri-escape! ident)
      (assertion-violation 'normalize-iri-escape! "not an IRI or relative reference" ident)))

(define (normalize-iri-escape ident)
  (let ([tgt (copy-iri 'normalize-iri-escape ident)])
    (%normalize-iri-escape! tgt)
    tgt))

(define (normalize-iri-case! ident)
  (if (iri? ident)
      (%normalize-case! ident)
      (assertion-violation 'normalize-iri-case! "not an IRI or relative reference" ident)))

(define (normalize-iri-case ident)
  (let ([tgt (copy-iri 'normalize-iri-case ident)])
    (%normalize-case! tgt)
    tgt))

(define (normalize-iri-path! ident)
  (cond [(non-relative-iri? ident) (%normalize-path-segments! ident)]
        [(relative-iri? ident)     (void)]
        [else (assertion-violation 'normalize-iri-path! "not an IRI or relative reference" ident)]))

(define (normalize-iri-path ident)
  (cond [(non-relative-iri? ident)
         (let ([tgt (copy-iri #f ident)])
           (%normalize-path-segments! tgt)
           tgt)]
        [(relative-iri? ident) ident]
        [else (assertion-violation 'normalize-iri-path "not an IRI or relative reference" ident)]))

(define (normalize-iri! ident)
  (cond [(non-relative-iri? ident)
         (%normalize-iri-escape! ident)
         (%normalize-case! ident)
         (%normalize-path-segments! ident)]
        [(relative-iri? ident)
         (%normalize-iri-escape! ident)
         (%normalize-case! ident)]
        [else
         (assertion-violation 'normalize-iri! "not an IRI or relative reference" ident)]))

(define (normalize-iri ident)
  (let ([tgt (copy-iri 'normalize-iri ident)])
    (%normalize-iri-escape! tgt)
    (%normalize-case! tgt)
    (%normalize-path-segments! tgt)
    tgt))
