;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   Internal record type to share raw fields between URIs and IRIs
|#
(define-record-type (ident raw-ident ident?)
  (fields (mutable scheme    ident-raw-scheme    set-ident-raw-scheme!)
          (mutable user      ident-raw-user      set-ident-raw-user!)
          (mutable host      ident-raw-host      set-ident-raw-host!)
          (mutable port      ident-port          set-ident-port!)
          (mutable path      ident-path          set-ident-path!)
          (mutable query     ident-raw-query     set-ident-raw-query!)
          (mutable fragment  ident-raw-fragment  set-ident-raw-fragment!))
  (opaque #t))

(define (copy-raw-component seq)
  (and seq (u16vector-copy seq)))

(define (raw-component-equal? A B)
  (if (and (u16vector? A) (u16vector? B))
      (u16vector= A B)
      (eq? A B)))

(define (ident-has-authority? res)
  (or (ident-raw-host res) (ident-port res) (ident-raw-user res)))

(define (ident=? A B)
  (cond [(not (ident? A))
         (assertion-violation 'ident=? "not a resource identifier" A)]
        [(not (ident? B))
         (assertion-violation 'ident=? "not a resource identifier" B)]
        [else
         (and (raw-component-equal? (ident-raw-scheme A) (ident-raw-scheme B))
              (raw-component-equal? (ident-raw-user A) (ident-raw-user B))
              (raw-component-equal? (ident-raw-host A) (ident-raw-host B))
              (equal? (ident-port A) (ident-port B))
              (path=? (ident-path A) (ident-path B))
              (raw-component-equal? (ident-raw-query A) (ident-raw-query B))
              (raw-component-equal? (ident-raw-fragment A) (ident-raw-fragment B)))]))

(define (user-sets-authority? ident u)
  (or u (ident-raw-host ident) (ident-port ident)))

(define (host-sets-authority? ident h)
  (or h (ident-raw-user ident) (ident-port ident)))

(define (port-sets-authority? ident p)
  (or p (ident-raw-user ident) (ident-raw-host ident)))

(define (authority-settable? ident new auth-is-set?)
  (if (auth-is-set? ident new)
      (rfc3987-path-abempty? (ident-path ident))
      (if (ident-raw-scheme ident)
          ;; hier-part
          (or (rfc3987-path-absolute? (ident-path ident))
              (rfc3987-path-rootless? (ident-path ident))
              (empty-path? (ident-path ident)))
          ;; relative-part
          (or (rfc3987-path-absolute? (ident-path ident))
              (rfc3987-path-noscheme? (ident-path ident))
              (empty-path? (ident-path ident))))))

(define (user-settable? ident p)
  (if (ident? ident)
      (authority-settable? ident p user-sets-authority?)
      (assertion-violation 'user-settable? "not an URI or IRI" ident)))

(define (host-settable? ident p)
  (if (ident? ident)
      (authority-settable? ident p host-sets-authority?)
      (assertion-violation 'host-settable? "not an URI or IRI" ident)))

(define (port-settable? ident p)
  (if (ident? ident)
      (authority-settable? ident p port-sets-authority?)
      (assertion-violation 'port-settable? "not an URI or IRI" ident)))

(define (path-settable? ident path)
  (if (ident? ident)
      (if (ident-has-authority? ident)
          (rfc3987-path-abempty? path)
          (if (ident-raw-scheme ident)
              ;; hier-part
              (or (rfc3987-path-absolute? path)
                  (rfc3987-path-rootless? path)
                  (empty-path? path))
              ;; relative-part
              (or (rfc3987-path-absolute? path)
                  (rfc3987-path-noscheme? path)
                  (empty-path? path))))
      (assertion-violation 'path-settable? "not an URI or IRI" ident)))

(define (copy-ident maker src)
  (maker (copy-raw-component (ident-raw-scheme src))
         (copy-raw-component (ident-raw-user src))
         (copy-raw-component (ident-raw-host src))
         (ident-port src)
         (copy-path (ident-path src))
         (copy-raw-component (ident-raw-query src))
         (copy-raw-component (ident-raw-fragment src))))
