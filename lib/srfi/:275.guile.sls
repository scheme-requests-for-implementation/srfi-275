;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs
(library (srfi :275)
  (export ;; URIs
          uri? non-relative-uri? relative-uri? rfc3986-absolute-uri?
          empty-uri
          uri-scheme set-uri-scheme! update-uri-scheme
          uri-user set-uri-user! update-uri-user
          uri-host set-uri-host! update-uri-host
          uri-port set-uri-port! update-uri-port
          uri-authority set-uri-authority! update-uri-authority
          uri-username+password
          uri-path set-uri-path! update-uri-path
          uri-query set-uri-query! update-uri-query
          uri-fragment set-uri-fragment! update-uri-fragment
          uri=?
          uri->string
          get-uri get-non-relative-uri get-rfc3986-absolute-uri
          string->uri string->non-relative-uri string->rfc3986-absolute-uri
          uri-path-segment-ref uri-path-segment-set! uri-path-segment-update
          ;; IRIs
          iri? non-relative-iri? relative-iri? rfc3987-absolute-iri?
          empty-iri
          iri-scheme set-iri-scheme! update-iri-scheme
          iri-user set-iri-user! update-iri-user
          iri-host set-iri-host! update-iri-host
          iri-port set-iri-port! update-iri-port
          iri-authority set-iri-authority! update-iri-authority
          iri-username+password
          iri-path set-iri-path! update-iri-path
          iri-query set-iri-query! update-iri-query
          iri-fragment set-iri-fragment! update-iri-fragment
          iri=?
          iri->string
          get-iri get-non-relative-iri get-rfc3987-absolute-iri
          string->iri string->non-relative-iri string->rfc3987-absolute-iri
          iri-path-segment-ref iri-path-segment-set! iri-path-segment-update
          ;; normalization
          normalize-iri-case normalize-iri-escape normalize-iri-path normalize-iri
          normalize-uri-case normalize-uri-escape normalize-uri-path normalize-uri
          resolve-iri resolve-uri
          relativize-iri relativize-uri
          uri->iri iri->uri
          ;; paths
          path? path-segments
          relative-path empty-path
          absolute-path empty-absolute-path
          path=? path-length
          path-ref path-update
          relative-path? absolute-path? empty-path?
          rfc3987-path-abempty? rfc3987-path-absolute?
          rfc3987-path-rootless? rfc3987-path-noscheme?
          path-string?
          path->string
          string->path
          string->absolute-path string->relative-path
          list->absolute-path list->relative-path
          remove-dot-segments merge-paths
          build-path
          char-set:path
          ;; character sets
          char-set:gen-delims char-set:sub-delims char-set:reserved
          char-set:uri
          char-set:uri-unreserved
          char-set:scheme
          char-set:uri-userinfo
          char-set:uri-reg-name
          char-set:uri-segment
          char-set:uri-query
          char-set:uri-fragment
          char-set:iri
          char-set:iri-unreserved char-set:iri-private char-set:ucschar
          char-set:iri-userinfo
          char-set:iri-reg-name
          char-set:iri-segment
          char-set:iri-query
          char-set:iri-fragment
          ;; utilities
          encode-string decode-string
          user-settable? host-settable? port-settable?
          path-settable?)
  (import (only (guile) include list-set! open-output-string get-output-string)
          (rnrs (6))
          (rnrs mutable-pairs (6))
          (only (rename (srfi srfi-1)
                        (take list-take))
                list= list-take car+cdr last)
          (srfi srfi-4)
          (srfi srfi-4 gnu)
          (srfi srfi-9 gnu)
          (srfi srfi-14)
          (only (srfi srfi-13)
                string-fold string-fold-right
                string-null?
                reverse-list->string
                string-join
                string-any string-every)
          (srfi srfi-28))

  (define (void) (cond [#f]))

  (define (reverse-list->u16vector xs)
    (let* ([width (length xs)]
           [slots (make-u16vector width)])
      (let loop ([k (fx- width 1)] [acc xs])
        (if (fxnegative? k)
            slots
            (begin (u16vector-set! slots k (car acc))
                   (loop (fx- k 1) (cdr acc)))))
      slots))

  (define (u16vector-empty? v)
    (fxzero? (u16vector-length v)))

  (define (u16vector-any pred? v)
    (or (u16vector-empty? v)
        (let ([end (u16vector-length v)])
          (let loop ([k 0])
            (if (fx=? k end)
                #f
                (or (pred? (u16vector-ref v k))
                    (loop (fx+ k 1))))))))

  (define (u16vector-index pred? v)
    (let ([end (u16vector-length v)])
      (let loop ([k 0])
        (cond [(fx=? k end)
               #f]
              [(pred? (u16vector-ref v k))
               k]
              [else
               (loop (fx+ k 1))]))))

  (define (u16vector= v1 v2)
    (let ([end (u16vector-length v1)])
      (and
       (fx=? end (u16vector-length v2))
       (or (fxzero? end)
           (let loop ([k 0])
             (cond [(fx=? k end)
                    #t]
                   [(fx=? (u16vector-ref v1 k)
                          (u16vector-ref v2 k))
                    (loop (fx+ k 1))]
                   [else
                    #f]))))))

  (define (u16vector-take v k)
    (u16vector-copy v 0 k))

  (define (u16vector-drop v k)
    (u16vector-copy v k (u16vector-length v)))

  (include ":275/char-sets.scm")

  (include ":275/srfi-281-shim.scm")
  (include ":275/internal-utils.scm")

  (include ":275/path-internals.scm")
  (include ":275/path-construction.scm")
  (include ":275/path-conversion.scm")

  (include ":275/resource-internals.scm")
  (include ":275/resource-define.scm")

  (define-resource-identifier rfc3986 uri char->integer cons)
  (define-resource-identifier rfc3987 iri char->reverse-u8-list append)

  (include ":275/normalization.scm")

  (set-record-type-printer! $uri
    (lambda (rec port)
      (display (format "#<uri ~a>" (uri->string rec)) port)))

  (set-record-type-printer! $iri
    (lambda (rec port)
      (display (format "#<iri ~a>" (iri->string rec)) port)))

  ;;;
  ); library
