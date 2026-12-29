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
  (import (only (chezscheme) import include record-writer format void open-output-string get-output-string)
          (except (rnrs (6)) utf8->string)
          (rnrs mutable-pairs (6))
          (srfi :0)
          (only (rename (srfi :1)
                        (take list-take))
                list= list-take car+cdr last)
          (srfi :14)
          (only (srfi :13)
                string-fold string-fold-right
                string-null?
                reverse-list->string
                string-join
                string-any string-every)
          (srfi :160 u16))
  ;;;
  (cond-expand
   [(srfi :281)
    (import (srfi :281))]
   [else
    (include ":275/srfi-281-shim.scm")])

  (define (list-set! lst k x)
    (let loop ([pool lst] [j 0])
      (cond [(null? pool) (assertion-violation 'list-set! "not a valid index" k lst)]
            [(fx=? j k)   (set-car! pool x)]
            [else         (loop (cdr pool) (fx+ j 1))])))

  (include ":275/char-sets.scm")

  (include ":275/internal-utils.scm")

  (include ":275/path-internals.scm")
  (include ":275/path-construction.scm")
  (include ":275/path-conversion.scm")

  (include ":275/resource-internals.scm")
  (include ":275/resource-define.scm")

  (define-resource-identifier rfc3986 uri char->integer cons)
  (define-resource-identifier rfc3987 iri char->reverse-u8-list append)

  (include ":275/normalization.scm")

  (record-writer (record-type-descriptor $uri)
    (lambda (rec port _)
      (display (format "#<uri ~a>" (uri->string rec)) port)))

  (record-writer (record-type-descriptor $iri)
    (lambda (rec port _)
      (display (format "#<iri ~a>" (iri->string rec)) port)))

  ;;;
  ); library
