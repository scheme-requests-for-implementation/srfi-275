;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs
(library (srfi :275 iri)
  (export ;; polymorphic procedures
          iri? non-relative-iri? relative-iri?
          iri=? empty-iri rfc3987-absolute-iri?
          ;; conversion and serialisation
          iri->string
          get-iri get-non-relative-iri get-rfc3987-absolute-iri
          string->iri string->non-relative-iri string->rfc3987-absolute-iri
          ;; polymorphic accessors
          iri-scheme update-iri-scheme
          iri-user update-iri-user iri-username+password
          iri-host update-iri-host
          iri-port update-iri-port
          iri-path update-iri-path
          iri-query update-iri-query
          iri-fragment update-iri-fragment
          iri-authority update-iri-authority
          ;; character sets
          char-set:iri-unreserved char-set:iri-private char-set:ucschar
          char-set:gen-delims char-set:sub-delims char-set:reserved
          char-set:iri
          char-set:scheme
          char-set:iri-userinfo
          char-set:iri-reg-name
          char-set:iri-segment
          char-set:iri-query
          char-set:iri-fragment
          ;; paths
          iri-path-segment-ref iri-path-segment-update)
  (import (srfi :275)))
