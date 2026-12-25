;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs
(library (srfi :275 uri)
  (export ;; polymorphic procedures
          uri? non-relative-uri? relative-uri?
          uri=? empty-uri rfc3986-absolute-uri?
          ;; conversion and serialisation
          uri->string
          get-uri get-non-relative-uri get-rfc3986-absolute-uri
          string->uri string->non-relative-uri string->rfc3986-absolute-uri
          ;; polymorphic accessors
          uri-scheme update-uri-scheme
          uri-user update-uri-user uri-username+password
          uri-host update-uri-host
          uri-port update-uri-port
          uri-path update-uri-path
          uri-query update-uri-query
          uri-fragment update-uri-fragment
          uri-authority update-uri-authority
          ;; character sets
          char-set:uri-unreserved
          char-set:gen-delims char-set:sub-delims char-set:reserved
          char-set:uri
          char-set:scheme
          char-set:uri-userinfo
          char-set:uri-reg-name
          char-set:uri-segment
          char-set:uri-query
          char-set:uri-fragment
          ;; paths
          uri-path-segment-ref uri-path-segment-update)
  (import (srfi :275)))
