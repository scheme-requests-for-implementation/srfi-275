;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs

#|
   Miscellaneous character ranges

   `char-set:hex-digit' is already defined in SRFI 14
|#
(define char-set:alpha (char-set-intersection char-set:letter char-set:ascii))
(define char-set:numeric (char-set-intersection char-set:digit char-set:ascii))
(define char-set:alphanumeric (char-set-union char-set:alpha char-set:numeric))

(define char-set:uri-unreserved
  (char-set-union char-set:alpha char-set:numeric (char-set #\- #\. #\_ #\~)))

(define char-set:iri-illegal-controls
  #| Excludes LRM, RLM, LRE, RLE, LRO, RLO, and PDF,
     a.k.a. U+200E LEFT-TO-RIGHT MARK,
            U+200F RIGHT-TO-LEFT MARK,
            U+202A LEFT-TO-RIGHT EMBEDDING,
            U+202B RIGHT-TO-LEFT EMBEDDING,
            U+202C POP DIRECTIONAL FORMATTING,
            U+202D LEFT-TO-RIGHT OVERRIDE,
            U+202E RIGHT-TO-LEFT OVERRIDE;
     as these affect visual presentation but are *impossible* to input
  |#
  (char-set-union (char-set (integer->char #x200E)
                            (integer->char #x200F))
                  (ucs-range->char-set #x202A (fx+ #x202E 1))))

(define char-set:ucschar
  (char-set-union (ucs-range->char-set #xA0 (fx+ #xD7FF 1))
                  (ucs-range->char-set #xF900 (fx+ #xFDCF 1))
                  (ucs-range->char-set #xFDF0 (fx+ #xFFEF 1))
                  (ucs-range->char-set #x10000 (fx+ #x1FFFD 1))
                  (ucs-range->char-set #x20000 (fx+ #x2FFFD 1))
                  (ucs-range->char-set #x30000 (fx+ #x3FFFD 1))
                  (ucs-range->char-set #x40000 (fx+ #x4FFFD 1))
                  (ucs-range->char-set #x50000 (fx+ #x5FFFD 1))
                  (ucs-range->char-set #x60000 (fx+ #x6FFFD 1))
                  (ucs-range->char-set #x70000 (fx+ #x7FFFD 1))
                  (ucs-range->char-set #x80000 (fx+ #x8FFFD 1))
                  (ucs-range->char-set #x90000 (fx+ #x9FFFD 1))
                  (ucs-range->char-set #xA0000 (fx+ #xAFFFD 1))
                  (ucs-range->char-set #xB0000 (fx+ #xBFFFD 1))
                  (ucs-range->char-set #xC0000 (fx+ #xCFFFD 1))
                  (ucs-range->char-set #xD0000 (fx+ #xDFFFD 1))
                  (ucs-range->char-set #xE1000 (fx+ #xEFFFD 1))))

(define char-set:iri-unreserved
  (char-set-difference (char-set-union char-set:uri-unreserved char-set:ucschar)
                       char-set:iri-illegal-controls))

(define char-set:iri-private
  (char-set-union (ucs-range->char-set #xE000 (fx+ #xF8FF 1))
                  (ucs-range->char-set #xF0000 (fx+ #xFFFFD 1))
                  (ucs-range->char-set #x100000 (fx+ #x10FFFD 1))))

(define char-set:gen-delims (char-set #\: #\/ #\? #\# #\[ #\] #\@))
(define char-set:sub-delims (char-set #\! #\$ #\& #\' #\( #\) #\* #\+ #\, #\; #\=))
(define char-set:reserved (char-set-union char-set:gen-delims char-set:sub-delims))

(define char-set:uri (char-set-union char-set:reserved char-set:uri-unreserved))
(define char-set:iri (char-set-union char-set:reserved char-set:iri-unreserved char-set:iri-private))

(define char-set:uri-pchar-unescaped (char-set-union char-set:uri-unreserved char-set:sub-delims (char-set #\: #\@)))
(define char-set:iri-pchar-unescaped (char-set-union char-set:iri-unreserved char-set:sub-delims (char-set #\: #\@)))

;; The part after `vHHHH.' &c.
(define char-set:ipvfuture (char-set-union char-set:uri-unreserved char-set:sub-delims (char-set #\:)))

(define char-set:scheme (char-set-union char-set:alpha char-set:numeric (char-set #\+ #\- #\.)))

(define char-set:uri-userinfo (char-set-union char-set:uri-unreserved char-set:sub-delims (char-set #\:)))
(define char-set:iri-userinfo (char-set-union char-set:iri-unreserved char-set:sub-delims (char-set #\:)))

(define char-set:uri-reg-name (char-set-union char-set:uri-unreserved char-set:sub-delims))
(define char-set:iri-reg-name (char-set-union char-set:iri-unreserved char-set:sub-delims))

(define char-set:uri-segment (char-set-copy char-set:uri-pchar-unescaped))
(define char-set:iri-segment (char-set-copy char-set:iri-pchar-unescaped))

(define char-set:uri-query (char-set-union char-set:uri-pchar-unescaped (char-set #\/ #\?)))
(define char-set:iri-query (char-set-union char-set:iri-pchar-unescaped char-set:iri-private (char-set #\/ #\?)))

(define char-set:uri-fragment (char-set-copy char-set:uri-query))
(define char-set:iri-fragment (char-set-union char-set:iri-pchar-unescaped (char-set #\/ #\?)))
