;; SPDX-FileCopyrightText: 2026 D. Guthrie <dguthrie@posteo.net>
;;;
;;; SPDX-License-Identifier: MIT
#!r6rs
(library (srfi :275 utils)
  (export encode-string decode-string
          user-settable? host-settable? port-settable?
          path-settable?)
  (import (srfi :275)))
