;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;;
;;; SPDX-License-Identifier: MIT
;;; ---
;;; Modifications for R6RS, D. Guthrie, Glasgow, 2026

(define (error-handling-mode? obj)
  (case obj
    [(raise ignore replace) #t]
    [else #f]))

(define (continuation-byte? b)
  (fx<=? #x80 b #xBF))

(define (unicode-decoding-error? obj)
  (and (error? obj) (unicode-decoding-condition? obj)))

(define-condition-type &unicode-decoding-condition &condition
  make-unicode-decoding-condition
  unicode-decoding-condition?)

(define-condition-type &bytevector-range-condition &condition
  make-bytevector-range-condition
  bytevector-range-condition?
  (bytevector bytevector-range-condition-bytevector)
  (start bytevector-range-condition-start)
  (end bytevector-range-condition-end))

(define (raise-unicode-decoding-error who message bv start end)
  (raise (condition (make-error)
                    (make-unicode-decoding-condition)
                    (make-bytevector-range-condition bv start end)
                    (make-message-condition message)
                    (make-who-condition who))))

(define utf8->string
  (case-lambda
    [(bv) (utf8->string bv 0)]
    [(bv start) (utf8->string bv start (bytevector-length bv))]
    [(bv start end)
     (utf8->string bv start end 'raise)]
    [(bv start end error-handling-mode)
     (unless (bytevector? bv)
       (assertion-violation 'utf8->string "not a bytevector" bv))
     (unless (fixnum? start)
       (assertion-violation 'utf8->string "not an exact integer" start))
     (unless (fixnum? end)
       (assertion-violation 'utf8->string "not an exact integer" end))
     (unless (<= 0 start end (bytevector-length bv))
       (assertion-violation 'utf8->string "invalid bounds" start end))
     (unless (error-handling-mode? error-handling-mode)
       (assertion-violation 'utf8->string "not an error handling mode" error-handling-mode))
     (call-with-port (open-output-string)
       (lambda (port)
         (define (read-first-byte i)
           (if (fx=? i end)
               (get-output-string port)
               (let ([b (bytevector-u8-ref bv i)])
                 (cond
                   [(fx<=? 0 b #x7F)
                    (write-char (integer->char b) port)
                    (read-first-byte (fx+ i 1))]
                   [(continuation-byte? b)
                    (handle-error i (fx+ i 1) "continuation byte")
                    (read-first-byte (fx+ i 1))]
                   [(fx<=? #xC0 b #xC1)
                    (handle-error i (fx+ i 1) "overlong start byte")
                    (read-first-byte (fx+ i 1))]
                   [(fx<=? #xC2 b #xDF)
                    (read-continuation-bytes i (fx+ i 1)
                                             (fxand b #x1F)
                                             1)]
                   [(fx=? b #xE0) (read-after-E0 i)]
                   [(fx<=? #xE1 b #xEC)
                    (read-continuation-bytes i (fx+ i 1)
                                             (fxand b #xF)
                                             2)]
                   [(fx=? b #xED) (read-ED i)]
                   [(fx<=? #xEE b #xEF)
                    (read-continuation-bytes i (fx+ i 1)
                                             (fxand b #xF)
                                             2)]
                   [(fx=? b #xF0) (read-F0 i)]
                   [(fx<=? #xF1 b #xF3)
                    (read-continuation-bytes i (fx+ i 1)
                                             (fxand b #x7)
                                             3)]
                   [(fx=? b #xF4) (read-F4 i)]
                   [else
                    (handle-error i (fx+ i 1) "invalid byte")
                    (read-first-byte (fx+ i 1))]))))
         (define (handle-error start end emsg)
           (case error-handling-mode
             [(raise)
              (raise-unicode-decoding-error 'utf8->string
                                            emsg
                                            bv
                                            start end)]
             [(ignore) (void)]
             [(replace) (write-char #\xFFFD port)]))
         (define (truncated-at-end start end)
           (handle-error start end "truncated at end")
           (get-output-string port))
         (define (read-after-E0 start)
           (let ([i (fx+ start 1)])
             (if (fx=? i (bytevector-length bv))
                 (truncated-at-end start i)
                 (let ([b (bytevector-u8-ref bv i)])
                   (cond
                     [(fx<=? #x80 b #x9F)
                      (handle-error start i "overlong second byte of two-byte sequence")
                      (read-first-byte i)]
                     [else
                      (read-continuation-bytes start i
                                               (fxand #xE0 #x1F)
                                               2)])))))
         (define (read-continuation-bytes start i acc rest)
           (if (fx=? i (bytevector-length bv))
               (truncated-at-end start i)
               (let ([b (bytevector-u8-ref bv i)])
                 (cond
                   [(continuation-byte? b)
                    (let ([acc (fxior (fxarithmetic-shift-left
                                       acc
                                       6)
                                      (fxand b #x3F))])
                      (if (fx=? rest 1)
                          (begin (write-char (integer->char acc)
                                             port)
                                 (read-first-byte (fx+ i 1)))
                          (read-continuation-bytes start (fx+ i 1)
                                                   acc
                                                   (fx- rest 1))))]
                   [else
                    (handle-error start i "truncated")
                    (read-first-byte i)]))))
         (define (read-ED start)
           (let ([i (fx+ start 1)])
             (if (fx=? i (bytevector-length bv))
                 (truncated-at-end start i)
                 (let ([b (bytevector-u8-ref bv i)])
                   (cond
                     [(fx<=? #x80 b #x9F)
                      (read-continuation-bytes start i
                                               (fxand #xED #xF)
                                               2)]
                     [(continuation-byte? b)
                      (handle-error start i "surrogate codepoint")
                      (read-first-byte i)]
                     [else
                      (handle-error start i "not a continuation byte")
                      (read-first-byte i)])))))
         (define (read-F0 start)
           (let ([i (fx+ start 1)])
             (if (fx=? i (bytevector-length bv))
                 (truncated-at-end start i)
                 (let ([b (bytevector-u8-ref bv i)])
                   (cond
                     [(fx<=? #x80 b #x8F)
                      (handle-error start i "overlong 4-byte encoding")
                      (read-first-byte i)]
                     [else
                      (read-continuation-bytes start i
                                               (fxand #xF0 #x7)
                                               3)])))))
         (define (read-F4 start)
           (let ([i (fx+ start 1)])
             (if (fx=? i (bytevector-length bv))
                 (truncated-at-end start i)
                 (let ([b (bytevector-u8-ref bv i)])
                   (cond
                     [(fx<=? #x80 b #x8F)
                      (read-continuation-bytes start i
                                               (fxand #xF4 #x7)
                                               3)]
                     [(continuation-byte? b)
                      (handle-error start i "non-Unicode value")
                      (read-first-byte i)]
                     [else (handle-error start i "not a continuation byte")
                           (read-first-byte i)])))))
         (read-first-byte start)))]))


