; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define-library (srfi 288)
  (import (scheme base)
          (rename (except (srfi 35) condition)
                  (make-condition-type srfi-35:make-condition-type)
                  (make-compound-condition condition)
                  (define-condition-type srfi-35:define-condition-type)))
  (export make-condition-type
          define-condition-type
          condition? condition
          make-warning warning?
          make-serious-condition serious-condition?
          make-assertion-violation assertion-violation?
          make-external-error external-error?
          make-message-condition message-condition? condition-message
          make-irritants-condition condition-irritants irritants-condition?
          error-object? error-object-message error-object-irritants
          read-error? file-error?
          make-who-condition who-condition? condition-who
          assertion-violation external-error)
  (include "288.scm"))
