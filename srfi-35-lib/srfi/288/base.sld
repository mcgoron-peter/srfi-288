; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define-library (srfi 288)
  (import (srfi 288))
  (export make-condition-type
          define-condition-type
          condition?
          make-warning warning?
          make-serious-condition serious-condition?
          make-assertion-violation assertion-violation?
          make-external-error
          (rename error? external-error?)
          make-message-condition message-condition? condition-message
          make-irritants-condition condition-irritants irritants-condition?
          error-object? error-object-message error-object-irritants
          read-error? file-error?
          make-who-condition who-condition? condition-who
          assertion-violation external-error))
