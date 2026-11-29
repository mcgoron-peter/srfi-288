; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define-library (srfi 288 base)
  (import (srfi 288))
  (export define-condition-type condition?
          condition
          make-warning warning?
          message-condition? make-message-condition condition-message
          make-irritants-condition simple-irritants-condition?
          condition-irritants
          make-serious-condition serious-condition?
          make-external-error external-error?
          make-assertion-violation assertion-violation?
          make-who-condition who-condition? condition-who
          assertion-violation external-error))
