; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT
(define-library (srfi 288 base)
  (import (srfi 288))
  (export condition condition? make-condition-type
          make-warning warning?
          make-message-condition condition-message message-condition?
          make-irritants-condition condition-irritants irritants-condition?
          make-serious-condition serious-condition?
          make-external-error external-error?
          make-assertion-violation assertion-violation?
          make-who-condition who-condition? condition-who
          assertion-violation external-error))
