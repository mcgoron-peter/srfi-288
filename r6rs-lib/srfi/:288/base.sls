; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(library (srfi :288 base)
  (export make-condition-type define-condition-type
          condition condition?
          make-warning warning?
          make-message-condition condition-message message-condition?
          make-irritants-condition condition-irritants irritants-condition?
          (rename (make-error make-external-error))
          (rename (error? external-error?))
          make-who-condition who-condition? condition-who
          assertion-violation
          (rename (error external-error)))
  (import (srfi :288)))
