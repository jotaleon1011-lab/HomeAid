;; HomeAid Eligibility Verifier
;; Independent contract to record attestations and self-assertions
;; No cross-contract calls, no traits

(define-data-var admin principal tx-sender)

;; Optional simple thresholds for local logic in this contract only
(define-data-var income-threshold uint u50000000)   ;; 50 STX in microstacks
(define-data-var min-dependents uint u2)

;; Admin attestations: per (who, period) set eligible flag and optional note code
(define-map attestations { who: principal, period: uint }
  { eligible: bool, note: (optional uint) })

;; Self assertions by citizen: income and dependents
(define-map self-assertions principal { income: uint, dependents: uint })

;; errors
(define-constant ERR-NOT-AUTHORIZED (err u200))

(define-private (only-admin)
  (if (is-eq tx-sender (var-get admin)) (ok true) ERR-NOT-AUTHORIZED))

(define-read-only (get-admin)
  (ok (var-get admin)))

(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (var-set admin new-admin)
    (ok true)))

(define-public (set-thresholds (income uint) (deps uint))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (var-set income-threshold income)
    (var-set min-dependents deps)
    (ok { income: income, dependents: deps })))

(define-read-only (get-thresholds)
  (ok { income: (var-get income-threshold), dependents: (var-get min-dependents) }))

(define-public (assert-self (income uint) (dependents uint))
  (begin
    (map-set self-assertions tx-sender { income: income, dependents: dependents })
    (ok true)))

(define-read-only (get-self (who principal))
  (ok (map-get? self-assertions who)))

(define-public (attest (who principal) (period uint) (eligible bool) (note (optional uint)))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (map-set attestations { who: who, period: period } { eligible: eligible, note: note })
    (ok true)))

(define-read-only (get-attestation (who principal) (period uint))
  (ok (map-get? attestations { who: who, period: period })))

;; Local eligibility: if attested eligible -> true,
;; else if self-asserted income <= threshold OR dependents >= min -> true.
(define-read-only (is-eligible (who principal) (period uint))
  (let ((att (map-get? attestations { who: who, period: period }))
        (self (map-get? self-assertions who))
        (income-max (var-get income-threshold))
        (deps-min (var-get min-dependents)))
    (match att
      att-ok
        (ok (get eligible att-ok))
      (match self
        s
          (let ((inc (get income s)) (deps (get dependents s)))
            (ok (or (<= inc income-max) (>= deps deps-min))))
        (ok false)))))
