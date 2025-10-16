;; HomeAid Subsidy Manager
;; Direct-to-citizen housing subsidy payouts
;; No cross-contract calls, no traits

(define-data-var admin principal tx-sender)
(define-data-var paused bool false)
(define-data-var subsidy-amount uint u1000000) ;; default 1 STX in microstacks
(define-data-var current-period uint u1)

;; citizen registration
(define-map registered-citizens principal bool)

;; optional local info for simple, local eligibility checks (no external calls)
(define-map citizen-info principal { income: uint, dependents: uint })

;; eligibility flags per period
(define-map citizen-eligibility { who: principal, period: uint } bool)

;; prevent double-claims per period
(define-map paid-ledger { who: principal, period: uint } bool)

;; errors
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PAUSED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-ALREADY-REGISTERED (err u103))
(define-constant ERR-ALREADY-PAID (err u104))
(define-constant ERR-NOT-ELIGIBLE (err u105))
(define-constant ERR-BAD-AMOUNT (err u106))

;; helpers
(define-read-only (get-admin)
  (ok (var-get admin)))

(define-private (only-admin)
  (if (is-eq tx-sender (var-get admin))
      (ok true)
      ERR-NOT-AUTHORIZED))

(define-read-only (is-paused)
  (ok (var-get paused)))

(define-read-only (get-subsidy-amount)
  (ok (var-get subsidy-amount)))

(define-read-only (get-current-period)
  (ok (var-get current-period)))

(define-read-only (is-registered (who principal))
  (ok (default-to false (map-get? registered-citizens who))))

(define-read-only (get-citizen-info (who principal))
  (ok (map-get? citizen-info who)))

(define-read-only (get-eligibility (who principal) (period uint))
  (ok (default-to false (map-get? citizen-eligibility { who: who, period: period }))))

(define-read-only (has-claimed (who principal) (period uint))
  (ok (default-to false (map-get? paid-ledger { who: who, period: period }))))

;; admin controls
(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (var-set admin new-admin)
    (ok true)))

(define-public (set-paused (flag bool))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (var-set paused flag)
    (ok flag)))

(define-public (set-subsidy-amount (amt uint))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (> amt u0) ERR-BAD-AMOUNT)
    (var-set subsidy-amount amt)
    (ok amt)))

(define-public (set-current-period (period uint))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (> period u0) (err u107))
    (var-set current-period period)
    (ok period)))

(define-public (set-eligibility (who principal) (period uint) (flag bool))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (map-set citizen-eligibility { who: who, period: period } flag)
    (ok flag)))

(define-public (set-citizen-info (who principal) (income uint) (dependents uint))
  (begin
    (asserts! (is-ok (only-admin)) ERR-NOT-AUTHORIZED)
    (map-set citizen-info who { income: income, dependents: dependents })
    (ok true)))

;; citizen functions
(define-public (register)
  (let ((already (default-to false (map-get? registered-citizens tx-sender))))
    (begin
      (asserts! (not already) ERR-ALREADY-REGISTERED)
      (map-set registered-citizens tx-sender true)
      (ok true))))

(define-public (unregister)
  (let ((already (default-to false (map-get? registered-citizens tx-sender))))
    (begin
      (asserts! already ERR-NOT-REGISTERED)
      (map-delete registered-citizens tx-sender)
      (ok true))))

;; local eligibility helper (optional): if citizen-info exists, consider eligible if
;; income <= 50_000_000 uSTX (50 STX) OR dependents >= 2. This is for demo only.
(define-read-only (local-eligible (who principal) (period uint))
  (let ((info (map-get? citizen-info who)))
    (match info
      info-data
        (let ((inc (get income info-data))
              (deps (get dependents info-data)))
          (ok (or (<= inc u50000000) (>= deps u2))))
      (ok false))))

(define-read-only (can-claim (who principal) (period uint))
  (let (
        (is-reg (default-to false (map-get? registered-citizens who)))
        (paid (default-to false (map-get? paid-ledger { who: who, period: period })))
        (elig (default-to false (map-get? citizen-eligibility { who: who, period: period })))
        (local-result (local-eligible who period))
        (local-ok (unwrap-panic local-result))
        (paused? (var-get paused))
      )
    (ok (and is-reg (not paid) (not paused?) (or elig local-ok)))))

(define-public (claim-now)
  (let ((period (var-get current-period))
        (amount (var-get subsidy-amount)))
    (begin
      (asserts! (is-eq (var-get paused) false) ERR-PAUSED)
      (asserts! (default-to false (map-get? registered-citizens tx-sender)) ERR-NOT-REGISTERED)
      (asserts! (not (default-to false (map-get? paid-ledger { who: tx-sender, period: period }))) ERR-ALREADY-PAID)
          (let (
            (eligible-flag (default-to false (map-get? citizen-eligibility { who: tx-sender, period: period })))
            (local-result (local-eligible tx-sender period))
            (local-ok (unwrap-panic local-result))
          )
        (asserts! (or eligible-flag local-ok) ERR-NOT-ELIGIBLE)
        (begin
          (map-set paid-ledger { who: tx-sender, period: period } true)
          (let ((transfer-result (as-contract (stx-transfer? amount (as-contract tx-sender) tx-sender))))
            (match transfer-result
              success (begin
                        (print { event: "payout", who: tx-sender, period: period, amount: amount })
                        (ok { period: period, amount: amount }))
              err-val (err err-val))))))))
