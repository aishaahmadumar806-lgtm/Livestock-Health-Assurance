;; Livestock-Health-Assurance - threshold-trigger
;; A standalone parametric trigger that records payouts when observed
;; anomaly counts meet or exceed a configured threshold within a window.
;; No cross-contract calls or traits.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-OWNER u200)
(define-constant ERR-ALREADY-INIT u201)
(define-constant ERR-NO-OWNER u202)
(define-constant ERR-BAD-WINDOW u203)
(define-constant ERR-NO-PROPOSAL u204)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var owner (optional principal) none)
(define-data-var threshold uint u10)        ;; default threshold
(define-data-var window-size uint u1440)    ;; default window size (e.g., minutes)
(define-data-var payout-amount uint u0)     ;; abstract payout unit
(define-data-var total-proposals uint u0)
(define-data-var total-payouts uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proposed observations per (herd-id, start)
(define-map observations
  { herd-id: uint, start: uint }
  { end: uint, observed-count: uint, proposer: principal })

;; Payout ledger by auto-incremented id
(define-map payouts
  { id: uint }
  { herd-id: uint, start: uint, end: uint, observed-count: uint, payout-amount: uint, settled-at: uint, by: principal })

;; Per-herd payout count
(define-map herd-payouts { herd-id: uint } { count: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin/configuration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (bootstrap (o principal))
  (if (is-none (var-get owner))
      (begin (var-set owner (some o)) (ok true))
      (err ERR-ALREADY-INIT)))

(define-public (set-threshold (t uint))
  (match (var-get owner)
    some-owner (if (is-eq tx-sender some-owner)
                    (begin (var-set threshold t) (ok true))
                    (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

(define-public (set-window-size (w uint))
  (match (var-get owner)
    some-owner (if (is-eq tx-sender some-owner)
                    (begin (var-set window-size w) (ok true))
                    (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

(define-public (set-payout-amount (p uint))
  (match (var-get owner)
    some-owner (if (is-eq tx-sender some-owner)
                    (begin (var-set payout-amount p) (ok true))
                    (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Core logic
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (next-payout-id)
  (let ((n (+ (var-get total-payouts) u1)))
    (begin (var-set total-payouts n) n)))

(define-read-only (get-config)
  { owner: (var-get owner), threshold: (var-get threshold), window-size: (var-get window-size), payout-amount: (var-get payout-amount) })

(define-public (propose-observation (herd-id uint) (start uint) (end uint) (observed-count uint))
  (if (and (> end start) (<= (- end start) (var-get window-size)))
      (begin
        (map-set observations { herd-id: herd-id, start: start }
          { end: end, observed-count: observed-count, proposer: tx-sender })
        (var-set total-proposals (+ (var-get total-proposals) u1))
        (print { code: u2, herd: herd-id, start: start, end: end, count: observed-count, who: tx-sender })
        (if (>= observed-count (var-get threshold))
          (let ((id (next-payout-id)))
            (begin
              (map-set payouts { id: id }
                { herd-id: herd-id, start: start, end: end, observed-count: observed-count, payout-amount: (var-get payout-amount), settled-at: u0, by: tx-sender })
              (map-set herd-payouts { herd-id: herd-id }
                { count: (+ (default-to u0 (get count (map-get? herd-payouts { herd-id: herd-id }))) u1) })
              (print { code: u3, payout-id: id, herd: herd-id, amount: (var-get payout-amount) })
              (ok { triggered: true, payout-id: id })))
          (ok { triggered: false, payout-id: u0 })))
      (err ERR-BAD-WINDOW)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Queries
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-observation (herd-id uint) (start uint))
  (map-get? observations { herd-id: herd-id, start: start }))

(define-read-only (get-payout (id uint))
  (map-get? payouts { id: id }))

(define-read-only (get-total-proposals)
  (var-get total-proposals))

(define-read-only (get-total-payouts)
  (var-get total-payouts))

(define-read-only (get-herd-payouts (herd-id uint))
  (default-to u0 (get count (map-get? herd-payouts { herd-id: herd-id }))))

(define-read-only (contract-stats)
  { owner-set: (is-some (var-get owner)),
    total-proposals: (var-get total-proposals),
    total-payouts: (var-get total-payouts),
    threshold: (var-get threshold),
    window-size: (var-get window-size),
    payout-amount: (var-get payout-amount) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Additional helpers (pure, read-only)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (will-trigger (count uint))
  (>= count (var-get threshold)))

(define-read-only (window-valid (duration uint))
  (<= duration (var-get window-size)))

(define-read-only (has-observation (herd-id uint) (start uint))
  (is-some (map-get? observations { herd-id: herd-id, start: start })))

(define-read-only (payout-exists (id uint))
  (is-some (map-get? payouts { id: id })))

(define-read-only (version)
  "0.1.0")

;; ---------------------------------------------------------------------------
;; Notes:
;; - This demo purposefully avoids token transfers.
;; - Payouts are represented via a map and events for transparency.
;; - No traits or cross-contract calls are used.
;; - Configuration is guarded by an owner set via `bootstrap`.
;; ---------------------------------------------------------------------------

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of threshold-trigger
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
