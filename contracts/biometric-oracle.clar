;; Livestock-Health-Assurance - biometric-oracle
;; A minimal on-chain registry for biometric anomaly windows per herd.
;; No cross-contract calls or traits. Standalone and auditable.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-ALREADY-INIT u101)
(define-constant ERR-NO-OWNER u102)
(define-constant ERR-NOT-REPORTER u103)
(define-constant ERR-BAD-WINDOW u104)
(define-constant ERR-EXISTS u105)
(define-constant ERR-NOT-FOUND u106)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Owner is set once via `bootstrap`.
(define-data-var owner (optional principal) none)
(define-data-var total-windows uint u0)
(define-data-var total-reporters uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reporter registry: principal -> active flag
(define-map reporters { rep: principal } { active: bool })

;; Biometric windows keyed by (herd-id, window-start)
(define-map windows
  { herd-id: uint, window-start: uint }
  { window-end: uint,
    anomaly-count: uint,
    avg-temp: int,
    avg-activity: int,
    reporter: principal })

;; Per-herd latest window start
(define-map herd-latest { herd-id: uint } { window-start: uint })

;; Per-herd total windows count
(define-map herd-window-count { herd-id: uint } { count: uint })

;; Per-reporter submission count
(define-map reporter-submissions { rep: principal } { count: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (owner-set?)
  (is-some (var-get owner)))

(define-read-only (get-owner)
  (var-get owner))

(define-read-only (is-reporter (rep principal))
  (match (map-get? reporters { rep: rep })
    r (get active r)
    false))

(define-read-only (get-reporter-count)
  (var-get total-reporters))

(define-read-only (get-total-windows)
  (var-get total-windows))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (bootstrap (o principal))
  (if (is-none (var-get owner))
      (begin (var-set owner (some o)) (ok true))
      (err ERR-ALREADY-INIT)))

(define-public (set-owner (new-owner principal))
  (match (var-get owner)
    some-owner
      (if (is-eq tx-sender some-owner)
          (begin (var-set owner (some new-owner)) (ok true))
          (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

(define-public (add-reporter (rep principal))
  (match (var-get owner)
    some-owner
      (if (is-eq tx-sender some-owner)
          (if (is-reporter rep)
            (ok false)
            (begin
              (map-set reporters { rep: rep } { active: true })
              (var-set total-reporters (+ (var-get total-reporters) u1))
              (ok true)))
          (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

(define-public (remove-reporter (rep principal))
  (match (var-get owner)
    some-owner
      (if (is-eq tx-sender some-owner)
          (if (is-reporter rep)
            (begin
              (map-delete reporters { rep: rep })
              (var-set total-reporters (if (> (var-get total-reporters) u0)
                                          (- (var-get total-reporters) u1)
                                          u0))
              (ok true))
            (ok false))
          (err ERR-NOT-OWNER))
    (err ERR-NO-OWNER)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Submission and query
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (submit-window
  (herd-id uint)
  (window-start uint)
  (window-end uint)
  (anomaly-count uint)
  (avg-temp int)
  (avg-activity int))
  (if (not (is-reporter tx-sender))
      (err ERR-NOT-REPORTER)
      (if (not (> window-end window-start))
          (err ERR-BAD-WINDOW)
          (if (is-some (map-get? windows { herd-id: herd-id, window-start: window-start }))
              (err ERR-EXISTS)
              (begin
                (map-set windows
                  { herd-id: herd-id, window-start: window-start }
                  { window-end: window-end,
                    anomaly-count: anomaly-count,
                    avg-temp: avg-temp,
                    avg-activity: avg-activity,
                    reporter: tx-sender })
                (map-set herd-latest { herd-id: herd-id } { window-start: window-start })
                (map-set herd-window-count { herd-id: herd-id }
                  { count: (+ (default-to u0 (get count (map-get? herd-window-count { herd-id: herd-id }))) u1) })
                (map-set reporter-submissions { rep: tx-sender }
                  { count: (+ (default-to u0 (get count (map-get? reporter-submissions { rep: tx-sender }))) u1) })
                ;; Emit a structured event (no strings to keep types simple)
                (print { code: u1, herd: herd-id, start: window-start, end: window-end, anomalies: anomaly-count, rep: tx-sender })
                (var-set total-windows (+ (var-get total-windows) u1))
                (ok true))))))

(define-read-only (get-window (herd-id uint) (window-start uint))
  (map-get? windows { herd-id: herd-id, window-start: window-start }))

(define-read-only (get-latest-window (herd-id uint))
  (match (map-get? herd-latest { herd-id: herd-id })
    latest
      (map-get? windows { herd-id: herd-id, window-start: (get window-start latest) })
    none))

(define-read-only (get-herd-window-count (herd-id uint))
  (default-to u0 (get count (map-get? herd-window-count { herd-id: herd-id }))))

(define-read-only (get-reporter-submission-count (rep principal))
  (default-to u0 (get count (map-get? reporter-submissions { rep: rep }))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Safety/read-only utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (has-window (herd-id uint) (window-start uint))
  (is-some (map-get? windows { herd-id: herd-id, window-start: window-start })))

(define-read-only (reporter-active (rep principal))
  (is-reporter rep))

(define-read-only (contract-stats)
  { owner-set: (owner-set?),
    total-reporters: (var-get total-reporters),
    total-windows: (var-get total-windows) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of biometric-oracle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
