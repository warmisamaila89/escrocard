;; EscroCard: Escrow-Backed Credit Cards on Stacks
;; Single-contract implementation with no cross-contract calls or traits.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-AUTHORIZED u100)
(define-constant ERR-PAUSED u101)
(define-constant ERR-ACCOUNT-EXISTS u102)
(define-constant ERR-ACCOUNT-NOT-FOUND u103)
(define-constant ERR-ACCOUNT-INACTIVE u104)
(define-constant ERR-INVALID-AMOUNT u105)
(define-constant ERR-INSUFFICIENT-FUNDS u106)
(define-constant ERR-MERCHANT-NOT-APPROVED u107)
(define-constant ERR-HOLD-NOT-FOUND u108)
(define-constant ERR-HOLD-BAD-STATE u109)
(define-constant ERR-CAPTURE-TOO-LARGE u110)
(define-constant ERR-LIMIT-EXCEEDED u111)
(define-constant ERR-NO-CHANGE u112)
(define-constant ERR-NOT-OWNER u113)

(define-constant STATUS-PENDING u0)
(define-constant STATUS-CAPTURED u1)
(define-constant STATUS-RELEASED u2)

;; Approximate blocks per day (Stacks averages ~10 minutes / block -> ~144 blocks/day)
(define-constant DAY-BLOCKS u144)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var admin principal tx-sender)
(define-data-var paused bool false)
(define-data-var next-hold-id uint u1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Accounts keyed by owner principal
(define-map accounts
  { owner: principal }
  {
    is-active: bool,
    available: uint,
    locked: uint,
    credit-limit: uint,
    spend-daily: uint,
    last-spend-day: uint,
    spent-today: uint,
    restrict-merchants: bool
  }
)

;; Merchant approvals
(define-map merchants
  { merchant: principal }
  { approved: bool }
)

;; Optional allowlist of merchants per owner
(define-map allowed-merchants
  { owner: principal, merchant: principal }
  { allowed: bool }
)

;; Holds ledger
(define-map holds
  { id: uint }
  {
    owner: principal,
    merchant: principal,
    amount: uint,
    amount-remaining: uint,
    created-at: uint,
    status: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (ensure-admin)
  (if (is-eq tx-sender (var-get admin))
      (ok true)
      (err ERR-NOT-AUTHORIZED)))

(define-private (ensure-not-paused)
  (if (var-get paused)
      (err ERR-PAUSED)
      (ok true)))

(define-read-only (get-contract-principal)
  ;; Utility to expose contract principal
  (as-contract tx-sender))

(define-read-only (current-day)
  u0)

(define-private (account-exists (owner principal))
  (is-some (map-get? accounts { owner: owner })))

(define-private (assert-account-exists (owner principal))
  (if (is-some (map-get? accounts { owner: owner }))
      (ok true)
      (err ERR-ACCOUNT-NOT-FOUND)))

(define-private (normalize-account-for-day (owner principal))
  ;; No-op in this minimal reference; keep for future day-based logic
  true)

(define-read-only (is-merchant-approved (merchant principal))
  (let ((rec (map-get? merchants { merchant: merchant })))
    (match rec approved (get approved approved) false)))

(define-read-only (is-merchant-allowed (owner principal) (merchant principal))
  (let
    (
      (acct (map-get? accounts { owner: owner }))
    )
    (match acct a
      (let ((restricted (get restrict-merchants a)))
        (if (not restricted)
            true
            (let ((entry (map-get? allowed-merchants { owner: owner, merchant: merchant })))
              (match entry e (get allowed e) false))))
      false)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-paused (flag bool))
  (begin
    (try! (ensure-admin))
    (var-set paused flag)
    (ok flag)))

(define-public (set-merchant-approval (merchant principal) (approved bool))
  (begin
    (try! (ensure-admin))
    (map-set merchants { merchant: merchant } { approved: approved })
    (ok approved)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public account owner functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (create-account (credit-limit uint))
  (begin
    (try! (ensure-not-paused))
    (if (or (is-eq credit-limit u0) (account-exists tx-sender))
        (err (if (is-eq credit-limit u0) ERR-INVALID-AMOUNT ERR-ACCOUNT-EXISTS))
        (begin
          (map-set accounts { owner: tx-sender }
            { is-active: true,
              available: u0,
              locked: u0,
              credit-limit: credit-limit,
              spend-daily: credit-limit,
              last-spend-day: u0,
              spent-today: u0,
              restrict-merchants: false })
          (ok true)))))

(define-public (deactivate-account)
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (let ((acct (unwrap-panic (map-get? accounts { owner: tx-sender }))))
      (if (> (get locked acct) u0)
          (err ERR-HOLD-BAD-STATE)
          (begin
            (map-set accounts { owner: tx-sender }
              { is-active: false,
                available: (get available acct),
                locked: (get locked acct),
                credit-limit: (get credit-limit acct),
                spend-daily: (get spend-daily acct),
                last-spend-day: (get last-spend-day acct),
                spent-today: (get spent-today acct),
                restrict-merchants: (get restrict-merchants acct) })
            (ok true))))))

(define-public (set-daily-limit (limit uint))
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (let ((acct (unwrap-panic (map-get? accounts { owner: tx-sender }))))
      (if (is-eq (get spend-daily acct) limit)
          (err ERR-NO-CHANGE)
          (begin
            (map-set accounts { owner: tx-sender }
              { is-active: (get is-active acct),
                available: (get available acct),
                locked: (get locked acct),
                credit-limit: (get credit-limit acct),
                spend-daily: limit,
                last-spend-day: (get last-spend-day acct),
                spent-today: (get spent-today acct),
                restrict-merchants: (get restrict-merchants acct) })
            (ok true))))))

(define-public (set-restrict-merchants (flag bool))
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (let ((acct (unwrap-panic (map-get? accounts { owner: tx-sender }))))
      (if (is-eq (get restrict-merchants acct) flag)
          (err ERR-NO-CHANGE)
          (begin
            (map-set accounts { owner: tx-sender }
              { is-active: (get is-active acct),
                available: (get available acct),
                locked: (get locked acct),
                credit-limit: (get credit-limit acct),
                spend-daily: (get spend-daily acct),
                last-spend-day: (get last-spend-day acct),
                spent-today: (get spent-today acct),
                restrict-merchants: flag })
            (ok true))))))

(define-public (set-allowed-merchant (merchant principal) (allowed bool))
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (map-set allowed-merchants { owner: tx-sender, merchant: merchant } { allowed: allowed })
    (ok allowed)))

(define-public (deposit (amount uint))
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (if (is-eq amount u0)
        (err ERR-INVALID-AMOUNT)
        (let ((acct (unwrap-panic (map-get? accounts { owner: tx-sender }))))
          (if (not (get is-active acct))
              (err ERR-ACCOUNT-INACTIVE)
              (begin
                (normalize-account-for-day tx-sender)
                (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
                (let ((new-available (+ (get available acct) amount)))
                  (map-set accounts { owner: tx-sender }
                    { is-active: (get is-active acct),
                      available: new-available,
                      locked: (get locked acct),
                      credit-limit: (get credit-limit acct),
                      spend-daily: (get spend-daily acct),
                      last-spend-day: (get last-spend-day acct),
                      spent-today: (get spent-today acct),
                      restrict-merchants: (get restrict-merchants acct) })
                  (ok new-available))))))))

(define-public (withdraw (amount uint))
  (begin
    (try! (ensure-not-paused))
    (try! (assert-account-exists tx-sender))
    (if (is-eq amount u0)
        (err ERR-INVALID-AMOUNT)
        (let ((acct (unwrap-panic (map-get? accounts { owner: tx-sender }))))
          (if (not (get is-active acct))
              (err ERR-ACCOUNT-INACTIVE)
              (let ((avail (get available acct)))
                (if (< avail amount)
                    (err ERR-INSUFFICIENT-FUNDS)
                    (begin
                      (normalize-account-for-day tx-sender)
                      (map-set accounts { owner: tx-sender }
                        { is-active: (get is-active acct),
                          available: (- avail amount),
                          locked: (get locked acct),
                          credit-limit: (get credit-limit acct),
                          spend-daily: (get spend-daily acct),
                          last-spend-day: (get last-spend-day acct),
                          spent-today: (get spent-today acct),
                          restrict-merchants: (get restrict-merchants acct) })
                      (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
                      (ok (- avail amount))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Merchant flows
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (place-hold (owner principal) (amount uint))
  (begin
    (try! (ensure-not-paused))
    (if (not (is-merchant-approved tx-sender))
        (err ERR-MERCHANT-NOT-APPROVED)
        (begin
          (try! (assert-account-exists owner))
          (let ((acct (unwrap-panic (map-get? accounts { owner: owner }))))
            (if (not (get is-active acct))
                (err ERR-ACCOUNT-INACTIVE)
                (if (is-eq amount u0)
                    (err ERR-INVALID-AMOUNT)
                    (if (not (is-merchant-allowed owner tx-sender))
                        (err ERR-NOT-AUTHORIZED)
                        (begin
                          (normalize-account-for-day owner)
                          (let
                            (
                              (avail (get available acct))
                              (locked (get locked acct))
                              (limit (get credit-limit acct))
                              (new-id (var-get next-hold-id))
                            )
                            (if (> amount avail)
                                (err ERR-INSUFFICIENT-FUNDS)
                                (if (> amount limit)
                                    (err ERR-LIMIT-EXCEEDED)
                                    (begin
                                      ;; lock funds
                                      (map-set accounts { owner: owner }
                                        { is-active: (get is-active acct),
                                          available: (- avail amount),
                                          locked: (+ locked amount),
                                          credit-limit: (get credit-limit acct),
                                          spend-daily: (get spend-daily acct),
                                          last-spend-day: (get last-spend-day acct),
                                          spent-today: (get spent-today acct),
                                          restrict-merchants: (get restrict-merchants acct) })
                                      ;; record hold
                                      (map-set holds { id: new-id }
                                        { owner: owner,
                                          merchant: tx-sender,
                                          amount: amount,
                                          amount-remaining: amount,
                                          created-at: u0,
                                          status: STATUS-PENDING })
                                      (var-set next-hold-id (+ new-id u1))
                                      (ok new-id))))))))))))))

(define-public (release-hold (hold-id uint))
  (begin
    (try! (ensure-not-paused))
    (let ((h (map-get? holds { id: hold-id })))
      (if (is-none h)
          (err ERR-HOLD-NOT-FOUND)
          (let ((hold (unwrap-panic h)))
            (let ((owner (get owner hold)) (merchant (get merchant hold)) (rem (get amount-remaining hold)) (status (get status hold)))
              (if (not (is-eq status STATUS-PENDING))
                  (err ERR-HOLD-BAD-STATE)
                  (if (and (is-eq tx-sender merchant) true)
                      (begin ;; merchant can always release
                        (let ((acct (unwrap-panic (map-get? accounts { owner: owner }))))
                          (map-set accounts { owner: owner }
                            { is-active: (get is-active acct),
                              available: (+ (get available acct) rem),
                              locked: (- (get locked acct) rem),
                              credit-limit: (get credit-limit acct),
                              spend-daily: (get spend-daily acct),
                              last-spend-day: (get last-spend-day acct),
                              spent-today: (get spent-today acct),
                              restrict-merchants: (get restrict-merchants acct) })
                          (map-set holds { id: hold-id }
                            { owner: owner,
                              merchant: merchant,
                              amount: (get amount hold),
                              amount-remaining: u0,
                              created-at: (get created-at hold),
                              status: STATUS-RELEASED })
                          (ok true)))
                      (if (is-eq tx-sender owner)
                          (begin ;; owner may also release
                            (let ((acct (unwrap-panic (map-get? accounts { owner: owner }))))
                              (map-set accounts { owner: owner }
                                { is-active: (get is-active acct),
                                  available: (+ (get available acct) rem),
                                  locked: (- (get locked acct) rem),
                                  credit-limit: (get credit-limit acct),
                                  spend-daily: (get spend-daily acct),
                                  last-spend-day: (get last-spend-day acct),
                                  spent-today: (get spent-today acct),
                                  restrict-merchants: (get restrict-merchants acct) })
                              (map-set holds { id: hold-id }
                                { owner: owner,
                                  merchant: merchant,
                                  amount: (get amount hold),
                                  amount-remaining: u0,
                                  created-at: (get created-at hold),
                                  status: STATUS-RELEASED })
                              (ok true)))
                          (err ERR-NOT-AUTHORIZED))))))))))

(define-public (capture-hold (hold-id uint) (amount uint))
  (begin
    (try! (ensure-not-paused))
    (let ((h (map-get? holds { id: hold-id })))
      (if (is-none h)
          (err ERR-HOLD-NOT-FOUND)
          (let ((hold (unwrap-panic h)))
            (let ((owner (get owner hold)) (merchant (get merchant hold)) (rem (get amount-remaining hold)) (status (get status hold)))
              (if (not (is-eq tx-sender merchant))
                  (err ERR-NOT-AUTHORIZED)
                  (if (not (is-eq status STATUS-PENDING))
                      (err ERR-HOLD-BAD-STATE)
                      (if (or (is-eq amount u0) (> amount rem))
                          (err (if (is-eq amount u0) ERR-INVALID-AMOUNT ERR-CAPTURE-TOO-LARGE))
                          (let
                            (
                              (acct (unwrap-panic (map-get? accounts { owner: owner })))
                              (daily (get spend-daily acct))
                            )
                            (if (> amount daily)
                                (err ERR-LIMIT-EXCEEDED)
                                (begin
                                  ;; reduce lock
                                  (map-set accounts { owner: owner }
                                    { is-active: (get is-active acct),
                                      available: (get available acct),
                                      locked: (- (get locked acct) amount),
                                      credit-limit: (get credit-limit acct),
                                      spend-daily: daily,
                                      last-spend-day: (get last-spend-day acct),
                                      spent-today: (get spent-today acct),
                                      restrict-merchants: (get restrict-merchants acct) })
                                  ;; transfer to merchant
                                  (try! (as-contract (stx-transfer? amount tx-sender merchant)))
                                  ;; update hold
                                  (let ((new-rem (- rem amount)))
                                    (map-set holds { id: hold-id }
                                      { owner: owner,
                                        merchant: merchant,
                                        amount: (get amount hold),
                                        amount-remaining: new-rem,
                                        created-at: (get created-at hold),
                                        status: (if (is-eq new-rem u0) STATUS-CAPTURED STATUS-PENDING) })
                                    (ok new-rem))))))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-account (owner principal))
  (map-get? accounts { owner: owner }))

(define-read-only (get-available (owner principal))
  (let ((acct (map-get? accounts { owner: owner })))
    (match acct a (get available a) u0)))

(define-read-only (get-locked (owner principal))
  (let ((acct (map-get? accounts { owner: owner })))
    (match acct a (get locked a) u0)))

(define-read-only (get-hold (id uint))
  (map-get? holds { id: id }))

(define-read-only (get-admin)
  (var-get admin))

(define-read-only (is-paused)
  (var-get paused))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
