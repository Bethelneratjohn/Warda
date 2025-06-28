(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-proposal-not-found (err u103))
(define-constant err-voting-ended (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-insufficient-funds (err u106))
(define-constant err-proposal-not-approved (err u107))
(define-constant err-proposal-already-executed (err u108))
(define-constant err-voting-still-active (err u109))

(define-data-var next-proposal-id uint u1)
(define-data-var total-residents uint u0)
(define-data-var registration-fee uint u1000000)
(define-data-var voting-period uint u1440)

(define-map residents principal 
  {
    registered-at: uint,
    ward: (string-ascii 50),
    active: bool
  })

(define-map proposals uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    amount: uint,
    recipient: principal,
    proposer: principal,
    created-at: uint,
    voting-ends: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool,
    approved: bool
  })

(define-map votes {proposal-id: uint, voter: principal} bool)

(define-map ward-budgets (string-ascii 50) uint)

(define-public (register-resident (ward (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? residents caller)) err-already-registered)
    (try! (stx-transfer? (var-get registration-fee) caller contract-owner))
    (map-set residents caller {
      registered-at: stacks-block-height,
      ward: ward,
      active: true
    })
    (var-set total-residents (+ (var-get total-residents) u1))
    (ok true)))

(define-public (deactivate-resident (resident principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? residents resident)
      resident-data (begin
        (map-set residents resident (merge resident-data {active: false}))
        (ok true))
      err-not-registered)))

(define-public (create-proposal (title (string-ascii 100)) 
                               (description (string-ascii 500))
                               (amount uint)
                               (recipient principal))
  (let ((caller tx-sender)
        (proposal-id (var-get next-proposal-id)))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (map-set proposals proposal-id {
          title: title,
          description: description,
          amount: amount,
          recipient: recipient,
          proposer: caller,
          created-at: stacks-block-height,
          voting-ends: (+ stacks-block-height (var-get voting-period)),
          yes-votes: u0,
          no-votes: u0,
          executed: false,
          approved: false
        })
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id))
      err-not-registered)))

(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let ((caller tx-sender))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (match (map-get? proposals proposal-id)
          proposal-data (begin
            (asserts! (<= stacks-block-height (get voting-ends proposal-data)) err-voting-ended)
            (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: caller})) err-already-voted)
            (map-set votes {proposal-id: proposal-id, voter: caller} vote-yes)
            (if vote-yes
              (map-set proposals proposal-id (merge proposal-data {yes-votes: (+ (get yes-votes proposal-data) u1)}))
              (map-set proposals proposal-id (merge proposal-data {no-votes: (+ (get no-votes proposal-data) u1)})))
            (ok true))
          err-proposal-not-found))
      err-not-registered)))

(define-public (finalize-proposal (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (begin
      (asserts! (> stacks-block-height (get voting-ends proposal-data)) err-voting-still-active)
      (let ((approved (> (get yes-votes proposal-data) (get no-votes proposal-data))))
        (map-set proposals proposal-id (merge proposal-data {approved: approved}))
        (ok approved)))
    err-proposal-not-found))

(define-public (execute-proposal (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (begin
      (asserts! (get approved proposal-data) err-proposal-not-approved)
      (asserts! (not (get executed proposal-data)) err-proposal-already-executed)
      (asserts! (>= (stx-get-balance (as-contract tx-sender)) (get amount proposal-data)) err-insufficient-funds)
      (try! (as-contract (stx-transfer? (get amount proposal-data) tx-sender (get recipient proposal-data))))
      (map-set proposals proposal-id (merge proposal-data {executed: true}))
      (ok true))
    err-proposal-not-found))

(define-public (fund-contract)
  (let ((amount (stx-get-balance tx-sender)))
    (stx-transfer? amount tx-sender (as-contract tx-sender))))

(define-public (set-registration-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set registration-fee new-fee)
    (ok true)))

(define-public (set-voting-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set voting-period new-period)
    (ok true)))

(define-public (allocate-ward-budget (ward (string-ascii 50)) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set ward-budgets ward amount)
    (ok true)))

(define-read-only (get-resident (resident principal))
  (map-get? residents resident))

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id))

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes {proposal-id: proposal-id, voter: voter}))

(define-read-only (get-ward-budget (ward (string-ascii 50)))
  (map-get? ward-budgets ward))

(define-read-only (get-total-residents)
  (var-get total-residents))

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id))

(define-read-only (get-registration-fee)
  (var-get registration-fee))

(define-read-only (get-voting-period)
  (var-get voting-period))

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender)))

(define-read-only (is-proposal-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (<= stacks-block-height (get voting-ends proposal-data))
    false))

(define-read-only (get-proposal-results (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (some {
      yes-votes: (get yes-votes proposal-data),
      no-votes: (get no-votes proposal-data),
      total-votes: (+ (get yes-votes proposal-data) (get no-votes proposal-data)),
      approved: (get approved proposal-data),
      executed: (get executed proposal-data)
    })
    none))

(define-read-only (get-resident-ward (resident principal))
  (match (map-get? residents resident)
    resident-data (some (get ward resident-data))
    none))

(define-read-only (can-vote (resident principal) (proposal-id uint))
  (match (map-get? residents resident)
    resident-data (and 
      (get active resident-data)
      (match (map-get? proposals proposal-id)
        proposal-data (and
          (<= stacks-block-height (get voting-ends proposal-data))
          (is-none (map-get? votes {proposal-id: proposal-id, voter: resident})))
        false))
    false))
