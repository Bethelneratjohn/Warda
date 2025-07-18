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
(define-constant err-insufficient-reputation (err u110))
(define-constant err-invalid-reputation-type (err u111))
(define-constant err-reputation-already-awarded (err u112))

(define-data-var next-proposal-id uint u1)
(define-data-var total-residents uint u0)
(define-data-var registration-fee uint u1000000)
(define-data-var voting-period uint u1440)
(define-data-var reputation-threshold uint u100)
(define-data-var next-reputation-award-id uint u1)

(define-map residents principal 
  {
    registered-at: uint,
    ward: (string-ascii 50),
    active: bool,
    reputation-score: uint,
    proposals-created: uint,
    votes-cast: uint,
    successful-proposals: uint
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
    approved: bool,
    weighted-yes-votes: uint,
    weighted-no-votes: uint
  })

(define-map votes {proposal-id: uint, voter: principal} bool)

(define-map ward-budgets (string-ascii 50) uint)

(define-map reputation-awards {award-id: uint, resident: principal} 
  {
    award-type: (string-ascii 20),
    points: uint,
    awarded-at: uint,
    awarded-by: principal,
    description: (string-ascii 100)
  })

(define-map weighted-votes {proposal-id: uint, voter: principal} 
  {
    vote: bool,
    weight: uint
  })

(define-public (register-resident (ward (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? residents caller)) err-already-registered)
    (try! (stx-transfer? (var-get registration-fee) caller contract-owner))
    (map-set residents caller {
      registered-at: stacks-block-height,
      ward: ward,
      active: true,
      reputation-score: u10,
      proposals-created: u0,
      votes-cast: u0,
      successful-proposals: u0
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
          approved: false,
          weighted-yes-votes: u0,
          weighted-no-votes: u0
        })
        (map-set residents caller 
          (merge resident-data {proposals-created: (+ (get proposals-created resident-data) u1)}))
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
            (let ((vote-weight (calculate-vote-weight caller)))
              (map-set votes {proposal-id: proposal-id, voter: caller} vote-yes)
              (map-set weighted-votes {proposal-id: proposal-id, voter: caller} {vote: vote-yes, weight: vote-weight})
              (if vote-yes
                (map-set proposals proposal-id (merge proposal-data {
                  yes-votes: (+ (get yes-votes proposal-data) u1),
                  weighted-yes-votes: (+ (get weighted-yes-votes proposal-data) vote-weight)
                }))
                (map-set proposals proposal-id (merge proposal-data {
                  no-votes: (+ (get no-votes proposal-data) u1),
                  weighted-no-votes: (+ (get weighted-no-votes proposal-data) vote-weight)
                })))
              (map-set residents caller 
                (merge resident-data {votes-cast: (+ (get votes-cast resident-data) u1)}))
              (ok true)))
          err-proposal-not-found))
      err-not-registered)))

(define-public (finalize-proposal (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (begin
      (asserts! (> stacks-block-height (get voting-ends proposal-data)) err-voting-still-active)
      (let ((approved (> (get weighted-yes-votes proposal-data) (get weighted-no-votes proposal-data))))
        (map-set proposals proposal-id (merge proposal-data {approved: approved}))
        (if approved
          (match (map-get? residents (get proposer proposal-data))
            proposer-data (begin
              (map-set residents (get proposer proposal-data) 
                (merge proposer-data {successful-proposals: (+ (get successful-proposals proposer-data) u1)}))
              (ok approved))
            (ok approved))
          (ok approved))))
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

(define-public (award-reputation (resident principal) 
                                (award-type (string-ascii 20))
                                (points uint)
                                (description (string-ascii 100)))
  (let ((caller tx-sender)
        (award-id (var-get next-reputation-award-id)))
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (asserts! (or (is-eq award-type "leadership") 
                  (is-eq award-type "participation") 
                  (is-eq award-type "contribution")) err-invalid-reputation-type)
    (asserts! (is-none (map-get? reputation-awards {award-id: award-id, resident: resident})) err-reputation-already-awarded)
    (match (map-get? residents resident)
      resident-data (begin
        (map-set reputation-awards {award-id: award-id, resident: resident} {
          award-type: award-type,
          points: points,
          awarded-at: stacks-block-height,
          awarded-by: caller,
          description: description
        })
        (map-set residents resident 
          (merge resident-data {reputation-score: (+ (get reputation-score resident-data) points)}))
        (var-set next-reputation-award-id (+ award-id u1))
        (ok award-id))
      err-not-registered)))

(define-public (penalize-reputation (resident principal) (points uint) (reason (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (match (map-get? residents resident)
      resident-data (begin
        (let ((new-score (if (>= (get reputation-score resident-data) points)
                            (- (get reputation-score resident-data) points)
                            u0)))
          (map-set residents resident 
            (merge resident-data {reputation-score: new-score}))
          (ok new-score)))
      err-not-registered)))

(define-public (create-reputation-proposal (title (string-ascii 100)) 
                                          (description (string-ascii 500))
                                          (amount uint)
                                          (recipient principal))
  (let ((caller tx-sender)
        (proposal-id (var-get next-proposal-id)))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (asserts! (>= (get reputation-score resident-data) (var-get reputation-threshold)) err-insufficient-reputation)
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
          approved: false,
          weighted-yes-votes: u0,
          weighted-no-votes: u0
        })
        (map-set residents caller 
          (merge resident-data {proposals-created: (+ (get proposals-created resident-data) u1)}))
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id))
      err-not-registered)))

(define-public (set-reputation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set reputation-threshold new-threshold)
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

(define-read-only (calculate-vote-weight (resident principal))
  (match (map-get? residents resident)
    resident-data (let ((base-weight u1)
                        (reputation-bonus (/ (get reputation-score resident-data) u10))
                        (participation-bonus (/ (get votes-cast resident-data) u5))
                        (proposal-bonus (/ (get successful-proposals resident-data) u2)))
                    (+ base-weight reputation-bonus participation-bonus proposal-bonus))
    u1))

(define-read-only (get-reputation-score (resident principal))
  (match (map-get? residents resident)
    resident-data (some (get reputation-score resident-data))
    none))

(define-read-only (get-resident-stats (resident principal))
  (match (map-get? residents resident)
    resident-data (some {
      reputation-score: (get reputation-score resident-data),
      proposals-created: (get proposals-created resident-data),
      votes-cast: (get votes-cast resident-data),
      successful-proposals: (get successful-proposals resident-data),
      vote-weight: (calculate-vote-weight resident)
    })
    none))

(define-read-only (get-reputation-award (award-id uint) (resident principal))
  (map-get? reputation-awards {award-id: award-id, resident: resident}))

(define-read-only (get-weighted-vote (proposal-id uint) (voter principal))
  (map-get? weighted-votes {proposal-id: proposal-id, voter: voter}))

(define-read-only (get-reputation-threshold)
  (var-get reputation-threshold))

(define-read-only (get-next-reputation-award-id)
  (var-get next-reputation-award-id))

(define-read-only (get-proposal-weighted-results (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (some {
      regular-yes-votes: (get yes-votes proposal-data),
      regular-no-votes: (get no-votes proposal-data),
      weighted-yes-votes: (get weighted-yes-votes proposal-data),
      weighted-no-votes: (get weighted-no-votes proposal-data),
      total-regular-votes: (+ (get yes-votes proposal-data) (get no-votes proposal-data)),
      total-weighted-votes: (+ (get weighted-yes-votes proposal-data) (get weighted-no-votes proposal-data)),
      approved: (get approved proposal-data),
      executed: (get executed proposal-data)
    })
    none))

(define-read-only (can-create-reputation-proposal (resident principal))
  (match (map-get? residents resident)
    resident-data (and 
      (get active resident-data)
      (>= (get reputation-score resident-data) (var-get reputation-threshold)))
    false))
