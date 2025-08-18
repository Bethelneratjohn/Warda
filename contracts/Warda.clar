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
(define-constant err-service-not-found (err u113))
(define-constant err-service-already-exists (err u114))
(define-constant err-resource-not-found (err u115))
(define-constant err-resource-already-exists (err u116))
(define-constant err-booking-not-found (err u117))
(define-constant err-resource-not-available (err u118))
(define-constant err-booking-conflict (err u119))
(define-constant err-invalid-booking-time (err u120))
(define-constant err-unauthorized-action (err u121))

(define-data-var next-proposal-id uint u1)
(define-data-var total-residents uint u0)
(define-data-var registration-fee uint u1000000)
(define-data-var voting-period uint u1440)
(define-data-var reputation-threshold uint u100)
(define-data-var next-reputation-award-id uint u1)
(define-data-var next-service-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-booking-id uint u1)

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

(define-map community-services uint
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    provider: principal,
    ward: (string-ascii 50),
    service-type: (string-ascii 30),
    rate-per-hour: uint,
    available: bool,
    rating: uint,
    total-bookings: uint,
    created-at: uint
  })

(define-map community-resources uint
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    location: (string-ascii 100),
    ward: (string-ascii 50),
    resource-type: (string-ascii 30),
    capacity: uint,
    hourly-rate: uint,
    available: bool,
    managed-by: principal,
    total-bookings: uint,
    created-at: uint
  })

(define-map resource-bookings uint
  {
    resource-id: uint,
    service-id: (optional uint),
    booked-by: principal,
    start-time: uint,
    end-time: uint,
    total-cost: uint,
    status: (string-ascii 20),
    purpose: (string-ascii 200),
    created-at: uint,
    confirmed-at: (optional uint)
  })

(define-map service-ratings {service-id: uint, rater: principal}
  {
    rating: uint,
    review: (string-ascii 200),
    rated-at: uint
  })

(define-map resource-availability {resource-id: uint, time-slot: uint} bool)

(define-private (check-resource-availability (resource-id uint) (start-time uint) (end-time uint))
  (is-none (map-get? resource-availability {resource-id: resource-id, time-slot: start-time})))

(define-private (update-resource-availability (resource-id uint) (start-time uint) (end-time uint))
  (begin
    (map-set resource-availability {resource-id: resource-id, time-slot: start-time} false)
    true))

(define-private (clear-resource-availability (resource-id uint) (start-time uint) (end-time uint))
  (begin
    (map-delete resource-availability {resource-id: resource-id, time-slot: start-time})
    true))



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

(define-public (register-community-service (name (string-ascii 100))
                                          (description (string-ascii 300))
                                          (ward (string-ascii 50))
                                          (service-type (string-ascii 30))
                                          (rate-per-hour uint))
  (let ((caller tx-sender)
        (service-id (var-get next-service-id)))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (asserts! (is-none (map-get? community-services service-id)) err-service-already-exists)
        (map-set community-services service-id {
          name: name,
          description: description,
          provider: caller,
          ward: ward,
          service-type: service-type,
          rate-per-hour: rate-per-hour,
          available: true,
          rating: u0,
          total-bookings: u0,
          created-at: stacks-block-height
        })
        (var-set next-service-id (+ service-id u1))
        (ok service-id))
      err-not-registered)))

(define-public (register-community-resource (name (string-ascii 100))
                                           (description (string-ascii 300))
                                           (location (string-ascii 100))
                                           (ward (string-ascii 50))
                                           (resource-type (string-ascii 30))
                                           (capacity uint)
                                           (hourly-rate uint))
  (let ((caller tx-sender)
        (resource-id (var-get next-resource-id)))
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (asserts! (is-none (map-get? community-resources resource-id)) err-resource-already-exists)
    (map-set community-resources resource-id {
      name: name,
      description: description,
      location: location,
      ward: ward,
      resource-type: resource-type,
      capacity: capacity,
      hourly-rate: hourly-rate,
      available: true,
      managed-by: caller,
      total-bookings: u0,
      created-at: stacks-block-height
    })
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)))

(define-public (book-resource (resource-id uint)
                             (start-time uint)
                             (end-time uint)
                             (purpose (string-ascii 200)))
  (let ((caller tx-sender)
        (booking-id (var-get next-booking-id)))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (match (map-get? community-resources resource-id)
          resource-data (begin
            (asserts! (get available resource-data) err-resource-not-available)
            (asserts! (> end-time start-time) err-invalid-booking-time)
            (asserts! (check-resource-availability resource-id start-time end-time) err-booking-conflict)
            (let ((duration (- end-time start-time))
                  (total-cost (* duration (get hourly-rate resource-data))))
              (asserts! (>= (stx-get-balance caller) total-cost) err-insufficient-funds)
              (try! (stx-transfer? total-cost caller (get managed-by resource-data)))
              (map-set resource-bookings booking-id {
                resource-id: resource-id,
                service-id: none,
                booked-by: caller,
                start-time: start-time,
                end-time: end-time,
                total-cost: total-cost,
                status: "confirmed",
                purpose: purpose,
                created-at: stacks-block-height,
                confirmed-at: (some stacks-block-height)
              })
              (update-resource-availability resource-id start-time end-time)
              (map-set community-resources resource-id 
                (merge resource-data {total-bookings: (+ (get total-bookings resource-data) u1)}))
              (var-set next-booking-id (+ booking-id u1))
              (ok booking-id)))
          err-resource-not-found))
      err-not-registered)))

(define-public (book-service-with-resource (service-id uint)
                                          (resource-id uint)
                                          (start-time uint)
                                          (end-time uint)
                                          (purpose (string-ascii 200)))
  (let ((caller tx-sender)
        (booking-id (var-get next-booking-id)))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (match (map-get? community-services service-id)
          service-data (begin
            (asserts! (get available service-data) err-service-not-found)
            (match (map-get? community-resources resource-id)
              resource-data (begin
                (asserts! (get available resource-data) err-resource-not-available)
                (asserts! (> end-time start-time) err-invalid-booking-time)
                (asserts! (check-resource-availability resource-id start-time end-time) err-booking-conflict)
                (let ((duration (- end-time start-time))
                      (service-cost (* duration (get rate-per-hour service-data)))
                      (resource-cost (* duration (get hourly-rate resource-data)))
                      (total-cost (+ service-cost resource-cost)))
                  (asserts! (>= (stx-get-balance caller) total-cost) err-insufficient-funds)
                  (try! (stx-transfer? service-cost caller (get provider service-data)))
                  (try! (stx-transfer? resource-cost caller (get managed-by resource-data)))
                  (map-set resource-bookings booking-id {
                    resource-id: resource-id,
                    service-id: (some service-id),
                    booked-by: caller,
                    start-time: start-time,
                    end-time: end-time,
                    total-cost: total-cost,
                    status: "confirmed",
                    purpose: purpose,
                    created-at: stacks-block-height,
                    confirmed-at: (some stacks-block-height)
                  })
                  (update-resource-availability resource-id start-time end-time)
                  (map-set community-resources resource-id 
                    (merge resource-data {total-bookings: (+ (get total-bookings resource-data) u1)}))
                  (map-set community-services service-id 
                    (merge service-data {total-bookings: (+ (get total-bookings service-data) u1)}))
                  (var-set next-booking-id (+ booking-id u1))
                  (ok booking-id)))
              err-resource-not-found))
          err-service-not-found))
      err-not-registered)))

(define-public (cancel-booking (booking-id uint))
  (let ((caller tx-sender))
    (match (map-get? resource-bookings booking-id)
      booking-data (begin
        (asserts! (or (is-eq caller (get booked-by booking-data))
                     (is-eq caller contract-owner)) err-unauthorized-action)
        (asserts! (is-eq (get status booking-data) "confirmed") err-booking-not-found)
        (map-set resource-bookings booking-id 
          (merge booking-data {status: "cancelled"}))
        (clear-resource-availability (get resource-id booking-data) 
                                   (get start-time booking-data) 
                                   (get end-time booking-data))
        (ok true))
      err-booking-not-found)))

(define-public (rate-service (service-id uint) (rating uint) (review (string-ascii 200)))
  (let ((caller tx-sender))
    (match (map-get? residents caller)
      resident-data (begin
        (asserts! (get active resident-data) err-not-registered)
        (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-reputation-type)
        (match (map-get? community-services service-id)
          service-data (begin
            (map-set service-ratings {service-id: service-id, rater: caller} {
              rating: rating,
              review: review,
              rated-at: stacks-block-height
            })
            (let ((new-rating u3))
              (map-set community-services service-id 
                (merge service-data {rating: new-rating}))
              (ok true)))
          err-service-not-found))
      err-not-registered)))

(define-public (toggle-service-availability (service-id uint))
  (let ((caller tx-sender))
    (match (map-get? community-services service-id)
      service-data (begin
        (asserts! (is-eq caller (get provider service-data)) err-unauthorized-action)
        (map-set community-services service-id 
          (merge service-data {available: (not (get available service-data))}))
        (ok (not (get available service-data))))
      err-service-not-found)))

(define-public (toggle-resource-availability (resource-id uint))
  (let ((caller tx-sender))
    (match (map-get? community-resources resource-id)
      resource-data (begin
        (asserts! (or (is-eq caller (get managed-by resource-data))
                     (is-eq caller contract-owner)) err-unauthorized-action)
        (map-set community-resources resource-id 
          (merge resource-data {available: (not (get available resource-data))}))
        (ok (not (get available resource-data))))
      err-resource-not-found)))

(define-read-only (get-community-service (service-id uint))
  (map-get? community-services service-id))

(define-read-only (get-community-resource (resource-id uint))
  (map-get? community-resources resource-id))

(define-read-only (get-resource-booking (booking-id uint))
  (map-get? resource-bookings booking-id))

(define-read-only (get-service-rating (service-id uint) (rater principal))
  (map-get? service-ratings {service-id: service-id, rater: rater}))

(define-read-only (get-next-service-id)
  (var-get next-service-id))

(define-read-only (get-next-resource-id)
  (var-get next-resource-id))

(define-read-only (get-next-booking-id)
  (var-get next-booking-id))

(define-read-only (is-resource-available (resource-id uint) (time-slot uint))
  (default-to true (map-get? resource-availability {resource-id: resource-id, time-slot: time-slot})))

(define-read-only (get-services-by-ward (ward (string-ascii 50)))
  (filter get-services-in-ward (list u1 u2 u3 u4 u5)))

(define-read-only (get-resources-by-ward (ward (string-ascii 50)))
  (filter get-resources-in-ward (list u1 u2 u3 u4 u5)))

(define-read-only (get-user-bookings (user principal))
  (filter get-user-booking-filter (list u1 u2 u3 u4 u5)))

(define-private (get-services-in-ward (service-id uint))
  (match (map-get? community-services service-id)
    service-data (is-eq (get ward service-data) "")
    false))

(define-private (get-resources-in-ward (resource-id uint))
  (match (map-get? community-resources resource-id)
    resource-data (is-eq (get ward resource-data) "")
    false))

(define-private (get-user-booking-filter (booking-id uint))
  (match (map-get? resource-bookings booking-id)
    booking-data (is-eq (get booked-by booking-data) tx-sender)
    false))


