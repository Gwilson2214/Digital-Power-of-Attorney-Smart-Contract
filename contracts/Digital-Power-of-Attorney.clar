(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_PRINCIPAL (err u402))
(define-constant ERR_INVALID_AMOUNT (err u403))
(define-constant ERR_INVALID_EXPIRY (err u404))
(define-constant ERR_ATTORNEY_NOT_FOUND (err u405))
(define-constant ERR_ATTORNEY_EXPIRED (err u406))
(define-constant ERR_INSUFFICIENT_LIMIT (err u407))
(define-constant ERR_ALREADY_EXISTS (err u408))
(define-constant ERR_SELF_APPOINTMENT (err u409))

(define-map attorneys
  { grantor: principal, attorney: principal }
  {
    spending-limit: uint,
    remaining-limit: uint,
    expiry-block: uint,
    created-at: uint,
    active: bool
  }
)

(define-map attorney-actions
  { attorney: principal, action-id: uint }
  {
    grantor: principal,
    amount: uint,
    recipient: principal,
    block-height: uint,
    action-type: (string-ascii 20)
  }
)

(define-data-var next-action-id uint u0)

(define-read-only (get-attorney-info (grantor principal) (attorney principal))
  (map-get? attorneys { grantor: grantor, attorney: attorney })
)

(define-read-only (get-action-info (attorney principal) (action-id uint))
  (map-get? attorney-actions { attorney: attorney, action-id: action-id })
)

(define-read-only (is-attorney-active (grantor principal) (attorney principal))
  (match (map-get? attorneys { grantor: grantor, attorney: attorney })
    attorney-data (and 
      (get active attorney-data)
      (> (get expiry-block attorney-data) stacks-block-height)
      (> (get remaining-limit attorney-data) u0)
    )
    false
  )
)

(define-read-only (get-remaining-limit (grantor principal) (attorney principal))
  (match (map-get? attorneys { grantor: grantor, attorney: attorney })
    attorney-data (get remaining-limit attorney-data)
    u0
  )
)

(define-read-only (get-expiry-block (grantor principal) (attorney principal))
  (match (map-get? attorneys { grantor: grantor, attorney: attorney })
    attorney-data (get expiry-block attorney-data)
    u0
  )
)

(define-public (grant-power-of-attorney (attorney principal) (spending-limit uint) (duration-blocks uint))
  (let (
    (expiry-block (+ stacks-block-height duration-blocks))
    (attorney-key { grantor: tx-sender, attorney: attorney })
  )
    (asserts! (not (is-eq tx-sender attorney)) ERR_SELF_APPOINTMENT)
    (asserts! (> spending-limit u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_EXPIRY)
    (asserts! (is-none (map-get? attorneys attorney-key)) ERR_ALREADY_EXISTS)
    
    (ok (map-set attorneys attorney-key {
      spending-limit: spending-limit,
      remaining-limit: spending-limit,
      expiry-block: expiry-block,
      created-at: stacks-block-height,
      active: true
    }))
  )
)

(define-public (revoke-power-of-attorney (attorney principal))
  (let (
    (attorney-key { grantor: tx-sender, attorney: attorney })
  )
    (asserts! (is-some (map-get? attorneys attorney-key)) ERR_ATTORNEY_NOT_FOUND)
    
    (ok (map-set attorneys attorney-key
      (merge (unwrap-panic (map-get? attorneys attorney-key)) { active: false })
    ))
  )
)

(define-public (update-spending-limit (attorney principal) (new-limit uint))
  (let (
    (attorney-key { grantor: tx-sender, attorney: attorney })
    (current-data (unwrap! (map-get? attorneys attorney-key) ERR_ATTORNEY_NOT_FOUND))
  )
    (asserts! (> new-limit u0) ERR_INVALID_AMOUNT)
    (asserts! (get active current-data) ERR_ATTORNEY_EXPIRED)
    (asserts! (> (get expiry-block current-data) stacks-block-height) ERR_ATTORNEY_EXPIRED)
    
    (ok (map-set attorneys attorney-key
      (merge current-data { 
        spending-limit: new-limit,
        remaining-limit: new-limit
      })
    ))
  )
)

(define-public (extend-expiry (attorney principal) (additional-blocks uint))
  (let (
    (attorney-key { grantor: tx-sender, attorney: attorney })
    (current-data (unwrap! (map-get? attorneys attorney-key) ERR_ATTORNEY_NOT_FOUND))
  )
    (asserts! (> additional-blocks u0) ERR_INVALID_EXPIRY)
    (asserts! (get active current-data) ERR_ATTORNEY_EXPIRED)
    
    (ok (map-set attorneys attorney-key
      (merge current-data { 
        expiry-block: (+ (get expiry-block current-data) additional-blocks)
      })
    ))
  )
)

(define-public (attorney-transfer (grantor principal) (recipient principal) (amount uint))
  (let (
    (attorney-key { grantor: grantor, attorney: tx-sender })
    (attorney-data (unwrap! (map-get? attorneys attorney-key) ERR_ATTORNEY_NOT_FOUND))
    (action-id (var-get next-action-id))
  )
    (asserts! (get active attorney-data) ERR_ATTORNEY_EXPIRED)
    (asserts! (> (get expiry-block attorney-data) stacks-block-height) ERR_ATTORNEY_EXPIRED)
    (asserts! (>= (get remaining-limit attorney-data) amount) ERR_INSUFFICIENT_LIMIT)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? amount grantor recipient))
    
    (map-set attorneys attorney-key
      (merge attorney-data { 
        remaining-limit: (- (get remaining-limit attorney-data) amount)
      })
    )
    
    (map-set attorney-actions { attorney: tx-sender, action-id: action-id } {
      grantor: grantor,
      amount: amount,
      recipient: recipient,
      block-height: stacks-block-height,
      action-type: "transfer"
    })
    
    (var-set next-action-id (+ action-id u1))
    (ok action-id)
  )
)

(define-public (attorney-contract-call (grantor principal) (contract-address principal) (function-name (string-ascii 50)) (amount uint))
  (let (
    (attorney-key { grantor: grantor, attorney: tx-sender })
    (attorney-data (unwrap! (map-get? attorneys attorney-key) ERR_ATTORNEY_NOT_FOUND))
    (action-id (var-get next-action-id))
  )
    (asserts! (get active attorney-data) ERR_ATTORNEY_EXPIRED)
    (asserts! (> (get expiry-block attorney-data) stacks-block-height) ERR_ATTORNEY_EXPIRED)
    (asserts! (>= (get remaining-limit attorney-data) amount) ERR_INSUFFICIENT_LIMIT)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (map-set attorneys attorney-key
      (merge attorney-data { 
        remaining-limit: (- (get remaining-limit attorney-data) amount)
      })
    )
    
    (map-set attorney-actions { attorney: tx-sender, action-id: action-id } {
      grantor: grantor,
      amount: amount,
      recipient: contract-address,
      block-height: stacks-block-height,
      action-type: "contract-call"
    })
    
    (var-set next-action-id (+ action-id u1))
    (ok action-id)
  )
)

(define-read-only (get-next-action-id)
  (var-get next-action-id)
)

(define-map attorney-stats
  { attorney: principal }
  {
    total-actions: uint,
    successful-actions: uint,
    total-value-managed: uint,
    first-appointment-block: uint,
    grantor-count: uint,
    average-rating: uint
  }
)

(define-map grantor-feedback
  { grantor: principal, attorney: principal }
  {
    rating: uint,
    feedback-block: uint,
    relationship-duration: uint
  }
)

(define-read-only (get-attorney-stats (attorney principal))
  (map-get? attorney-stats { attorney: attorney })
)

(define-read-only (calculate-success-rate (attorney principal))
  (match (map-get? attorney-stats { attorney: attorney })
    stats (if (> (get total-actions stats) u0)
      (/ (* (get successful-actions stats) u100) (get total-actions stats))
      u0)
    u0
  )
)

(define-read-only (get-attorney-rating (attorney principal))
  (match (map-get? attorney-stats { attorney: attorney })
    stats (get average-rating stats)
    u0
  )
)

(define-public (record-attorney-action (attorney principal) (success bool) (value uint))
  (let (
    (current-stats (default-to 
      { total-actions: u0, successful-actions: u0, total-value-managed: u0, 
        first-appointment-block: stacks-block-height, grantor-count: u0, average-rating: u0 }
      (map-get? attorney-stats { attorney: attorney })
    ))
  )
    (map-set attorney-stats { attorney: attorney } {
      total-actions: (+ (get total-actions current-stats) u1),
      successful-actions: (+ (get successful-actions current-stats) (if success u1 u0)),
      total-value-managed: (+ (get total-value-managed current-stats) value),
      first-appointment-block: (get first-appointment-block current-stats),
      grantor-count: (get grantor-count current-stats),
      average-rating: (get average-rating current-stats)
    })
    (ok true)
  )
)

(define-public (submit-attorney-rating (attorney principal) (rating uint))
  (let (
    (attorney-key { grantor: tx-sender, attorney: attorney })
    (feedback-key { grantor: tx-sender, attorney: attorney })
  )
    (asserts! (is-some (map-get? attorneys attorney-key)) ERR_ATTORNEY_NOT_FOUND)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_AMOUNT)
    
    (map-set grantor-feedback feedback-key {
      rating: rating,
      feedback-block: stacks-block-height,
      relationship-duration: u0
    })
    (ok true)
  )
)