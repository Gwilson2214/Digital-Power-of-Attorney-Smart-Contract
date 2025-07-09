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
