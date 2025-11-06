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

(define-constant ERR_CONTRACT_PAUSED (err u410))
(define-constant ERR_ATTORNEY_PAUSED (err u411))

(define-constant ERR_MULTISIG_REQUIRED (err u412))
(define-constant ERR_ALREADY_APPROVED (err u413))
(define-constant ERR_PENDING_TX_NOT_FOUND (err u414))
(define-constant ERR_INSUFFICIENT_APPROVALS (err u415))

(define-data-var global-pause bool false)
(define-data-var global-pause-block uint u0)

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



(define-map attorney-pause-status
  { grantor: principal, attorney: principal }
  {
    paused: bool,
    pause-block: uint,
    pause-reason: (string-ascii 50)
  }
)

(define-read-only (is-globally-paused)
  (var-get global-pause)
)

(define-read-only (is-attorney-paused (grantor principal) (attorney principal))
  (match (map-get? attorney-pause-status { grantor: grantor, attorney: attorney })
    pause-data (get paused pause-data)
    false
  )
)

(define-read-only (get-attorney-pause-info (grantor principal) (attorney principal))
  (map-get? attorney-pause-status { grantor: grantor, attorney: attorney })
)

(define-read-only (get-global-pause-info)
  { paused: (var-get global-pause), pause-block: (var-get global-pause-block) }
)

(define-private (check-pause-status (grantor principal) (attorney principal))
  (begin
    (asserts! (not (var-get global-pause)) ERR_CONTRACT_PAUSED)
    (asserts! (not (is-attorney-paused grantor attorney)) ERR_ATTORNEY_PAUSED)
    (ok true)
  )
)

(define-public (emergency-pause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set global-pause true)
    (var-set global-pause-block stacks-block-height)
    (ok true)
  )
)

(define-public (emergency-unpause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set global-pause false)
    (ok true)
  )
)

(define-public (pause-attorney (attorney principal) (reason (string-ascii 50)))
  (let (
    (pause-key { grantor: tx-sender, attorney: attorney })
  )
    (asserts! (is-some (map-get? attorneys pause-key)) ERR_ATTORNEY_NOT_FOUND)
    (map-set attorney-pause-status pause-key {
      paused: true,
      pause-block: stacks-block-height,
      pause-reason: reason
    })
    (ok true)
  )
)

(define-public (unpause-attorney (attorney principal))
  (let (
    (pause-key { grantor: tx-sender, attorney: attorney })
  )
    (asserts! (is-some (map-get? attorneys pause-key)) ERR_ATTORNEY_NOT_FOUND)
    (map-set attorney-pause-status pause-key {
      paused: false,
      pause-block: u0,
      pause-reason: ""
    })
    (ok true)
  )
)

(define-map multisig-config
  { grantor: principal }
  { threshold-amount: uint, required-approvals: uint, enabled: bool }
)

(define-map pending-multisig-transfers
  { grantor: principal, tx-id: uint }
  { recipient: principal, amount: uint, approvals: uint, executed: bool, created-block: uint }
)

(define-map multisig-approvals
  { grantor: principal, tx-id: uint, attorney: principal }
  { approved: bool, approval-block: uint }
)

(define-data-var next-multisig-tx-id uint u0)

(define-read-only (get-multisig-config (grantor principal))
  (map-get? multisig-config { grantor: grantor })
)

(define-read-only (get-pending-transfer (grantor principal) (tx-id uint))
  (map-get? pending-multisig-transfers { grantor: grantor, tx-id: tx-id })
)

(define-read-only (has-approved (grantor principal) (tx-id uint) (attorney principal))
  (match (map-get? multisig-approvals { grantor: grantor, tx-id: tx-id, attorney: attorney })
    approval (get approved approval)
    false
  )
)

(define-public (enable-multisig (threshold-amount uint) (required-approvals uint))
  (begin
    (asserts! (> threshold-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= required-approvals u2) ERR_INVALID_AMOUNT)
    (map-set multisig-config { grantor: tx-sender }
      { threshold-amount: threshold-amount, required-approvals: required-approvals, enabled: true })
    (ok true)
  )
)

(define-public (disable-multisig)
  (begin
    (map-set multisig-config { grantor: tx-sender }
      { threshold-amount: u0, required-approvals: u0, enabled: false })
    (ok true)
  )
)

(define-public (propose-multisig-transfer (grantor principal) (recipient principal) (amount uint))
  (let (
    (attorney-key { grantor: grantor, attorney: tx-sender })
    (attorney-data (unwrap! (map-get? attorneys attorney-key) ERR_ATTORNEY_NOT_FOUND))
    (config (unwrap! (map-get? multisig-config { grantor: grantor }) ERR_MULTISIG_REQUIRED))
    (tx-id (var-get next-multisig-tx-id))
  )
    (asserts! (get active attorney-data) ERR_ATTORNEY_EXPIRED)
    (asserts! (> (get expiry-block attorney-data) stacks-block-height) ERR_ATTORNEY_EXPIRED)
    (asserts! (get enabled config) ERR_MULTISIG_REQUIRED)
    (asserts! (>= amount (get threshold-amount config)) ERR_MULTISIG_REQUIRED)
    (map-set pending-multisig-transfers { grantor: grantor, tx-id: tx-id }
      { recipient: recipient, amount: amount, approvals: u0, executed: false, created-block: stacks-block-height })
    (var-set next-multisig-tx-id (+ tx-id u1))
    (ok tx-id)
  )
)

(define-public (approve-multisig-transfer (grantor principal) (tx-id uint))
  (let (
    (attorney-key { grantor: grantor, attorney: tx-sender })
    (transfer-data (unwrap! (map-get? pending-multisig-transfers { grantor: grantor, tx-id: tx-id }) ERR_PENDING_TX_NOT_FOUND))
  )
    (asserts! (is-some (map-get? attorneys attorney-key)) ERR_ATTORNEY_NOT_FOUND)
    (asserts! (not (has-approved grantor tx-id tx-sender)) ERR_ALREADY_APPROVED)
    (asserts! (not (get executed transfer-data)) ERR_PENDING_TX_NOT_FOUND)
    (map-set multisig-approvals { grantor: grantor, tx-id: tx-id, attorney: tx-sender }
      { approved: true, approval-block: stacks-block-height })
    (map-set pending-multisig-transfers { grantor: grantor, tx-id: tx-id }
      (merge transfer-data { approvals: (+ (get approvals transfer-data) u1) }))
    (ok true)
  )
)

(define-public (execute-multisig-transfer (grantor principal) (tx-id uint))
  (let (
    (config (unwrap! (map-get? multisig-config { grantor: grantor }) ERR_MULTISIG_REQUIRED))
    (transfer-data (unwrap! (map-get? pending-multisig-transfers { grantor: grantor, tx-id: tx-id }) ERR_PENDING_TX_NOT_FOUND))
  )
    (asserts! (not (get executed transfer-data)) ERR_PENDING_TX_NOT_FOUND)
    (asserts! (>= (get approvals transfer-data) (get required-approvals config)) ERR_INSUFFICIENT_APPROVALS)
    (try! (stx-transfer? (get amount transfer-data) grantor (get recipient transfer-data)))
    (map-set pending-multisig-transfers { grantor: grantor, tx-id: tx-id }
      (merge transfer-data { executed: true }))
    (ok true)
  )
)

(define-constant ERR_SCHEDULE_NOT_ACTIVE (err u416))

(define-map scheduled-attorneys
  { grantor: principal, schedule-id: uint }
  {
    attorney: principal,
    spending-limit: uint,
    duration-blocks: uint,
    activation-block: uint,
    created-at: uint,
    activated: bool,
    cancelled: bool
  }
)

(define-data-var next-schedule-id uint u0)

(define-read-only (get-scheduled-attorney (grantor principal) (schedule-id uint))
  (map-get? scheduled-attorneys { grantor: grantor, schedule-id: schedule-id })
)

(define-read-only (is-schedule-ready (grantor principal) (schedule-id uint))
  (match (map-get? scheduled-attorneys { grantor: grantor, schedule-id: schedule-id })
    schedule-data (and
      (not (get activated schedule-data))
      (not (get cancelled schedule-data))
      (>= stacks-block-height (get activation-block schedule-data))
    )
    false
  )
)

(define-public (schedule-attorney (attorney principal) (spending-limit uint) (duration-blocks uint) (activation-block uint))
  (let (
    (schedule-id (var-get next-schedule-id))
  )
    (asserts! (not (is-eq tx-sender attorney)) ERR_SELF_APPOINTMENT)
    (asserts! (> spending-limit u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_EXPIRY)
    (asserts! (> activation-block stacks-block-height) ERR_INVALID_EXPIRY)
    
    (map-set scheduled-attorneys { grantor: tx-sender, schedule-id: schedule-id } {
      attorney: attorney,
      spending-limit: spending-limit,
      duration-blocks: duration-blocks,
      activation-block: activation-block,
      created-at: stacks-block-height,
      activated: false,
      cancelled: false
    })
    
    (var-set next-schedule-id (+ schedule-id u1))
    (ok schedule-id)
  )
)

(define-public (activate-scheduled-attorney (grantor principal) (schedule-id uint))
  (let (
    (schedule-data (unwrap! (map-get? scheduled-attorneys { grantor: grantor, schedule-id: schedule-id }) ERR_ATTORNEY_NOT_FOUND))
    (attorney-key { grantor: grantor, attorney: (get attorney schedule-data) })
  )
    (asserts! (is-schedule-ready grantor schedule-id) ERR_SCHEDULE_NOT_ACTIVE)
    (asserts! (is-none (map-get? attorneys attorney-key)) ERR_ALREADY_EXISTS)
    
    (try! (grant-power-of-attorney (get attorney schedule-data) (get spending-limit schedule-data) (get duration-blocks schedule-data)))
    
    (map-set scheduled-attorneys { grantor: grantor, schedule-id: schedule-id }
      (merge schedule-data { activated: true }))
    (ok true)
  )
)