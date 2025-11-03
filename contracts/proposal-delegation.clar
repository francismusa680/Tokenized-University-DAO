(define-constant ERR_NOT_AUTHORIZED (err u400))
(define-constant ERR_DELEGATION_EXISTS (err u401))
(define-constant ERR_DELEGATION_NOT_FOUND (err u402))
(define-constant ERR_SELF_DELEGATION (err u403))
(define-constant ERR_CIRCULAR_DELEGATION (err u404))

(define-data-var contract-owner principal tx-sender)

(define-map active-delegations
  { delegator: principal }
  { 
    delegate: principal,
    delegated-block: uint,
    delegation-weight: uint
  }
)

(define-map delegate-registry
  { delegate: principal }
  { 
    total-delegators: uint,
    accumulated-weight: uint,
    active-since: uint
  }
)

(define-map delegation-history
  { delegator: principal, sequence: uint }
  {
    delegate: principal,
    start-block: uint,
    end-block: uint,
    weight-at-delegation: uint
  }
)

(define-map delegator-sequence
  { delegator: principal }
  { current-sequence: uint }
)

(define-public (delegate-voting-power (delegate-to principal) (token-weight uint))
  (let
    (
      (existing-delegation (map-get? active-delegations { delegator: tx-sender }))
      (delegate-data (default-to 
        { total-delegators: u0, accumulated-weight: u0, active-since: stacks-block-height }
        (map-get? delegate-registry { delegate: delegate-to })))
      (sequence-data (default-to { current-sequence: u0 } (map-get? delegator-sequence { delegator: tx-sender })))
    )
    (asserts! (not (is-eq tx-sender delegate-to)) ERR_SELF_DELEGATION)
    (asserts! (is-none existing-delegation) ERR_DELEGATION_EXISTS)
    (asserts! (> token-weight u0) ERR_NOT_AUTHORIZED)
    (map-set active-delegations
      { delegator: tx-sender }
      { delegate: delegate-to, delegated-block: stacks-block-height, delegation-weight: token-weight })
    (map-set delegate-registry
      { delegate: delegate-to }
      { 
        total-delegators: (+ (get total-delegators delegate-data) u1),
        accumulated-weight: (+ (get accumulated-weight delegate-data) token-weight),
        active-since: (get active-since delegate-data)
      })
    (map-set delegation-history
      { delegator: tx-sender, sequence: (get current-sequence sequence-data) }
      { delegate: delegate-to, start-block: stacks-block-height, end-block: u0, weight-at-delegation: token-weight })
    (map-set delegator-sequence
      { delegator: tx-sender }
      { current-sequence: (+ (get current-sequence sequence-data) u1) })
    (ok true)
  )
)

(define-public (revoke-delegation)
  (let
    (
      (delegation (unwrap! (map-get? active-delegations { delegator: tx-sender }) ERR_DELEGATION_NOT_FOUND))
      (delegate-data (unwrap! (map-get? delegate-registry { delegate: (get delegate delegation) }) ERR_DELEGATION_NOT_FOUND))
      (sequence-data (unwrap! (map-get? delegator-sequence { delegator: tx-sender }) ERR_DELEGATION_NOT_FOUND))
      (current-seq (- (get current-sequence sequence-data) u1))
    )
    (map-delete active-delegations { delegator: tx-sender })
    (map-set delegate-registry
      { delegate: (get delegate delegation) }
      {
        total-delegators: (- (get total-delegators delegate-data) u1),
        accumulated-weight: (- (get accumulated-weight delegate-data) (get delegation-weight delegation)),
        active-since: (get active-since delegate-data)
      })
    (map-set delegation-history
      { delegator: tx-sender, sequence: current-seq }
      (merge (unwrap-panic (map-get? delegation-history { delegator: tx-sender, sequence: current-seq }))
             { end-block: stacks-block-height }))
    (ok true)
  )
)

(define-read-only (get-delegation (delegator principal))
  (map-get? active-delegations { delegator: delegator })
)

(define-read-only (get-delegate-stats (delegate principal))
  (map-get? delegate-registry { delegate: delegate })
)

(define-read-only (get-delegation-record (delegator principal) (sequence uint))
  (map-get? delegation-history { delegator: delegator, sequence: sequence })
)

(define-read-only (get-total-voting-power (delegate principal))
  (match (map-get? delegate-registry { delegate: delegate })
    stats (get accumulated-weight stats)
    u0
  )
)
