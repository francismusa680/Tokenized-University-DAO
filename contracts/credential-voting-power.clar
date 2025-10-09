(define-constant ERR_NOT_AUTHORIZED (err u300))
(define-constant ERR_INVALID_MULTIPLIER (err u301))
(define-constant ERR_MULTIPLIER_EXPIRED (err u302))
(define-constant ERR_CERTIFICATE_REQUIRED (err u303))
(define-constant DECAY_BLOCKS u144000)
(define-constant MAX_MULTIPLIER u300)
(define-constant BASE_MULTIPLIER u100)

(define-data-var contract-owner principal tx-sender)

(define-map credential-multipliers
  { credential-type: (string-ascii 30) }
  { multiplier-value: uint, duration-blocks: uint, min-grade: uint }
)

(define-map member-multipliers
  { member: principal }
  { 
    active-multiplier: uint,
    granted-block: uint,
    expiry-block: uint,
    credential-type: (string-ascii 30)
  }
)

(define-map credential-usage-stats
  { credential-type: (string-ascii 30) }
  { total-granted: uint, active-users: uint }
)

(define-public (register-credential-tier 
  (credential-type (string-ascii 30))
  (multiplier-value uint)
  (duration-blocks uint)
  (min-grade uint)
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= multiplier-value BASE_MULTIPLIER) (<= multiplier-value MAX_MULTIPLIER)) ERR_INVALID_MULTIPLIER)
    (map-set credential-multipliers
      { credential-type: credential-type }
      { multiplier-value: multiplier-value, duration-blocks: duration-blocks, min-grade: min-grade }
    )
    (ok true)
  )
)

(define-public (activate-credential-multiplier 
  (certificate-id uint)
  (credential-type (string-ascii 30))
  (achievement-cert-contract principal)
)
  (let
    (
      (tier (unwrap! (map-get? credential-multipliers { credential-type: credential-type }) ERR_INVALID_MULTIPLIER))
      (current-multiplier (map-get? member-multipliers { member: tx-sender }))
    )
    (asserts! (is-none current-multiplier) ERR_NOT_AUTHORIZED)
    (map-set member-multipliers
      { member: tx-sender }
      {
        active-multiplier: (get multiplier-value tier),
        granted-block: stacks-block-height,
        expiry-block: (+ stacks-block-height (get duration-blocks tier)),
        credential-type: credential-type
      }
    )
    (let
      (
        (stats (default-to { total-granted: u0, active-users: u0 } 
                (map-get? credential-usage-stats { credential-type: credential-type })))
      )
      (map-set credential-usage-stats
        { credential-type: credential-type }
        { total-granted: (+ (get total-granted stats) u1), active-users: (+ (get active-users stats) u1) }
      )
    )
    (ok true)
  )
)

(define-read-only (calculate-effective-voting-power (member principal) (base-tokens uint))
  (match (map-get? member-multipliers { member: member })
    multiplier-data
      (if (> stacks-block-height (get expiry-block multiplier-data))
        base-tokens
        (let
          (
            (remaining-blocks (- (get expiry-block multiplier-data) stacks-block-height))
            (total-duration (- (get expiry-block multiplier-data) (get granted-block multiplier-data)))
            (decay-factor (/ (* remaining-blocks u100) total-duration))
            (adjusted-multiplier (+ BASE_MULTIPLIER (/ (* (- (get active-multiplier multiplier-data) BASE_MULTIPLIER) decay-factor) u100)))
          )
          (/ (* base-tokens adjusted-multiplier) BASE_MULTIPLIER)
        )
      )
    base-tokens
  )
)

(define-read-only (get-member-multiplier (member principal))
  (map-get? member-multipliers { member: member })
)

(define-read-only (get-credential-tier (credential-type (string-ascii 30)))
  (map-get? credential-multipliers { credential-type: credential-type })
)

(define-read-only (is-multiplier-active (member principal))
  (match (map-get? member-multipliers { member: member })
    data (<= stacks-block-height (get expiry-block data))
    false
  )
)

(define-read-only (get-credential-stats (credential-type (string-ascii 30)))
  (map-get? credential-usage-stats { credential-type: credential-type })
)