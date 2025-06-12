(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_PROPOSAL (err u101))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u102))
(define-constant ERR_VOTING_ENDED (err u103))
(define-constant ERR_VOTING_ACTIVE (err u104))
(define-constant ERR_ALREADY_VOTED (err u105))
(define-constant ERR_INSUFFICIENT_TOKENS (err u106))
(define-constant ERR_INVALID_AMOUNT (err u107))
(define-constant ERR_PROPOSAL_NOT_PASSED (err u108))

(define-fungible-token university-token)

(define-data-var next-proposal-id uint u1)
(define-data-var total-supply uint u0)

(define-map proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    budget-amount: uint,
    proposer: principal,
    start-block: uint,
    end-block: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    proposal-type: (string-ascii 20)
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, amount: uint }
)

(define-map member-roles
  { member: principal }
  { role: (string-ascii 20), voting-power: uint }
)

(define-map budget-allocations
  { department: (string-ascii 50) }
  { allocated-amount: uint, spent-amount: uint }
)

(define-public (initialize-dao (initial-members (list 10 principal)) (initial-amounts (list 10 uint)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (try! (mint-initial-tokens initial-members initial-amounts))
    (ok true)
  )
)

(define-private (mint-initial-tokens (members (list 10 principal)) (amounts (list 10 uint)))
  (fold mint-to-member (zip members amounts) (ok u0))
)

(define-private (mint-to-member (member-data { member: principal, amount: uint }) (prev-result (response uint uint)))
  (match prev-result
    success (begin
      (try! (ft-mint? university-token (get amount member-data) (get member member-data)))
      (map-set member-roles 
        { member: (get member member-data) }
        { role: "student", voting-power: (get amount member-data) }
      )
      (var-set total-supply (+ (var-get total-supply) (get amount member-data)))
      (ok (+ success (get amount member-data)))
    )
    error (err error)
  )
)

(define-private (zip (list-a (list 10 principal)) (list-b (list 10 uint)))
  (map create-pair list-a list-b)
)

(define-private (create-pair (a principal) (b uint))
  { member: a, amount: b }
)

(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (budget-amount uint)
  (voting-duration uint)
  (proposal-type (string-ascii 20))
)
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height voting-duration))
    )
    (asserts! (> (ft-get-balance university-token tx-sender) u0) ERR_NOT_AUTHORIZED)
    (asserts! (> (len title) u0) ERR_INVALID_PROPOSAL)
    (asserts! (> voting-duration u0) ERR_INVALID_PROPOSAL)
    
    (map-set proposals
      { proposal-id: proposal-id }
      {
        title: title,
        description: description,
        budget-amount: budget-amount,
        proposer: tx-sender,
        start-block: start-block,
        end-block: end-block,
        votes-for: u0,
        votes-against: u0,
        executed: false,
        proposal-type: proposal-type
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (token-amount uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
      (voter-balance (ft-get-balance university-token tx-sender))
      (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (<= stacks-block-height (get end-block proposal)) ERR_VOTING_ENDED)
    (asserts! (>= stacks-block-height (get start-block proposal)) ERR_VOTING_ACTIVE)
    (asserts! (<= token-amount voter-balance) ERR_INSUFFICIENT_TOKENS)
    (asserts! (> token-amount u0) ERR_INVALID_AMOUNT)
    
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, amount: token-amount }
    )
    
    (if vote-for
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) token-amount) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) token-amount) })
      )
    )
    
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    )
    (asserts! (> stacks-block-height (get end-block proposal)) ERR_VOTING_ACTIVE)
    (asserts! (not (get executed proposal)) ERR_PROPOSAL_NOT_PASSED)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_PROPOSAL_NOT_PASSED)
    
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { executed: true })
    )
    
    (if (> (get budget-amount proposal) u0)
      (allocate-budget (get proposal-type proposal) (get budget-amount proposal))
      (ok true)
    )
  )
)

(define-private (allocate-budget (department (string-ascii 20)) (amount uint))
  (let
    (
      (current-allocation (default-to 
        { allocated-amount: u0, spent-amount: u0 }
        (map-get? budget-allocations { department: department })
      ))
    )
    (map-set budget-allocations
      { department: department }
      {
        allocated-amount: (+ (get allocated-amount current-allocation) amount),
        spent-amount: (get spent-amount current-allocation)
      }
    )
    (ok true)
  )
)

(define-public (delegate-tokens (delegate-to principal) (amount uint))
  (begin
    (asserts! (>= (ft-get-balance university-token tx-sender) amount) ERR_INSUFFICIENT_TOKENS)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (ft-transfer? university-token amount tx-sender delegate-to))
    
    (let
      (
        (current-role (default-to 
          { role: "student", voting-power: u0 }
          (map-get? member-roles { member: delegate-to })
        ))
      )
      (map-set member-roles
        { member: delegate-to }
        {
          role: (get role current-role),
          voting-power: (+ (get voting-power current-role) amount)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (set-member-role (member principal) (role (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (let
      (
        (current-data (default-to 
          { role: "student", voting-power: u0 }
          (map-get? member-roles { member: member })
        ))
      )
      (map-set member-roles
        { member: member }
        {
          role: role,
          voting-power: (get voting-power current-data)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (spend-budget (department (string-ascii 50)) (amount uint))
  (let
    (
      (allocation (unwrap! (map-get? budget-allocations { department: department }) ERR_PROPOSAL_NOT_FOUND))
      (available (- (get allocated-amount allocation) (get spent-amount allocation)))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= amount available) ERR_INSUFFICIENT_TOKENS)
    
    (map-set budget-allocations
      { department: department }
      {
        allocated-amount: (get allocated-amount allocation),
        spent-amount: (+ (get spent-amount allocation) amount)
      }
    )
    
    (ok true)
  )
)

(define-public (mint-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (ft-mint? university-token amount recipient))
    (var-set total-supply (+ (var-get total-supply) amount))
    
    (let
      (
        (current-role (default-to 
          { role: "student", voting-power: u0 }
          (map-get? member-roles { member: recipient })
        ))
      )
      (map-set member-roles
        { member: recipient }
        {
          role: (get role current-role),
          voting-power: (+ (get voting-power current-role) amount)
        }
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-member-info (member principal))
  (map-get? member-roles { member: member })
)

(define-read-only (get-budget-allocation (department (string-ascii 50)))
  (map-get? budget-allocations { department: department })
)

(define-read-only (get-token-balance (account principal))
  (ft-get-balance university-token account)
)

(define-read-only (get-total-supply)
  (var-get total-supply)
)

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id)
)

(define-read-only (is-proposal-passed (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal (> (get votes-for proposal) (get votes-against proposal))
    false
  )
)

(define-read-only (get-available-budget (department (string-ascii 50)))
  (match (map-get? budget-allocations { department: department })
    allocation (- (get allocated-amount allocation) (get spent-amount allocation))
    u0
  )
)

(define-read-only (get-proposal-status (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal 
      (if (get executed proposal)
        "executed"
        (if (> stacks-block-height (get end-block proposal))
          (if (> (get votes-for proposal) (get votes-against proposal))
            "passed"
            "rejected"
          )
          "active"
        )
      )
    "not-found"
  )
)
