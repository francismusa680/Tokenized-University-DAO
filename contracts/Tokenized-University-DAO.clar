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
(define-constant REWARD_PROPOSAL_CREATION u10)
(define-constant REWARD_VOTING_PARTICIPATION u5)
(define-constant REWARD_MILESTONE_ACHIEVEMENT u50)
(define-constant ERR_NO_REWARDS_AVAILABLE (err u109))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u110))

(define-constant ERR_AMENDMENT_NOT_FOUND (err u111))
(define-constant ERR_INVALID_AMENDMENT (err u112))
(define-constant ERR_AMENDMENT_VOTING_ENDED (err u113))
(define-constant MIN_AMENDMENT_SUPPORT u50)

(define-data-var next-amendment-id uint u1)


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

(define-map member-rewards
  { member: principal }
  { 
    total-earned: uint,
    total-claimed: uint,
    proposals-created: uint,
    votes-cast: uint,
    last-activity-block: uint
  }
)

(define-map reward-milestones
  { member: principal, milestone-type: (string-ascii 20) }
  { achieved: bool, reward-amount: uint }
)

(define-data-var reward-pool uint u1000)

(define-public (claim-rewards)
  (let
    (
      (member-data (default-to 
        { total-earned: u0, total-claimed: u0, proposals-created: u0, votes-cast: u0, last-activity-block: u0 }
        (map-get? member-rewards { member: tx-sender })
      ))
      (available-rewards (- (get total-earned member-data) (get total-claimed member-data)))
    )
    (asserts! (> available-rewards u0) ERR_NO_REWARDS_AVAILABLE)
    (asserts! (>= (var-get reward-pool) available-rewards) ERR_INSUFFICIENT_TOKENS)
    
    (try! (ft-mint? university-token available-rewards tx-sender))
    (var-set reward-pool (- (var-get reward-pool) available-rewards))
    (var-set total-supply (+ (var-get total-supply) available-rewards))
    
    (map-set member-rewards
      { member: tx-sender }
      (merge member-data { total-claimed: (get total-earned member-data) })
    )
    
    (ok available-rewards)
  )
)

(define-private (award-proposal-reward (member principal))
  (let
    (
      (current-data (default-to 
        { total-earned: u0, total-claimed: u0, proposals-created: u0, votes-cast: u0, last-activity-block: u0 }
        (map-get? member-rewards { member: member })
      ))
    )
    (map-set member-rewards
      { member: member }
      {
        total-earned: (+ (get total-earned current-data) REWARD_PROPOSAL_CREATION),
        total-claimed: (get total-claimed current-data),
        proposals-created: (+ (get proposals-created current-data) u1),
        votes-cast: (get votes-cast current-data),
        last-activity-block: stacks-block-height
      }
    )
    (check-and-award-milestone member "active-proposer")
  )
)

(define-private (award-voting-reward (member principal))
  (let
    (
      (current-data (default-to 
        { total-earned: u0, total-claimed: u0, proposals-created: u0, votes-cast: u0, last-activity-block: u0 }
        (map-get? member-rewards { member: member })
      ))
    )
    (map-set member-rewards
      { member: member }
      {
        total-earned: (+ (get total-earned current-data) REWARD_VOTING_PARTICIPATION),
        total-claimed: (get total-claimed current-data),
        proposals-created: (get proposals-created current-data),
        votes-cast: (+ (get votes-cast current-data) u1),
        last-activity-block: stacks-block-height
      }
    )
    (check-and-award-milestone member "active-voter")
  )
)

(define-private (check-and-award-milestone (member principal) (milestone-type (string-ascii 20)))
  (let
    (
      (member-data (unwrap-panic (map-get? member-rewards { member: member })))
      (milestone-key { member: member, milestone-type: milestone-type })
      (existing-milestone (map-get? reward-milestones milestone-key))
    )
    (if (is-none existing-milestone)
      (if (or 
            (and (is-eq milestone-type "active-proposer") (>= (get proposals-created member-data) u5))
            (and (is-eq milestone-type "active-voter") (>= (get votes-cast member-data) u10))
          )
        (begin
          (map-set reward-milestones
            milestone-key
            { achieved: true, reward-amount: REWARD_MILESTONE_ACHIEVEMENT }
          )
          (map-set member-rewards
            { member: member }
            (merge member-data { total-earned: (+ (get total-earned member-data) REWARD_MILESTONE_ACHIEVEMENT) })
          )
          true
        )
        true
      )
      true
    )
  )
)

(define-read-only (get-member-rewards (member principal))
  (map-get? member-rewards { member: member })
)

(define-read-only (get-available-rewards (member principal))
  (match (map-get? member-rewards { member: member })
    data (- (get total-earned data) (get total-claimed data))
    u0
  )
)

(define-read-only (get-reward-pool-balance)
  (var-get reward-pool)
)

(define-map proposal-amendments
  { proposal-id: uint, amendment-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    proposed-changes: (string-ascii 400),
    proposer: principal,
    support-votes: uint,
    created-block: uint,
    status: (string-ascii 10)
  }
)

(define-map amendment-votes
  { proposal-id: uint, amendment-id: uint, voter: principal }
  { supported: bool, vote-weight: uint }
)

(define-public (propose-amendment 
  (proposal-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (proposed-changes (string-ascii 400))
)
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
      (amendment-id (var-get next-amendment-id))
      (voter-balance (ft-get-balance university-token tx-sender))
    )
    (asserts! (> voter-balance u0) ERR_NOT_AUTHORIZED)
    (asserts! (<= stacks-block-height (get end-block proposal)) ERR_VOTING_ENDED)
    (asserts! (> (len title) u0) ERR_INVALID_AMENDMENT)
    (asserts! (> (len proposed-changes) u0) ERR_INVALID_AMENDMENT)
    
    (map-set proposal-amendments
      { proposal-id: proposal-id, amendment-id: amendment-id }
      {
        title: title,
        description: description,
        proposed-changes: proposed-changes,
        proposer: tx-sender,
        support-votes: u0,
        created-block: stacks-block-height,
        status: "active"
      }
    )
    
    (var-set next-amendment-id (+ amendment-id u1))
    (ok amendment-id)
  )
)

(define-public (vote-on-amendment 
  (proposal-id uint)
  (amendment-id uint)
  (support bool)
  (vote-weight uint)
)
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
      (amendment (unwrap! (map-get? proposal-amendments { proposal-id: proposal-id, amendment-id: amendment-id }) ERR_AMENDMENT_NOT_FOUND))
      (voter-balance (ft-get-balance university-token tx-sender))
      (existing-vote (map-get? amendment-votes { proposal-id: proposal-id, amendment-id: amendment-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (<= stacks-block-height (get end-block proposal)) ERR_AMENDMENT_VOTING_ENDED)
    (asserts! (<= vote-weight voter-balance) ERR_INSUFFICIENT_TOKENS)
    (asserts! (> vote-weight u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq (get status amendment) "active") ERR_AMENDMENT_VOTING_ENDED)
    
    (map-set amendment-votes
      { proposal-id: proposal-id, amendment-id: amendment-id, voter: tx-sender }
      { supported: support, vote-weight: vote-weight }
    )
    
    (if support
      (map-set proposal-amendments
        { proposal-id: proposal-id, amendment-id: amendment-id }
        (merge amendment { support-votes: (+ (get support-votes amendment) vote-weight) })
      )
      true
    )
    
    (ok true)
  )
)

(define-read-only (get-amendment (proposal-id uint) (amendment-id uint))
  (map-get? proposal-amendments { proposal-id: proposal-id, amendment-id: amendment-id })
)

(define-read-only (get-amendment-vote (proposal-id uint) (amendment-id uint) (voter principal))
  (map-get? amendment-votes { proposal-id: proposal-id, amendment-id: amendment-id, voter: voter })
)

(define-read-only (is-amendment-approved (proposal-id uint) (amendment-id uint))
  (match (map-get? proposal-amendments { proposal-id: proposal-id, amendment-id: amendment-id })
    amendment (>= (get support-votes amendment) MIN_AMENDMENT_SUPPORT)
    false
  )
)