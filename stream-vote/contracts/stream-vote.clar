;; StreamVote - Decentralized Governance Platform
;; Implements quadratic voting, liquid democracy, and reputation-based governance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-proposal-closed (err u105))
(define-constant err-proposal-active (err u106))
(define-constant err-insufficient-balance (err u107))
(define-constant err-invalid-percentage (err u108))

;; Data Variables
(define-data-var proposal-nonce uint u0)
(define-data-var min-proposal-threshold uint u1000)
(define-data-var voting-period uint u1440)

;; Proposal Status
(define-constant status-active u1)
(define-constant status-passed u2)
(define-constant status-rejected u3)
(define-constant status-executed u4)

;; Data Maps

;; Proposals with quadratic voting
(define-map proposals
  { proposal-id: uint }
  {
    creator: principal,
    title: (string-ascii 256),
    description: (string-utf8 1024),
    funding-requested: uint,
    start-block: uint,
    end-block: uint,
    status: uint,
    total-votes-for: uint,
    total-votes-against: uint,
    execution-milestones: uint,
    completed-milestones: uint
  }
)

;; Voter participation tracking
(define-map votes
  { proposal-id: uint, voter: principal }
  {
    votes-for: uint,
    votes-against: uint,
    vote-weight: uint,
    block-height: uint
  }
)

;; Reputation system
(define-map member-reputation
  { member: principal }
  {
    base-reputation: uint,
    expertise-score: uint,
    accuracy-score: uint,
    participation-count: uint,
    last-activity: uint,
    delegated-voting-power: uint
  }
)

;; Token balances for governance
(define-map token-balances
  { owner: principal }
  { balance: uint }
)

;; Liquid democracy delegation
(define-map vote-delegation
  { delegator: principal }
  { delegate: principal, expires-at: uint }
)

;; Budget allocation for participatory budgeting
(define-map budget-allocations
  { proposal-id: uint, allocator: principal }
  { percentage: uint }
)

;; Milestone tracking
(define-map proposal-milestones
  { proposal-id: uint, milestone-id: uint }
  {
    description: (string-utf8 512),
    funding-amount: uint,
    completed: bool,
    verified-by: (optional principal)
  }
)

;; Treasury tracking
(define-data-var treasury-balance uint u0)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-reputation (member principal))
  (default-to 
    { base-reputation: u100, expertise-score: u0, accuracy-score: u100, 
      participation-count: u0, last-activity: u0, delegated-voting-power: u0 }
    (map-get? member-reputation { member: member })
  )
)

(define-read-only (get-token-balance (owner principal))
  (default-to u0 
    (get balance (map-get? token-balances { owner: owner }))
  )
)

(define-read-only (get-delegation (delegator principal))
  (map-get? vote-delegation { delegator: delegator })
)

(define-read-only (get-budget-allocation (proposal-id uint) (allocator principal))
  (map-get? budget-allocations { proposal-id: proposal-id, allocator: allocator })
)

(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

(define-read-only (get-milestone (proposal-id uint) (milestone-id uint))
  (map-get? proposal-milestones { proposal-id: proposal-id, milestone-id: milestone-id })
)

;; Simplified quadratic voting calculation using lookup table approach
(define-read-only (calculate-quadratic-vote (token-amount uint))
  (if (<= token-amount u0) u0
  (if (<= token-amount u1) u1
  (if (<= token-amount u4) u2
  (if (<= token-amount u9) u3
  (if (<= token-amount u16) u4
  (if (<= token-amount u25) u5
  (if (<= token-amount u36) u6
  (if (<= token-amount u49) u7
  (if (<= token-amount u64) u8
  (if (<= token-amount u81) u9
  (if (<= token-amount u100) u10
  (if (<= token-amount u121) u11
  (if (<= token-amount u144) u12
  (if (<= token-amount u169) u13
  (if (<= token-amount u196) u14
  (if (<= token-amount u225) u15
  (if (<= token-amount u256) u16
  (if (<= token-amount u289) u17
  (if (<= token-amount u324) u18
  (if (<= token-amount u361) u19
  (if (<= token-amount u400) u20
  (if (<= token-amount u625) u25
  (if (<= token-amount u900) u30
  (if (<= token-amount u1600) u40
  (if (<= token-amount u2500) u50
  (if (<= token-amount u10000) u100
  (if (<= token-amount u40000) u200
  (if (<= token-amount u90000) u300
  u500
  ))))))))))))))))))))))))))))
)

(define-read-only (calculate-voting-power (voter principal))
  (let
    (
      (balance (get-token-balance voter))
      (reputation (get-reputation voter))
      (base-power (calculate-quadratic-vote balance))
      (rep-multiplier (+ u100 (get expertise-score reputation)))
      (last-act (get last-activity reputation))
      (blocks-since (if (> block-height last-act) (- block-height last-act) u0))
      (temporal-decay (if (< blocks-since u1440) u100
                       (if (> blocks-since u14400) u50
                       (if (> (- u100 (/ (* (- blocks-since u1440) u50) u12960)) u0)
                         (- u100 (/ (* (- blocks-since u1440) u50) u12960))
                         u0))))
    )
    (/ (* base-power rep-multiplier temporal-decay) u10000)
  )
)

;; Private helper function
(define-private (update-member-activity (member principal))
  (let
    ((reputation (get-reputation member)))
    (map-set member-reputation
      { member: member }
      (merge reputation {
        last-activity: block-height,
        participation-count: (+ (get participation-count reputation) u1)
      })
    )
  )
)

;; Public functions

(define-public (mint-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    (let
      ((current-balance (get-token-balance recipient)))
      (map-set token-balances
        { owner: recipient }
        { balance: (+ current-balance amount) }
      )
      (ok true)
    )
  )
)

(define-public (initialize-reputation)
  (begin
    (map-set member-reputation
      { member: tx-sender }
      {
        base-reputation: u100,
        expertise-score: u0,
        accuracy-score: u100,
        participation-count: u0,
        last-activity: block-height,
        delegated-voting-power: u0
      }
    )
    (ok true)
  )
)

(define-public (create-proposal 
    (title (string-ascii 256)) 
    (description (string-utf8 1024))
    (funding-requested uint)
    (milestones uint))
  (let
    (
      (proposal-id (+ (var-get proposal-nonce) u1))
      (creator-balance (get-token-balance tx-sender))
    )
    (asserts! (>= creator-balance (var-get min-proposal-threshold)) err-insufficient-balance)
    (asserts! (> funding-requested u0) err-invalid-amount)
    (map-set proposals
      { proposal-id: proposal-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        funding-requested: funding-requested,
        start-block: block-height,
        end-block: (+ block-height (var-get voting-period)),
        status: status-active,
        total-votes-for: u0,
        total-votes-against: u0,
        execution-milestones: milestones,
        completed-milestones: u0
      }
    )
    (var-set proposal-nonce proposal-id)
    (update-member-activity tx-sender)
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (token-amount uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-not-found))
      (voter-balance (get-token-balance tx-sender))
      (reputation (get-reputation tx-sender))
      (base-power (calculate-quadratic-vote token-amount))
      (rep-multiplier (+ u100 (get expertise-score reputation)))
      (last-act (get last-activity reputation))
      (blocks-since (if (> block-height last-act) (- block-height last-act) u0))
      (temporal-decay (if (< blocks-since u1440) u100
                       (if (> blocks-since u14400) u50
                       (if (> (- u100 (/ (* (- blocks-since u1440) u50) u12960)) u0)
                         (- u100 (/ (* (- blocks-since u1440) u50) u12960))
                         u0))))
      (quadratic-weight (/ (* base-power rep-multiplier temporal-decay) u10000))
    )
    (asserts! (is-eq (get status proposal) status-active) err-proposal-closed)
    (asserts! (<= block-height (get end-block proposal)) err-proposal-closed)
    (asserts! (<= token-amount voter-balance) err-insufficient-balance)
    
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        votes-for: (if vote-for token-amount u0),
        votes-against: (if vote-for u0 token-amount),
        vote-weight: quadratic-weight,
        block-height: block-height
      }
    )
    
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        total-votes-for: (if vote-for 
          (+ (get total-votes-for proposal) quadratic-weight)
          (get total-votes-for proposal)),
        total-votes-against: (if vote-for 
          (get total-votes-against proposal)
          (+ (get total-votes-against proposal) quadratic-weight))
      })
    )
    
    (update-member-activity tx-sender)
    (ok true)
  )
)

(define-public (delegate-vote (delegate principal) (duration uint))
  (begin
    (asserts! (not (is-eq tx-sender delegate)) err-unauthorized)
    (map-set vote-delegation
      { delegator: tx-sender }
      { delegate: delegate, expires-at: (+ block-height duration) }
    )
    (ok true)
  )
)

(define-public (allocate-budget (proposal-id uint) (percentage uint))
  (let
    ((proposal (unwrap! (get-proposal proposal-id) err-not-found)))
    (asserts! (is-eq (get status proposal) status-active) err-proposal-closed)
    (asserts! (<= percentage u10000) err-invalid-percentage)
    (map-set budget-allocations
      { proposal-id: proposal-id, allocator: tx-sender }
      { percentage: percentage }
    )
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-not-found))
    )
    (asserts! (> block-height (get end-block proposal)) err-proposal-active)
    (asserts! (is-eq (get status proposal) status-active) err-proposal-closed)
    
    (let
      (
        (votes-for (get total-votes-for proposal))
        (votes-against (get total-votes-against proposal))
        (new-status (if (> votes-for votes-against) status-passed status-rejected))
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { status: new-status })
      )
      (ok new-status)
    )
  )
)

(define-public (add-milestone 
    (proposal-id uint) 
    (milestone-id uint)
    (description (string-utf8 512))
    (funding-amount uint))
  (let
    ((proposal (unwrap! (get-proposal proposal-id) err-not-found)))
    (asserts! (is-eq tx-sender (get creator proposal)) err-unauthorized)
    (map-set proposal-milestones
      { proposal-id: proposal-id, milestone-id: milestone-id }
      {
        description: description,
        funding-amount: funding-amount,
        completed: false,
        verified-by: none
      }
    )
    (ok true)
  )
)

(define-public (verify-milestone (proposal-id uint) (milestone-id uint))
  (let
    (
      (milestone (unwrap! (map-get? proposal-milestones 
        { proposal-id: proposal-id, milestone-id: milestone-id }) err-not-found))
      (reputation (get-reputation tx-sender))
    )
    (asserts! (>= (get expertise-score reputation) u50) err-unauthorized)
    (map-set proposal-milestones
      { proposal-id: proposal-id, milestone-id: milestone-id }
      (merge milestone { 
        completed: true,
        verified-by: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (update-reputation (member principal) (expertise-delta int) (accuracy-delta int))
  (let
    ((reputation (get-reputation member)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set member-reputation
      { member: member }
      (merge reputation {
        expertise-score: (if (> expertise-delta 0)
          (+ (get expertise-score reputation) (to-uint expertise-delta))
          (if (> (get expertise-score reputation) (to-uint (* expertise-delta -1)))
            (- (get expertise-score reputation) (to-uint (* expertise-delta -1)))
            u0
          )
        ),
        accuracy-score: (if (> accuracy-delta 0)
          (+ (get accuracy-score reputation) (to-uint accuracy-delta))
          (if (> (get accuracy-score reputation) (to-uint (* accuracy-delta -1)))
            (- (get accuracy-score reputation) (to-uint (* accuracy-delta -1)))
            u0
          )
        )
      })
    )
    (ok true)
  )
)

(define-public (deposit-to-treasury (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok true)
  )
)

(define-public (set-voting-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set voting-period new-period)
    (ok true)
  )
)

(define-public (set-min-proposal-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-proposal-threshold new-threshold)
    (ok true)
  )
)