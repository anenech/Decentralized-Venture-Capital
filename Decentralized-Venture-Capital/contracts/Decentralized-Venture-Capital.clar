;; Decentralized Venture Capital (DVC) Smart Contract
;; Community-driven startup funding with transparent voting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_VOTED (err u102))
(define-constant ERR_VOTING_CLOSED (err u103))
(define-constant ERR_INSUFFICIENT_STAKE (err u104))
(define-constant ERR_PROPOSAL_ACTIVE (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_FUNDING_GOAL_NOT_MET (err u107))

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var minimum-stake uint u1000000) ;; 1 STX minimum stake
(define-data-var voting-period uint u1440) ;; blocks (~10 days)

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    founder: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    funding-raised: uint,
    start-block: uint,
    end-block: uint,
    votes-for: uint,
    votes-against: uint,
    status: (string-ascii 20), ;; "active", "funded", "rejected", "completed"
    created-at: uint
  }
)

(define-map member-stakes
  { member: principal }
  { stake-amount: uint, joined-at: uint }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint, voted-at: uint }
)

(define-map funding-contributions
  { proposal-id: uint, contributor: principal }
  { amount: uint, contributed-at: uint }
)

(define-map member-voting-power
  { member: principal }
  { power: uint }
)

;; Private Functions
(define-private (calculate-voting-power (stake-amount uint))
  ;; Voting power = sqrt(stake-amount / minimum-stake) * 100
  (let ((normalized-stake (/ stake-amount (var-get minimum-stake))))
    (if (> normalized-stake u0)
        (+ u100 (* (sqrt normalized-stake) u50))
        u0)))

(define-private (sqrt (n uint))
  ;; Simple integer square root approximation
  (if (<= n u1)
      n
      (let ((x (/ n u2)))
        (if (< (+ (* x x) x) n)
            (+ x u1)
            x))))

;; Public Functions

;; Stake STX to become a voting member
(define-public (stake-tokens (amount uint))
  (let ((existing-stake (map-get? member-stakes { member: tx-sender }))
        (current-stake (match existing-stake
                         some-stake (get stake-amount some-stake)
                         u0)))
    (asserts! (>= amount (var-get minimum-stake)) ERR_INSUFFICIENT_STAKE)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set member-stakes
      { member: tx-sender }
      { 
        stake-amount: (+ current-stake amount),
        joined-at: block-height
      })
    (map-set member-voting-power
      { member: tx-sender }
      { power: (calculate-voting-power (+ current-stake amount)) })
    (ok true)))

;; Withdraw stake (if no active votes)
(define-public (withdraw-stake (amount uint))
  (let ((stake-data (unwrap! (map-get? member-stakes { member: tx-sender }) ERR_NOT_AUTHORIZED))
        (current-stake (get stake-amount stake-data)))
    (asserts! (>= current-stake amount) ERR_INSUFFICIENT_STAKE)
    (asserts! (>= (- current-stake amount) (var-get minimum-stake)) ERR_INSUFFICIENT_STAKE)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set member-stakes
      { member: tx-sender }
      { 
        stake-amount: (- current-stake amount),
        joined-at: (get joined-at stake-data)
      })
    (map-set member-voting-power
      { member: tx-sender }
      { power: (calculate-voting-power (- current-stake amount)) })
    (ok true)))

;; Submit funding proposal
(define-public (submit-proposal (title (string-ascii 100)) (description (string-ascii 500)) (funding-goal uint))
  (let ((proposal-id (var-get next-proposal-id))
        (end-block (+ block-height (var-get voting-period))))
    (asserts! (> funding-goal u0) ERR_INVALID_AMOUNT)
    (map-set proposals
      { proposal-id: proposal-id }
      {
        founder: tx-sender,
        title: title,
        description: description,
        funding-goal: funding-goal,
        funding-raised: u0,
        start-block: block-height,
        end-block: end-block,
        votes-for: u0,
        votes-against: u0,
        status: "active",
        created-at: block-height
      })
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)))

;; Vote on proposal
(define-public (vote (proposal-id uint) (support bool))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        (voter-power (unwrap! (get power (map-get? member-voting-power { member: tx-sender })) ERR_NOT_AUTHORIZED)))
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR_ALREADY_VOTED)
    (asserts! (<= block-height (get end-block proposal)) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status proposal) "active") ERR_VOTING_CLOSED)
    (asserts! (> voter-power u0) ERR_INSUFFICIENT_STAKE)
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: support, voting-power: voter-power, voted-at: block-height })
    
    ;; Update proposal vote counts
    (if support
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { votes-for: (+ (get votes-for proposal) voter-power) }))
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { votes-against: (+ (get votes-against proposal) voter-power) })))
    (ok true)))

;; Contribute funding to approved proposal
(define-public (contribute-funding (proposal-id uint) (amount uint))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND)))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> block-height (get end-block proposal)) ERR_PROPOSAL_ACTIVE)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_VOTING_CLOSED)
    (asserts! (is-eq (get status proposal) "active") ERR_VOTING_CLOSED)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Record contribution
    (let ((existing-contribution (map-get? funding-contributions { proposal-id: proposal-id, contributor: tx-sender }))
          (current-contribution (match existing-contribution
                                  some-contribution (get amount some-contribution)
                                  u0)))
      (map-set funding-contributions
        { proposal-id: proposal-id, contributor: tx-sender }
        { amount: (+ current-contribution amount), contributed-at: block-height }))
    
    ;; Update proposal funding
    (let ((new-funding (+ (get funding-raised proposal) amount)))
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal
          {
            funding-raised: new-funding,
            status: (if (>= new-funding (get funding-goal proposal)) "funded" "active")
          })))
    (ok true)))

;; Release funds to founder (only if funding goal met)
(define-public (release-funds (proposal-id uint))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get founder proposal)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status proposal) "funded") ERR_FUNDING_GOAL_NOT_MET)
    (asserts! (>= (get funding-raised proposal) (get funding-goal proposal)) ERR_FUNDING_GOAL_NOT_MET)
    
    (try! (as-contract (stx-transfer? (get funding-raised proposal) tx-sender (get founder proposal))))
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { status: "completed" }))
    (ok true)))

;; Emergency withdrawal for contributors if proposal fails
(define-public (emergency-withdraw (proposal-id uint))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        (contribution (unwrap! (map-get? funding-contributions { proposal-id: proposal-id, contributor: tx-sender }) ERR_NOT_AUTHORIZED)))
    (asserts! (> block-height (+ (get end-block proposal) u1440)) ERR_PROPOSAL_ACTIVE) ;; 10 days after voting ends
    (asserts! (or (< (get funding-raised proposal) (get funding-goal proposal))
                  (>= (get votes-against proposal) (get votes-for proposal))) ERR_FUNDING_GOAL_NOT_MET)
    
    (try! (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender)))
    (map-delete funding-contributions { proposal-id: proposal-id, contributor: tx-sender })
    (ok true)))

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id }))

(define-read-only (get-member-stake (member principal))
  (map-get? member-stakes { member: member }))

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter }))

(define-read-only (get-contribution (proposal-id uint) (contributor principal))
  (map-get? funding-contributions { proposal-id: proposal-id, contributor: contributor }))

(define-read-only (get-voting-power (member principal))
  (map-get? member-voting-power { member: member }))

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender)))

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id))

(define-read-only (get-minimum-stake)
  (var-get minimum-stake))

(define-read-only (get-voting-period)
  (var-get voting-period))

;; Admin functions (only contract owner)
(define-public (update-minimum-stake (new-minimum uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set minimum-stake new-minimum)
    (ok true)))

(define-public (update-voting-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set voting-period new-period)
    (ok true)))