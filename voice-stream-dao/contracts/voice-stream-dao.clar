;; VoiceStream DAO - Decentralized Governance with Quadratic Voting
;; A simple implementation of core DAO functionality

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-ended (err u104))
(define-constant err-proposal-not-ended (err u105))
(define-constant err-insufficient-stake (err u106))

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var min-proposal-stake uint u1000)
(define-data-var voting-period uint u1440) ;; blocks (~10 days)

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-utf8 100),
    description: (string-utf8 500),
    votes-for: uint,
    votes-against: uint,
    end-block: uint,
    executed: bool,
    stake-amount: uint
  }
)

(define-map member-stakes
  { member: principal }
  { 
    stake-amount: uint,
    reputation-score: uint,
    join-block: uint
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  {
    vote-power: uint,
    vote-type: bool, ;; true for yes, false for no
    block-height: uint
  }
)

(define-map member-delegations
  { delegator: principal }
  { delegate: principal }
)

;; Public Functions

;; Stake tokens to join DAO and gain voting power
(define-public (stake-tokens (amount uint))
  (let
    (
      (current-stake (default-to u0 (get stake-amount (map-get? member-stakes { member: tx-sender }))))
      (current-reputation (default-to u0 (get reputation-score (map-get? member-stakes { member: tx-sender }))))
    )
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set member-stakes
      { member: tx-sender }
      {
        stake-amount: (+ current-stake amount),
        reputation-score: current-reputation,
        join-block: block-height
      }
    )
    (ok true)
  )
)

;; Create a new proposal
(define-public (create-proposal (title (string-utf8 100)) (description (string-utf8 500)))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (member-data (unwrap! (map-get? member-stakes { member: tx-sender }) err-unauthorized))
      (stake-amount (get stake-amount member-data))
      (min-stake (var-get min-proposal-stake))
    )
    (asserts! (>= stake-amount min-stake) err-insufficient-stake)
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        votes-for: u0,
        votes-against: u0,
        end-block: (+ block-height (var-get voting-period)),
        executed: false,
        stake-amount: stake-amount
      }
    )
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a proposal with quadratic voting
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (vote-weight uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (member-data (unwrap! (map-get? member-stakes { member: tx-sender }) err-unauthorized))
      (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
      (stake-amount (get stake-amount member-data))
      (reputation-score (get reputation-score member-data))
      ;; Simplified quadratic voting: vote power based on stake tiers + reputation bonus
      (base-power (if (>= stake-amount u10000) u100
                   (if (>= stake-amount u5000) u70
                   (if (>= stake-amount u1000) u50
                   (if (>= stake-amount u500) u30
                   (if (>= stake-amount u100) u20
                   u10))))))
      (total-vote-power (+ base-power (/ reputation-score u10)))
      (actual-vote-power (if (<= vote-weight total-vote-power) vote-weight total-vote-power))
    )
    ;; Check if proposal is still active
    (asserts! (< block-height (get end-block proposal)) err-proposal-ended)
    ;; Check if already voted
    (asserts! (is-none existing-vote) err-already-voted)
    
    ;; Record the vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote-power: actual-vote-power,
        vote-type: vote-for,
        block-height: block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for 
                     (+ (get votes-for proposal) actual-vote-power) 
                     (get votes-for proposal)),
        votes-against: (if vote-for 
                        (get votes-against proposal) 
                        (+ (get votes-against proposal) actual-vote-power))
      })
    )
    
    (ok actual-vote-power)
  )
)

;; Delegate voting power to another member
(define-public (delegate-vote (delegate principal))
  (let
    (
      (delegator-data (unwrap! (map-get? member-stakes { member: tx-sender }) err-unauthorized))
      (delegate-data (unwrap! (map-get? member-stakes { member: delegate }) err-not-found))
    )
    (map-set member-delegations
      { delegator: tx-sender }
      { delegate: delegate }
    )
    (ok true)
  )
)

;; Execute a proposal if it has passed
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (votes-for (get votes-for proposal))
      (votes-against (get votes-against proposal))
    )
    ;; Check if voting period has ended
    (asserts! (>= block-height (get end-block proposal)) err-proposal-not-ended)
    ;; Check if not already executed
    (asserts! (not (get executed proposal)) err-proposal-ended)
    ;; Check if proposal passed (simple majority for now)
    (asserts! (> votes-for votes-against) err-unauthorized)
    
    ;; Mark as executed
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { executed: true })
    )
    
    ;; Update reputation of proposer for successful proposal
    (let
      (
        (proposer (get proposer proposal))
        (proposer-data (unwrap! (map-get? member-stakes { member: proposer }) err-not-found))
        (current-reputation (get reputation-score proposer-data))
      )
      (map-set member-stakes
        { member: proposer }
        (merge proposer-data { reputation-score: (+ current-reputation u10) })
      )
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get member stake information
(define-read-only (get-member-info (member principal))
  (map-get? member-stakes { member: member })
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

;; Get delegation info
(define-read-only (get-delegation (delegator principal))
  (map-get? member-delegations { delegator: delegator })
)

;; Calculate quadratic voting power for a member
(define-read-only (get-voting-power (member principal))
  (match (map-get? member-stakes { member: member })
    member-data 
    (let
      (
        (stake-amount (get stake-amount member-data))
        (reputation-score (get reputation-score member-data))
        ;; Simplified quadratic voting: vote power based on stake tiers + reputation bonus
        (base-power (if (>= stake-amount u10000) u100
                     (if (>= stake-amount u5000) u70
                     (if (>= stake-amount u1000) u50
                     (if (>= stake-amount u500) u30
                     (if (>= stake-amount u100) u20
                     u10))))))
      )
      (some (+ base-power (/ reputation-score u10)))
    )
    none
  )
)

;; Get current proposal ID
(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id)
)

;; Administrative functions (contract owner only)

;; Update minimum proposal stake
(define-public (set-min-proposal-stake (new-stake uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-proposal-stake new-stake)
    (ok true)
  )
)

;; Update voting period
(define-public (set-voting-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set voting-period new-period)
    (ok true)
  )
)