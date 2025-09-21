;; Project Proposals Contract
;; Submit and vote on neighborhood beautification project proposals

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-voted (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-insufficient-funds (err u106))

;; Data variables
(define-data-var total-proposals uint u0)
(define-data-var proposal-fee uint u1000000) ;; 1 STX
(define-data-var voting-period uint u1440) ;; blocks
(define-data-var min-votes-required uint u10)

;; Data maps
(define-map project-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 200),
    budget-requested: uint,
    project-type: (string-ascii 50), ;; "park", "mural", "garden", "cleanup", "lighting"
    timeline: (string-ascii 200),
    status: (string-ascii 20), ;; "voting", "approved", "rejected", "in-progress", "completed"
    votes-for: uint,
    votes-against: uint,
    total-voters: uint,
    created-at: uint,
    voting-ends: uint,
    funds-allocated: uint
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, weight: uint, timestamp: uint }
)

(define-map project-milestones
  { proposal-id: uint, milestone-id: uint }
  {
    description: (string-ascii 300),
    budget-amount: uint,
    completed: bool,
    completion-date: (optional uint),
    verified-by: (optional principal)
  }
)

(define-map community-members
  { member: principal }
  {
    voting-power: uint,
    proposals-submitted: uint,
    votes-cast: uint,
    reputation: uint,
    member-since: uint
  }
)

(define-map project-funding
  { proposal-id: uint }
  {
    total-raised: uint,
    community-contributions: uint,
    municipal-funding: uint,
    private-donations: uint,
    funds-spent: uint
  }
)

;; Public functions

;; Register as community member
(define-public (register-member)
  (let 
    (
      (existing-member (map-get? community-members { member: tx-sender }))
    )
    
    (asserts! (is-none existing-member) err-invalid-data)
    
    (map-set community-members
      { member: tx-sender }
      {
        voting-power: u1,
        proposals-submitted: u0,
        votes-cast: u0,
        reputation: u100,
        member-since: block-height
      }
    )
    
    (ok tx-sender)
  )
)

;; Submit project proposal
(define-public (submit-proposal 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (location (string-ascii 200))
    (budget-requested uint)
    (project-type (string-ascii 50))
    (timeline (string-ascii 200))
  )
  (let 
    (
      (proposal-id (+ (var-get total-proposals) u1))
      (member-info (default-to
        { voting-power: u0, proposals-submitted: u0, votes-cast: u0, reputation: u0, member-since: u0 }
        (map-get? community-members { member: tx-sender })
      ))
      (voting-ends (+ block-height (var-get voting-period)))
    )
    
    (asserts! (> (len title) u0) err-invalid-data)
    (asserts! (> (len description) u0) err-invalid-data)
    (asserts! (> budget-requested u0) err-invalid-data)
    
    ;; Pay proposal fee
    (try! (stx-transfer? (var-get proposal-fee) tx-sender contract-owner))
    
    ;; Create proposal
    (map-set project-proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        location: location,
        budget-requested: budget-requested,
        project-type: project-type,
        timeline: timeline,
        status: "voting",
        votes-for: u0,
        votes-against: u0,
        total-voters: u0,
        created-at: block-height,
        voting-ends: voting-ends,
        funds-allocated: u0
      }
    )
    
    ;; Initialize funding tracking
    (map-set project-funding
      { proposal-id: proposal-id }
      {
        total-raised: u0,
        community-contributions: u0,
        municipal-funding: u0,
        private-donations: u0,
        funds-spent: u0
      }
    )
    
    ;; Update member statistics
    (map-set community-members
      { member: tx-sender }
      (merge member-info {
        proposals-submitted: (+ (get proposals-submitted member-info) u1)
      })
    )
    
    (var-set total-proposals proposal-id)
    (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let 
    (
      (proposal-info (unwrap! (map-get? project-proposals { proposal-id: proposal-id }) err-not-found))
      (member-info (unwrap! (map-get? community-members { member: tx-sender }) err-not-found))
      (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
      (vote-weight (get voting-power member-info))
    )
    
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (is-eq (get status proposal-info) "voting") err-voting-closed)
    (asserts! (<= block-height (get voting-ends proposal-info)) err-voting-closed)
    
    ;; Record vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, weight: vote-weight, timestamp: block-height }
    )
    
    ;; Update proposal vote counts
    (map-set project-proposals
      { proposal-id: proposal-id }
      (merge proposal-info {
        votes-for: (if vote-for 
                     (+ (get votes-for proposal-info) vote-weight)
                     (get votes-for proposal-info)),
        votes-against: (if vote-for 
                         (get votes-against proposal-info)
                         (+ (get votes-against proposal-info) vote-weight)),
        total-voters: (+ (get total-voters proposal-info) u1)
      })
    )
    
    ;; Update member statistics
    (map-set community-members
      { member: tx-sender }
      (merge member-info {
        votes-cast: (+ (get votes-cast member-info) u1)
      })
    )
    
    (ok vote-weight)
  )
)

;; Finalize proposal voting
(define-public (finalize-proposal (proposal-id uint))
  (let 
    (
      (proposal-info (unwrap! (map-get? project-proposals { proposal-id: proposal-id }) err-not-found))
      (votes-for (get votes-for proposal-info))
      (votes-against (get votes-against proposal-info))
      (total-voters (get total-voters proposal-info))
    )
    
    (asserts! (is-eq (get status proposal-info) "voting") err-invalid-data)
    (asserts! (> block-height (get voting-ends proposal-info)) err-voting-closed)
    (asserts! (>= total-voters (var-get min-votes-required)) err-insufficient-funds)
    
    ;; Determine outcome
    (let 
      (
        (approved (> votes-for votes-against))
        (new-status (if approved "approved" "rejected"))
      )
      
      (map-set project-proposals
        { proposal-id: proposal-id }
        (merge proposal-info { status: new-status })
      )
      
      (ok approved)
    )
  )
)

;; Fund approved project
(define-public (fund-project (proposal-id uint) (amount uint) (funding-type (string-ascii 20)))
  (let 
    (
      (proposal-info (unwrap! (map-get? project-proposals { proposal-id: proposal-id }) err-not-found))
      (funding-info (default-to
        { total-raised: u0, community-contributions: u0, municipal-funding: u0, private-donations: u0, funds-spent: u0 }
        (map-get? project-funding { proposal-id: proposal-id })
      ))
    )
    
    (asserts! (is-eq (get status proposal-info) "approved") err-invalid-data)
    (asserts! (> amount u0) err-invalid-data)
    
    ;; Transfer funding
    (try! (stx-transfer? amount tx-sender contract-owner))
    
    ;; Update funding tracking
    (map-set project-funding
      { proposal-id: proposal-id }
      (merge funding-info {
        total-raised: (+ (get total-raised funding-info) amount),
        community-contributions: (if (is-eq funding-type "community")
                                   (+ (get community-contributions funding-info) amount)
                                   (get community-contributions funding-info)),
        municipal-funding: (if (is-eq funding-type "municipal")
                             (+ (get municipal-funding funding-info) amount)
                             (get municipal-funding funding-info)),
        private-donations: (if (is-eq funding-type "private")
                             (+ (get private-donations funding-info) amount)
                             (get private-donations funding-info))
      })
    )
    
    (ok amount)
  )
)

;; Add project milestone
(define-public (add-milestone 
    (proposal-id uint)
    (milestone-id uint)
    (description (string-ascii 300))
    (budget-amount uint)
  )
  (let 
    (
      (proposal-info (unwrap! (map-get? project-proposals { proposal-id: proposal-id }) err-not-found))
    )
    
    (asserts! (or 
                (is-eq tx-sender (get proposer proposal-info))
                (is-eq tx-sender contract-owner)
              ) err-unauthorized)
    
    (map-set project-milestones
      { proposal-id: proposal-id, milestone-id: milestone-id }
      {
        description: description,
        budget-amount: budget-amount,
        completed: false,
        completion-date: none,
        verified-by: none
      }
    )
    
    (ok milestone-id)
  )
)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? project-proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-member-info (member principal))
  (map-get? community-members { member: member })
)

(define-read-only (get-project-funding (proposal-id uint))
  (map-get? project-funding { proposal-id: proposal-id })
)

(define-read-only (get-milestone (proposal-id uint) (milestone-id uint))
  (map-get? project-milestones { proposal-id: proposal-id, milestone-id: milestone-id })
)

(define-read-only (get-total-proposals)
  (var-get total-proposals)
)

(define-read-only (is-voting-active (proposal-id uint))
  (match (map-get? project-proposals { proposal-id: proposal-id })
    proposal (and (is-eq (get status proposal) "voting")
                  (<= block-height (get voting-ends proposal)))
    false
  )
)


;; title: project-proposals
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

