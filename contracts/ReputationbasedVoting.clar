;; Reputation-based Voting Contract
;; A voting system where voting power is determined by historical participation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-proposal-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-voting-closed (err u103))
(define-constant err-invalid-proposal (err u104))

;; Data Variables
(define-data-var proposal-counter uint u0)

;; Data Maps
;; Track user participation history (number of votes cast)
(define-map user-participation principal uint)

;; Track proposals: proposal-id -> {title, description, votes-for, votes-against, is-active, created-by}
(define-map proposals uint {
  title: (string-ascii 100),
  description: (string-ascii 500),
  votes-for: uint,
  votes-against: uint,
  is-active: bool,
  created-by: principal
})

;; Track who voted on which proposal: {proposal-id, voter} -> {vote-weight, vote-choice}
(define-map votes {proposal-id: uint, voter: principal} {
  vote-weight: uint,
  vote-choice: bool  ;; true for YES, false for NO
})

;; Function 1: Cast a vote with reputation-based weight
;; Users with higher participation history get more voting power
(define-public (cast-vote (proposal-id uint) (vote-choice bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
    (voter tx-sender)
    (participation-count (default-to u0 (map-get? user-participation voter)))
    ;; Calculate voting weight: base weight of 1 + participation bonus
    ;; Every 5 previous votes gives +1 voting power (max cap at 10)
    (vote-weight (if (> (+ u1 (/ participation-count u5)) u10) u10 (+ u1 (/ participation-count u5))))
    (vote-key {proposal-id: proposal-id, voter: voter})
  )
    ;; Ensure proposal is active
    (asserts! (get is-active proposal) err-voting-closed)
    
    ;; Ensure user hasn't already voted on this proposal
    (asserts! (is-none (map-get? votes vote-key)) err-already-voted)
    
    ;; Record the vote with calculated weight
    (map-set votes vote-key {
      vote-weight: vote-weight,
      vote-choice: vote-choice
    })
    
    ;; Update proposal vote counts
    (if vote-choice
      ;; YES vote
      (map-set proposals proposal-id (merge proposal {
        votes-for: (+ (get votes-for proposal) vote-weight)
      }))
      ;; NO vote  
      (map-set proposals proposal-id (merge proposal {
        votes-against: (+ (get votes-against proposal) vote-weight)
      }))
    )
    
    ;; Update user participation count
    (map-set user-participation voter (+ participation-count u1))
    
    (ok {
      vote-weight: vote-weight,
      total-participation: (+ participation-count u1)
    })
  )
)

;; Function 2: Create a new proposal
;; Anyone can create proposals, but their reputation affects initial visibility
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)))
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (creator tx-sender)
    (creator-participation (default-to u0 (map-get? user-participation creator)))
  )
    ;; Validate inputs
    (asserts! (> (len title) u0) err-invalid-proposal)
    (asserts! (> (len description) u0) err-invalid-proposal)
    
    ;; Create the proposal
    (map-set proposals proposal-id {
      title: title,
      description: description,
      votes-for: u0,
      votes-against: u0,
      is-active: true,
      created-by: creator
    })
    
    ;; Update proposal counter
    (var-set proposal-counter proposal-id)
    
    (ok {
      proposal-id: proposal-id,
      creator-reputation: creator-participation
    })
  )
)

;; Read-only functions for querying data

;; Get user's reputation (participation count)
(define-read-only (get-user-reputation (user principal))
  (ok (default-to u0 (map-get? user-participation user)))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (ok (map-get? proposals proposal-id))
)

;; Get user's vote on a specific proposal
(define-read-only (get-user-vote (proposal-id uint) (user principal))
  (ok (map-get? votes {proposal-id: proposal-id, voter: user}))
)

;; Calculate voting power for a user (what they would get if they vote now)
(define-read-only (get-voting-power (user principal))
  (let ((participation (default-to u0 (map-get? user-participation user))))
    (ok (if (> (+ u1 (/ participation u5)) u10) u10 (+ u1 (/ participation u5))))
  )
)