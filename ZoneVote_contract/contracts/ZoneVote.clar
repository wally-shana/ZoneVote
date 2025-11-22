;; title: ZoneVote
;; version: 1.0.0
;; summary: Municipal governance contract for zoning decisions and urban development approvals
;; description: This contract enables transparent voting on land-use changes with public comment periods

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-closed (err u103))
(define-constant err-proposal-active (err u104))
(define-constant err-comment-period-active (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-invalid-status (err u107))

;; Proposal status constants
(define-constant status-comment-period u1)
(define-constant status-voting u2)
(define-constant status-approved u3)
(define-constant status-rejected u4)
(define-constant status-cancelled u5)

;; data vars
(define-data-var proposal-nonce uint u0)

;; data maps
(define-map proposals
  { proposal-id: uint }
  {
    title: (string-ascii 256),
    description: (string-utf8 1024),
    location: (string-ascii 256),
    proposer: principal,
    created-at: uint,
    comment-end-block: uint,
    voting-end-block: uint,
    status: uint,
    votes-for: uint,
    votes-against: uint,
    quorum-required: uint
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool,
    voted-at: uint
  }
)

(define-map comments
  { proposal-id: uint, commenter: principal, comment-id: uint }
  {
    comment: (string-utf8 512),
    timestamp: uint
  }
)

(define-map proposal-comment-count
  { proposal-id: uint }
  { count: uint }
)

;; read only functions
(define-read-only (get-proposal (proposal-id uint))
  (ok (map-get? proposals { proposal-id: proposal-id }))
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (ok (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (get-comment (proposal-id uint) (commenter principal) (comment-id uint))
  (ok (map-get? comments { proposal-id: proposal-id, commenter: commenter, comment-id: comment-id }))
)

(define-read-only (get-comment-count (proposal-id uint))
  (ok (default-to { count: u0 } (map-get? proposal-comment-count { proposal-id: proposal-id })))
)

(define-read-only (get-proposal-nonce)
  (ok (var-get proposal-nonce))
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (get-proposal-status (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal (ok (get status proposal))
    err-not-found
  )
)

(define-read-only (get-vote-tally (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal (ok {
      votes-for: (get votes-for proposal),
      votes-against: (get votes-against proposal),
      total-votes: (+ (get votes-for proposal) (get votes-against proposal)),
      quorum-required: (get quorum-required proposal)
    })
    err-not-found
  )
)

(define-read-only (is-proposal-in-voting-period (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal (and
      (is-eq (get status proposal) status-voting)
      (<= stacks-block-height (get voting-end-block proposal))
    )
    false
  )
)

;; public functions
(define-public (create-proposal
    (title (string-ascii 256))
    (description (string-utf8 1024))
    (location (string-ascii 256))
    (comment-period-blocks uint)
    (voting-period-blocks uint)
    (quorum-required uint))
  (let
    (
      (proposal-id (var-get proposal-nonce))
      (comment-end (+ stacks-block-height comment-period-blocks))
      (voting-end (+ comment-end voting-period-blocks))
    )
    (map-set proposals
      { proposal-id: proposal-id }
      {
        title: title,
        description: description,
        location: location,
        proposer: tx-sender,
        created-at: stacks-block-height,
        comment-end-block: comment-end,
        voting-end-block: voting-end,
        status: status-comment-period,
        votes-for: u0,
        votes-against: u0,
        quorum-required: quorum-required
      }
    )
    (map-set proposal-comment-count
      { proposal-id: proposal-id }
      { count: u0 }
    )
    (var-set proposal-nonce (+ proposal-id u1))
    (ok proposal-id)
  )
)

(define-public (submit-comment (proposal-id uint) (comment (string-utf8 512)))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (comment-count-data (default-to { count: u0 } (map-get? proposal-comment-count { proposal-id: proposal-id })))
      (comment-id (get count comment-count-data))
    )
    (asserts! (is-eq (get status proposal) status-comment-period) err-proposal-closed)
    (asserts! (<= stacks-block-height (get comment-end-block proposal)) err-proposal-closed)
    (map-set comments
      { proposal-id: proposal-id, commenter: tx-sender, comment-id: comment-id }
      {
        comment: comment,
        timestamp: stacks-block-height
      }
    )
    (map-set proposal-comment-count
      { proposal-id: proposal-id }
      { count: (+ comment-id u1) }
    )
    (ok comment-id)
  )
)

(define-public (open-voting (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) err-unauthorized)
    (asserts! (is-eq (get status proposal) status-comment-period) err-invalid-status)
    (asserts! (> stacks-block-height (get comment-end-block proposal)) err-comment-period-active)
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { status: status-voting })
    )
    (ok true)
  )
)

(define-public (cast-vote (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
    )
    (asserts! (is-proposal-in-voting-period proposal-id) err-proposal-closed)
    (asserts! (not (has-voted proposal-id tx-sender)) err-already-voted)
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: vote-for,
        voted-at: stacks-block-height
      }
    )
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) u1) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) u1))
      })
    )
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
      (quorum-met (>= total-votes (get quorum-required proposal)))
      (votes-for (get votes-for proposal))
      (votes-against (get votes-against proposal))
      (approved (and quorum-met (> votes-for votes-against)))
    )
    (asserts! (is-eq (get status proposal) status-voting) err-invalid-status)
    (asserts! (> stacks-block-height (get voting-end-block proposal)) err-proposal-active)
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        status: (if approved status-approved status-rejected)
      })
    )
    (ok approved)
  )
)

(define-public (cancel-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) err-unauthorized)
    (asserts! (or
      (is-eq (get status proposal) status-comment-period)
      (is-eq (get status proposal) status-voting))
      err-invalid-status)
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { status: status-cancelled })
    )
    (ok true)
  )
)
