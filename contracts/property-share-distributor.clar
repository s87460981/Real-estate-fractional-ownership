;; Property Share Distributor Smart Contract
;; Issues fractional shares, distributes rental income proportionally, manages voting rights,
;; and handles share transfers for tokenized real estate

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INSUFFICIENT_SHARES (err u103))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u104))
(define-constant ERR_ALREADY_VOTED (err u105))
(define-constant ERR_VOTING_CLOSED (err u106))

;; Data Variables
(define-data-var property-nonce uint u0)
(define-data-var proposal-nonce uint u0)

;; Data Maps
(define-map properties
  { property-id: uint }
  {
    address: (string-ascii 200),
    total-value: uint,
    total-shares: uint,
    issued-shares: uint,
    share-price: uint,
    monthly-income: uint,
    owner: principal,
    is-active: bool
  }
)

(define-map share-balances
  { property-id: uint, investor: principal }
  { shares: uint }
)

(define-map income-distributions
  { property-id: uint, distribution-id: uint }
  {
    total-amount: uint,
    distributed-at: uint,
    per-share-amount: uint
  }
)

(define-map investor-withdrawals
  { property-id: uint, investor: principal }
  {
    total-withdrawn: uint,
    last-withdrawal: uint
  }
)

(define-map proposals
  { proposal-id: uint }
  {
    property-id: uint,
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    created-at: uint,
    voting-ends: uint,
    executed: bool,
    approved: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, shares: uint }
)

(define-map property-stats
  { property-id: uint }
  {
    total-income: uint,
    total-distributed: uint,
    investor-count: uint,
    distribution-count: uint
  }
)

;; Private Functions

(define-private (calculate-share-amount (property-id uint) (investor principal))
  (default-to u0
    (get shares (map-get? share-balances { property-id: property-id, investor: investor }))
  )
)

;; Public Functions

;; Register a property
(define-public (register-property
  (address (string-ascii 200))
  (total-value uint)
  (total-shares uint)
  (share-price uint)
)
  (let
    (
      (property-id (+ (var-get property-nonce) u1))
    )
    (asserts! (> total-value u0) ERR_INVALID_AMOUNT)
    (asserts! (> total-shares u0) ERR_INVALID_AMOUNT)
    (asserts! (> share-price u0) ERR_INVALID_AMOUNT)
    
    (map-set properties
      { property-id: property-id }
      {
        address: address,
        total-value: total-value,
        total-shares: total-shares,
        issued-shares: u0,
        share-price: share-price,
        monthly-income: u0,
        owner: tx-sender,
        is-active: true
      }
    )
    
    (map-set property-stats
      { property-id: property-id }
      {
        total-income: u0,
        total-distributed: u0,
        investor-count: u0,
        distribution-count: u0
      }
    )
    
    (var-set property-nonce property-id)
    (ok property-id)
  )
)

;; Purchase shares
(define-public (purchase-shares (property-id uint) (num-shares uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (cost (* num-shares (get share-price property)))
      (current-shares (calculate-share-amount property-id tx-sender))
      (stats (unwrap! (map-get? property-stats { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (get is-active property) ERR_UNAUTHORIZED)
    (asserts! (<= (+ (get issued-shares property) num-shares) (get total-shares property)) ERR_INSUFFICIENT_SHARES)
    (asserts! (> num-shares u0) ERR_INVALID_AMOUNT)
    
    ;; Transfer payment
    (try! (stx-transfer? cost tx-sender (get owner property)))
    
    ;; Update share balance
    (map-set share-balances
      { property-id: property-id, investor: tx-sender }
      { shares: (+ current-shares num-shares) }
    )
    
    ;; Update property
    (map-set properties
      { property-id: property-id }
      (merge property { issued-shares: (+ (get issued-shares property) num-shares) })
    )
    
    ;; Update investor count if new
    (if (is-eq current-shares u0)
      (map-set property-stats
        { property-id: property-id }
        (merge stats { investor-count: (+ (get investor-count stats) u1) })
      )
      true
    )
    
    (ok num-shares)
  )
)

;; Distribute rental income
(define-public (distribute-income (property-id uint) (amount uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (stats (unwrap! (map-get? property-stats { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (distribution-id (+ (get distribution-count stats) u1))
      (per-share (/ amount (get issued-shares property)))
    )
    (asserts! (is-eq tx-sender (get owner property)) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> (get issued-shares property) u0) ERR_INVALID_AMOUNT)
    
    ;; Record distribution
    (map-set income-distributions
      { property-id: property-id, distribution-id: distribution-id }
      {
        total-amount: amount,
        distributed-at: stacks-block-height,
        per-share-amount: per-share
      }
    )
    
    ;; Update stats
    (map-set property-stats
      { property-id: property-id }
      (merge stats {
        total-income: (+ (get total-income stats) amount),
        total-distributed: (+ (get total-distributed stats) amount),
        distribution-count: distribution-id
      })
    )
    
    (map-set properties
      { property-id: property-id }
      (merge property { monthly-income: amount })
    )
    
    (ok distribution-id)
  )
)

;; Withdraw income
(define-public (withdraw-income (property-id uint) (distribution-id uint))
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (distribution (unwrap! (map-get? income-distributions { property-id: property-id, distribution-id: distribution-id }) ERR_PROPERTY_NOT_FOUND))
      (shares (calculate-share-amount property-id tx-sender))
      (payout (* shares (get per-share-amount distribution)))
      (withdrawals (default-to
        { total-withdrawn: u0, last-withdrawal: u0 }
        (map-get? investor-withdrawals { property-id: property-id, investor: tx-sender })
      ))
    )
    (asserts! (> shares u0) ERR_UNAUTHORIZED)
    (asserts! (> payout u0) ERR_INVALID_AMOUNT)
    
    ;; Transfer payout
    (try! (stx-transfer? payout (get owner property) tx-sender))
    
    ;; Update withdrawal record
    (map-set investor-withdrawals
      { property-id: property-id, investor: tx-sender }
      {
        total-withdrawn: (+ (get total-withdrawn withdrawals) payout),
        last-withdrawal: stacks-block-height
      }
    )
    
    (ok payout)
  )
)

;; Transfer shares
(define-public (transfer-shares (property-id uint) (recipient principal) (num-shares uint))
  (let
    (
      (sender-shares (calculate-share-amount property-id tx-sender))
      (recipient-shares (calculate-share-amount property-id recipient))
    )
    (asserts! (>= sender-shares num-shares) ERR_INSUFFICIENT_SHARES)
    (asserts! (> num-shares u0) ERR_INVALID_AMOUNT)
    
    ;; Update sender
    (map-set share-balances
      { property-id: property-id, investor: tx-sender }
      { shares: (- sender-shares num-shares) }
    )
    
    ;; Update recipient
    (map-set share-balances
      { property-id: property-id, investor: recipient }
      { shares: (+ recipient-shares num-shares) }
    )
    
    (ok num-shares)
  )
)

;; Create proposal
(define-public (create-proposal
  (property-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (voting-period uint)
)
  (let
    (
      (proposal-id (+ (var-get proposal-nonce) u1))
      (shares (calculate-share-amount property-id tx-sender))
    )
    (asserts! (> shares u0) ERR_UNAUTHORIZED)
    (asserts! (> voting-period u0) ERR_INVALID_AMOUNT)
    
    (map-set proposals
      { proposal-id: proposal-id }
      {
        property-id: property-id,
        proposer: tx-sender,
        title: title,
        description: description,
        votes-for: u0,
        votes-against: u0,
        total-votes: u0,
        created-at: stacks-block-height,
        voting-ends: (+ stacks-block-height voting-period),
        executed: false,
        approved: false
      }
    )
    
    (var-set proposal-nonce proposal-id)
    (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
      (shares (calculate-share-amount (get property-id proposal) tx-sender))
    )
    (asserts! (> shares u0) ERR_UNAUTHORIZED)
    (asserts! (<= stacks-block-height (get voting-ends proposal)) ERR_VOTING_CLOSED)
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR_ALREADY_VOTED)
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, shares: shares }
    )
    
    ;; Update proposal
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) shares) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) shares)),
        total-votes: (+ (get total-votes proposal) shares)
      })
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-share-balance (property-id uint) (investor principal))
  (ok (calculate-share-amount property-id investor))
)

(define-read-only (get-property-stats (property-id uint))
  (map-get? property-stats { property-id: property-id })
)

(define-read-only (get-distribution (property-id uint) (distribution-id uint))
  (map-get? income-distributions { property-id: property-id, distribution-id: distribution-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-property-count)
  (var-get property-nonce)
)

;; title: property-share-distributor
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

