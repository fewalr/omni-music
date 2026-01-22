;; OmniMusic - Music NFT and Royalty Distribution Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-percentage (err u104))

;; Data Variables
(define-data-var platform-fee uint u5) ;; 5% platform fee

;; Data Maps
(define-map music-nfts
  { track-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    total-supply: uint,
    price-per-token: uint,
    active: bool
  }
)

(define-map royalty-splits
  { track-id: uint, stakeholder: principal }
  { percentage: uint } ;; percentage in basis points (100 = 1%)
)

(define-map token-ownership
  { track-id: uint, owner: principal }
  { amount: uint }
)

(define-map streaming-revenue
  { track-id: uint }
  { total-earned: uint, last-distribution: uint }
)

;; Track ID counter
(define-data-var next-track-id uint u1)

;; Public Functions

;; Mint a new music NFT
(define-public (mint-music-nft (title (string-ascii 100)) (supply uint) (price uint))
  (let
    (
      (track-id (var-get next-track-id))
    )
    (asserts! (> supply u0) err-invalid-percentage)
    (map-set music-nfts
      { track-id: track-id }
      {
        creator: tx-sender,
        title: title,
        total-supply: supply,
        price-per-token: price,
        active: true
      }
    )
    (map-set token-ownership
      { track-id: track-id, owner: tx-sender }
      { amount: supply }
    )
    (var-set next-track-id (+ track-id u1))
    (ok track-id)
  )
)

;; Set royalty split for stakeholders
(define-public (set-royalty-split (track-id uint) (stakeholder principal) (percentage uint))
  (let
    (
      (track (unwrap! (map-get? music-nfts { track-id: track-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator track)) err-unauthorized)
    (asserts! (<= percentage u10000) err-invalid-percentage) ;; max 100%
    (ok (map-set royalty-splits
      { track-id: track-id, stakeholder: stakeholder }
      { percentage: percentage }
    ))
  )
)

;; Purchase creator tokens
(define-public (purchase-tokens (track-id uint) (amount uint))
  (let
    (
      (track (unwrap! (map-get? music-nfts { track-id: track-id }) err-not-found))
      (creator (get creator track))
      (price (get price-per-token track))
      (total-cost (* amount price))
      (current-owner-balance (default-to { amount: u0 } 
        (map-get? token-ownership { track-id: track-id, owner: creator })))
    )
    (asserts! (get active track) err-unauthorized)
    (asserts! (>= (get amount current-owner-balance) amount) err-not-found)
    
    ;; Transfer tokens from creator to buyer
    (map-set token-ownership
      { track-id: track-id, owner: creator }
      { amount: (- (get amount current-owner-balance) amount) }
    )
    
    (let
      (
        (buyer-balance (default-to { amount: u0 }
          (map-get? token-ownership { track-id: track-id, owner: tx-sender })))
      )
      (map-set token-ownership
        { track-id: track-id, owner: tx-sender }
        { amount: (+ (get amount buyer-balance) amount) }
      )
    )
    
    (ok true)
  )
)

;; Distribute streaming royalties
(define-public (distribute-royalties (track-id uint) (revenue uint))
  (let
    (
      (track (unwrap! (map-get? music-nfts { track-id: track-id }) err-not-found))
      (platform-cut (/ (* revenue (var-get platform-fee)) u100))
      (distributable (- revenue platform-cut))
    )
    (map-set streaming-revenue
      { track-id: track-id }
      {
        total-earned: (+ revenue (default-to u0 
          (get total-earned (map-get? streaming-revenue { track-id: track-id })))),
        last-distribution: block-height
      }
    )
    (ok distributable)
  )
)

;; Read-only functions

(define-read-only (get-track-info (track-id uint))
  (map-get? music-nfts { track-id: track-id })
)

(define-read-only (get-token-balance (track-id uint) (owner principal))
  (default-to { amount: u0 } 
    (map-get? token-ownership { track-id: track-id, owner: owner }))
)

(define-read-only (get-royalty-split (track-id uint) (stakeholder principal))
  (map-get? royalty-splits { track-id: track-id, stakeholder: stakeholder })
)

(define-read-only (get-streaming-stats (track-id uint))
  (map-get? streaming-revenue { track-id: track-id })
)

;; Admin functions

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-percentage) ;; max 20% fee
    (ok (var-set platform-fee new-fee))
  )
)