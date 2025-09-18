;; Matrix-Art Smart Contract
;; A revolutionary platform for fractional IP licensing and artwork monetization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ARTWORK-NOT-FOUND (err u101))
(define-constant ERR-LICENSE-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u103))
(define-constant ERR-INVALID-PARAMETERS (err u104))
(define-constant ERR-ARTWORK-EXISTS (err u105))
(define-constant ERR-LICENSE-EXPIRED (err u106))

;; Data Variables
(define-data-var next-artwork-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; License Types
(define-constant LICENSE-COMMERCIAL u1)
(define-constant LICENSE-EDITORIAL u2)
(define-constant LICENSE-PERSONAL u3)
(define-constant LICENSE-DERIVATIVE u4)

;; Data Maps

;; Artwork registry
(define-map artworks
  { artwork-id: uint }
  {
    creator: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    metadata-uri: (string-ascii 128),
    creation-block: uint,
    total-supply: uint,
    base-price: uint,
    is-verified: bool
  }
)

;; Fractional ownership
(define-map ownership-shares
  { artwork-id: uint, owner: principal }
  { shares: uint }
)

;; License registry
(define-map licenses
  { license-id: uint }
  {
    artwork-id: uint,
    licensee: principal,
    license-type: uint,
    price: uint,
    duration-blocks: uint,
    expiry-block: uint,
    geographic-scope: (string-ascii 32),
    commercial-rights: bool,
    is-exclusive: bool,
    is-active: bool
  }
)

;; Artist verification staking
(define-map artist-stakes
  { artist: principal }
  { staked-amount: uint, verification-count: uint, reputation-score: uint }
)

;; Royalty distribution tracking
(define-map royalty-splits
  { artwork-id: uint }
  { creator-percentage: uint, platform-percentage: uint, validator-percentage: uint }
)

;; License usage tracking
(define-map license-usage
  { license-id: uint }
  { usage-count: uint, last-used-block: uint, total-revenue: uint }
)

;; Public Functions

;; Register new artwork
(define-public (register-artwork 
  (title (string-ascii 64))
  (description (string-ascii 256))
  (metadata-uri (string-ascii 128))
  (total-supply uint)
  (base-price uint))
  (let 
    ((artwork-id (var-get next-artwork-id)))
    (asserts! (> total-supply u0) ERR-INVALID-PARAMETERS)
    (asserts! (> base-price u0) ERR-INVALID-PARAMETERS)
    (asserts! (is-none (map-get? artworks { artwork-id: artwork-id })) ERR-ARTWORK-EXISTS)
    
    ;; Register artwork
    (map-set artworks
      { artwork-id: artwork-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        metadata-uri: metadata-uri,
        creation-block: block-height,
        total-supply: total-supply,
        base-price: base-price,
        is-verified: false
      }
    )
    
    ;; Set initial ownership to creator
    (map-set ownership-shares
      { artwork-id: artwork-id, owner: tx-sender }
      { shares: total-supply }
    )
    
    ;; Set default royalty splits
    (map-set royalty-splits
      { artwork-id: artwork-id }
      { creator-percentage: u8000, platform-percentage: u1500, validator-percentage: u500 } ;; 80%, 15%, 5%
    )
    
    ;; Increment artwork ID counter
    (var-set next-artwork-id (+ artwork-id u1))
    (ok artwork-id)
  )
)

;; Purchase fractional ownership shares
(define-public (purchase-shares (artwork-id uint) (shares uint))
  (let 
    ((artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
     (share-price (* (get base-price artwork-data) shares))
     (platform-fee (/ (* share-price (var-get platform-fee-percentage)) u10000))
     (creator-payment (- share-price platform-fee))
     (current-shares (default-to u0 (get shares (map-get? ownership-shares { artwork-id: artwork-id, owner: tx-sender })))))
    
    ;; Transfer payment to creator
    (try! (stx-transfer? creator-payment tx-sender (get creator artwork-data)))
    
    ;; Transfer platform fee
    (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))
    
    ;; Update ownership shares
    (map-set ownership-shares
      { artwork-id: artwork-id, owner: tx-sender }
      { shares: (+ current-shares shares) }
    )
    
    (ok true)
  )
)

;; Create license for artwork usage
(define-public (create-license 
  (artwork-id uint)
  (license-type uint)
  (duration-blocks uint)
  (geographic-scope (string-ascii 32))
  (commercial-rights bool)
  (is-exclusive bool))
  (let 
    ((artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
     (license-id (var-get next-license-id))
     (base-price (get base-price artwork-data))
     (type-multiplier (get-license-type-multiplier license-type))
     (exclusivity-multiplier (if is-exclusive u300 u100)) ;; 3x for exclusive
     (license-price (/ (* (* base-price type-multiplier) exclusivity-multiplier) u100)))
    
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAMETERS)
    (asserts! (<= license-type u4) ERR-INVALID-PARAMETERS)
    
    ;; Process payment
    (try! (process-license-payment artwork-id license-price))
    
    ;; Create license
    (map-set licenses
      { license-id: license-id }
      {
        artwork-id: artwork-id,
        licensee: tx-sender,
        license-type: license-type,
        price: license-price,
        duration-blocks: duration-blocks,
        expiry-block: (+ block-height duration-blocks),
        geographic-scope: geographic-scope,
        commercial-rights: commercial-rights,
        is-exclusive: is-exclusive,
        is-active: true
      }
    )
    
    ;; Initialize license usage tracking
    (map-set license-usage
      { license-id: license-id }
      { usage-count: u0, last-used-block: u0, total-revenue: license-price }
    )
    
    ;; Increment license ID counter
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Stake tokens for artist verification
(define-public (stake-for-verification (amount uint))
  (let 
    ((current-stake (default-to { staked-amount: u0, verification-count: u0, reputation-score: u0 } 
                                (map-get? artist-stakes { artist: tx-sender }))))
    
    (asserts! (> amount u0) ERR-INVALID-PARAMETERS)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update stake record
    (map-set artist-stakes
      { artist: tx-sender }
      {
        staked-amount: (+ (get staked-amount current-stake) amount),
        verification-count: (get verification-count current-stake),
        reputation-score: (get reputation-score current-stake)
      }
    )
    
    (ok true)
  )
)

;; Verify artist (can only be called by staked validators)
(define-public (verify-artist (artist principal))
  (let 
    ((validator-stake (unwrap! (map-get? artist-stakes { artist: tx-sender }) ERR-UNAUTHORIZED))
     (current-artist-stake (default-to { staked-amount: u0, verification-count: u0, reputation-score: u0 } 
                                      (map-get? artist-stakes { artist: artist }))))
    
    (asserts! (>= (get staked-amount validator-stake) u1000000) ERR-UNAUTHORIZED) ;; Minimum 1 STX stake
    
    ;; Update artist reputation
    (map-set artist-stakes
      { artist: artist }
      {
        staked-amount: (get staked-amount current-artist-stake),
        verification-count: (+ (get verification-count current-artist-stake) u1),
        reputation-score: (+ (get reputation-score current-artist-stake) u10)
      }
    )
    
    ;; Update validator's verification count
    (map-set artist-stakes
      { artist: tx-sender }
      {
        staked-amount: (get staked-amount validator-stake),
        verification-count: (+ (get verification-count validator-stake) u1),
        reputation-score: (+ (get reputation-score validator-stake) u5)
      }
    )
    
    (ok true)
  )
)

;; Use license (track usage)
(define-public (use-license (license-id uint))
  (let 
    ((license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR-LICENSE-NOT-FOUND))
     (usage-data (unwrap! (map-get? license-usage { license-id: license-id }) ERR-LICENSE-NOT-FOUND)))
    
    (asserts! (is-eq (get licensee license-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get is-active license-data) ERR-LICENSE-EXPIRED)
    (asserts! (< block-height (get expiry-block license-data)) ERR-LICENSE-EXPIRED)
    
    ;; Update usage tracking
    (map-set license-usage
      { license-id: license-id }
      {
        usage-count: (+ (get usage-count usage-data) u1),
        last-used-block: block-height,
        total-revenue: (get total-revenue usage-data)
      }
    )
    
    (ok true)
  )
)

;; Private Functions

;; Process license payment with royalty distribution
(define-private (process-license-payment (artwork-id uint) (amount uint))
  (let 
    ((artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
     (royalty-data (unwrap! (map-get? royalty-splits { artwork-id: artwork-id }) ERR-ARTWORK-NOT-FOUND))
     (creator-share (/ (* amount (get creator-percentage royalty-data)) u10000))
     (platform-share (/ (* amount (get platform-percentage royalty-data)) u10000))
     (validator-share (/ (* amount (get validator-percentage royalty-data)) u10000)))
    
    ;; Transfer to creator
    (try! (stx-transfer? creator-share tx-sender (get creator artwork-data)))
    
    ;; Transfer platform fee
    (try! (stx-transfer? platform-share tx-sender CONTRACT-OWNER))
    
    ;; Transfer validator reward (for simplicity, to contract owner)
    (try! (stx-transfer? validator-share tx-sender CONTRACT-OWNER))
    
    (ok true)
  )
)

;; Get license type multiplier
(define-private (get-license-type-multiplier (license-type uint))
  (if (is-eq license-type LICENSE-COMMERCIAL)
    u200 ;; 2x for commercial
    (if (is-eq license-type LICENSE-EDITORIAL)
      u150 ;; 1.5x for editorial
      (if (is-eq license-type LICENSE-DERIVATIVE)
        u300 ;; 3x for derivative works
        u100 ;; 1x for personal use
      )
    )
  )
)

;; Read-only Functions

;; Get artwork details
(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

;; Get ownership shares
(define-read-only (get-ownership-shares (artwork-id uint) (owner principal))
  (map-get? ownership-shares { artwork-id: artwork-id, owner: owner })
)

;; Get license details
(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

;; Get artist stake information
(define-read-only (get-artist-stake (artist principal))
  (map-get? artist-stakes { artist: artist })
)

;; Check if license is valid
(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license-data 
      (and 
        (get is-active license-data)
        (< block-height (get expiry-block license-data))
      )
    false
  )
)

;; Get current artwork ID counter
(define-read-only (get-next-artwork-id)
  (var-get next-artwork-id)
)

;; Get current license ID counter
(define-read-only (get-next-license-id)
  (var-get next-license-id)
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)