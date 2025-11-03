;; Asset Registry Contract
;; Manages gaming assets with cross-game compatibility and provenance tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u104))
(define-constant err-asset-locked (err u105))
(define-constant err-already-listed (err u106))

;; Data Variables
(define-data-var asset-nonce uint u0)
(define-data-var total-assets uint u0)
(define-data-var total-trades uint u0)

;; Data Maps
(define-map assets
  { asset-id: uint }
  {
    owner: principal,
    creator: principal,
    name: (string-ascii 100),
    description: (string-utf8 500),
    asset-type: (string-ascii 50),
    rarity: (string-ascii 20),
    metadata-uri: (string-ascii 200),
    game-id: (string-ascii 50),
    compatible-games: (list 10 (string-ascii 50)),
    created-at: uint,
    is-unique: bool,
    edition-number: uint,
    total-editions: uint
  }
)

(define-map asset-provenance
  { asset-id: uint, transfer-id: uint }
  {
    from: principal,
    to: principal,
    timestamp: uint,
    price: uint,
    transfer-type: (string-ascii 20)
  }
)

(define-map asset-transfer-count
  { asset-id: uint }
  { count: uint }
)

(define-map marketplace-listings
  { asset-id: uint }
  {
    seller: principal,
    price: uint,
    listed-at: uint,
    active: bool
  }
)

(define-map rental-listings
  { asset-id: uint }
  {
    owner: principal,
    renter: (optional principal),
    rental-price: uint,
    rental-duration: uint,
    rental-start: uint,
    rental-end: uint,
    active: bool
  }
)

(define-map user-assets
  { owner: principal }
  { asset-ids: (list 100 uint) }
)

(define-map compatibility-standards
  { game-id: (string-ascii 50) }
  {
    name: (string-ascii 100),
    supported-types: (list 20 (string-ascii 50)),
    active: bool
  }
)

(define-map rarity-definitions
  { rarity: (string-ascii 20) }
  {
    multiplier: uint,
    max-supply: uint,
    current-supply: uint
  }
)

;; Read-only functions
(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-asset-owner (asset-id uint))
  (match (map-get? assets { asset-id: asset-id })
    asset-data (ok (get owner asset-data))
    err-not-found
  )
)

(define-read-only (get-marketplace-listing (asset-id uint))
  (map-get? marketplace-listings { asset-id: asset-id })
)

(define-read-only (get-rental-listing (asset-id uint))
  (map-get? rental-listings { asset-id: asset-id })
)

(define-read-only (get-user-assets (owner principal))
  (default-to { asset-ids: (list) } (map-get? user-assets { owner: owner }))
)

(define-read-only (get-platform-stats)
  {
    total-assets: (var-get total-assets),
    total-trades: (var-get total-trades)
  }
)

(define-read-only (is-asset-available (asset-id uint))
  (match (map-get? rental-listings { asset-id: asset-id })
    rental-data (or
      (not (get active rental-data))
      (> stacks-block-height (get rental-end rental-data))
    )
    true
  )
)

;; Private functions
(define-private (add-asset-to-user (owner principal) (asset-id uint))
  (let
    (
      (current-data (get-user-assets owner))
      (current-assets (get asset-ids current-data))
    )
    (map-set user-assets
      { owner: owner }
      { asset-ids: (unwrap-panic (as-max-len? (append current-assets asset-id) u100)) }
    )
  )
)

(define-private (record-transfer
    (asset-id uint)
    (from principal)
    (to principal)
    (price uint)
    (transfer-type (string-ascii 20))
  )
  (let
    (
      (transfer-count-data (default-to { count: u0 } (map-get? asset-transfer-count { asset-id: asset-id })))
      (transfer-id (get count transfer-count-data))
    )
    (map-set asset-provenance
      { asset-id: asset-id, transfer-id: transfer-id }
      {
        from: from,
        to: to,
        timestamp: stacks-block-height,
        price: price,
        transfer-type: transfer-type
      }
    )
    (map-set asset-transfer-count
      { asset-id: asset-id }
      { count: (+ transfer-id u1) }
    )
  )
)

;; Public functions
(define-public (register-asset
    (name (string-ascii 100))
    (description (string-utf8 500))
    (asset-type (string-ascii 50))
    (rarity (string-ascii 20))
    (metadata-uri (string-ascii 200))
    (game-id (string-ascii 50))
    (compatible-games (list 10 (string-ascii 50)))
    (is-unique bool)
    (total-editions uint)
  )
  (let
    (
      (asset-id (+ (var-get asset-nonce) u1))
      (edition-number (if is-unique u1 u0))
    )
    (map-set assets
      { asset-id: asset-id }
      {
        owner: tx-sender,
        creator: tx-sender,
        name: name,
        description: description,
        asset-type: asset-type,
        rarity: rarity,
        metadata-uri: metadata-uri,
        game-id: game-id,
        compatible-games: compatible-games,
        created-at: stacks-block-height,
        is-unique: is-unique,
        edition-number: edition-number,
        total-editions: total-editions
      }
    )
    
    (add-asset-to-user tx-sender asset-id)
    (var-set asset-nonce asset-id)
    (var-set total-assets (+ (var-get total-assets) u1))
    (ok asset-id)
  )
)

(define-public (list-for-sale (asset-id uint) (price uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (> price u0) err-invalid-input)
    (asserts! (is-asset-available asset-id) err-asset-locked)
    
    (map-set marketplace-listings
      { asset-id: asset-id }
      {
        seller: tx-sender,
        price: price,
        listed-at: stacks-block-height,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (buy-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
      (listing-data (unwrap! (map-get? marketplace-listings { asset-id: asset-id }) err-not-found))
    )
    (asserts! (get active listing-data) err-not-found)
    (asserts! (not (is-eq tx-sender (get seller listing-data))) err-unauthorized)
    
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { owner: tx-sender })
    )
    
    (map-set marketplace-listings
      { asset-id: asset-id }
      (merge listing-data { active: false })
    )
    
    (record-transfer asset-id (get seller listing-data) tx-sender (get price listing-data) "sale")
    (var-set total-trades (+ (var-get total-trades) u1))
    (ok true)
  )
)

(define-public (list-for-rent (asset-id uint) (rental-price uint) (rental-duration uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (> rental-price u0) err-invalid-input)
    (asserts! (> rental-duration u0) err-invalid-input)
    
    (map-set rental-listings
      { asset-id: asset-id }
      {
        owner: tx-sender,
        renter: none,
        rental-price: rental-price,
        rental-duration: rental-duration,
        rental-start: u0,
        rental-end: u0,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (rent-asset (asset-id uint))
  (let
    (
      (rental-data (unwrap! (map-get? rental-listings { asset-id: asset-id }) err-not-found))
      (rental-end (+ stacks-block-height (get rental-duration rental-data)))
    )
    (asserts! (get active rental-data) err-not-found)
    (asserts! (is-asset-available asset-id) err-asset-locked)
    
    (map-set rental-listings
      { asset-id: asset-id }
      (merge rental-data {
        renter: (some tx-sender),
        rental-start: stacks-block-height,
        rental-end: rental-end
      })
    )
    (ok rental-end)
  )
)

(define-public (transfer-asset (asset-id uint) (recipient principal))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (is-asset-available asset-id) err-asset-locked)
    
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { owner: recipient })
    )
    
    (record-transfer asset-id tx-sender recipient u0 "transfer")
    (ok true)
  )
)

(define-public (register-compatibility-standard
    (game-id (string-ascii 50))
    (name (string-ascii 100))
    (supported-types (list 20 (string-ascii 50)))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set compatibility-standards
      { game-id: game-id }
      {
        name: name,
        supported-types: supported-types,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (define-rarity
    (rarity (string-ascii 20))
    (multiplier uint)
    (max-supply uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set rarity-definitions
      { rarity: rarity }
      {
        multiplier: multiplier,
        max-supply: max-supply,
        current-supply: u0
      }
    )
    (ok true)
  )
)

;; title: asset-registry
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

