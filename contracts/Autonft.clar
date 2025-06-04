
(define-non-fungible-token vehicle-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-listing-not-found (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-vehicle-not-found (err u104))
(define-constant err-already-registered (err u105))
(define-constant err-invalid-price (err u106))

(define-data-var last-token-id uint u0)

(define-map vehicle-data
  uint
  {
    vin: (string-ascii 17),
    make: (string-ascii 50),
    model: (string-ascii 50),
    year: uint,
    color: (string-ascii 20),
    mileage: uint,
    registration-date: uint
  }
)

(define-map vehicle-history
  uint
  (list 10 {
    previous-owner: principal,
    transfer-date: uint,
    transfer-price: uint
  })
)

(define-map vin-to-token-id (string-ascii 17) uint)

(define-map vehicle-listings
  uint
  {
    seller: principal,
    price: uint,
    listed-at: uint
  }
)

(define-map authorized-dealers principal bool)

(define-public (register-vehicle (vin (string-ascii 17)) (make (string-ascii 50)) (model (string-ascii 50)) (year uint) (color (string-ascii 20)) (mileage uint))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
    )
    (asserts! (is-none (map-get? vin-to-token-id vin)) err-already-registered)
    (try! (nft-mint? vehicle-nft token-id tx-sender))
    (map-set vehicle-data token-id {
      vin: vin,
      make: make,
      model: model,
      year: year,
      color: color,
      mileage: mileage,
      registration-date: stacks-block-height
    })
    (map-set vin-to-token-id vin token-id)
    (var-set last-token-id token-id)
    (ok token-id)
  )
)

(define-public (transfer-vehicle (token-id uint) (recipient principal))
  (let
    (
      (current-owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
      (current-history (default-to (list) (map-get? vehicle-history token-id)))
    )
    (asserts! (is-eq tx-sender current-owner) err-not-token-owner)
    (try! (nft-transfer? vehicle-nft token-id tx-sender recipient))
    (map-set vehicle-history token-id 
      (unwrap! (as-max-len? 
        (append current-history {
          previous-owner: tx-sender,
          transfer-date: stacks-block-height,
          transfer-price: u0
        }) u10) (err u999)))
    (ok true)
  )
)

(define-public (list-vehicle-for-sale (token-id uint) (price uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (> price u0) err-invalid-price)
    (map-set vehicle-listings token-id {
      seller: tx-sender,
      price: price,
      listed-at: stacks-block-height
    })
    (ok true)
  )
)

(define-public (buy-vehicle (token-id uint))
  (let
    (
      (listing (unwrap! (map-get? vehicle-listings token-id) err-listing-not-found))
      (seller (get seller listing))
      (price (get price listing))
      (current-history (default-to (list) (map-get? vehicle-history token-id)))
    )
    (asserts! (>= (stx-get-balance tx-sender) price) err-insufficient-funds)
    (try! (stx-transfer? price tx-sender seller))
    (try! (nft-transfer? vehicle-nft token-id seller tx-sender))
    (map-delete vehicle-listings token-id)
    (map-set vehicle-history token-id 
      (unwrap! (as-max-len? 
        (append current-history {
          previous-owner: seller,
          transfer-date: stacks-block-height,
          transfer-price: price
        }) u10) (err u999)))
    (ok true)
  )
)

(define-public (cancel-listing (token-id uint))
  (let
    (
      (listing (unwrap! (map-get? vehicle-listings token-id) err-listing-not-found))
      (seller (get seller listing))
    )
    (asserts! (is-eq tx-sender seller) err-not-token-owner)
    (map-delete vehicle-listings token-id)
    (ok true)
  )
)

(define-public (update-mileage (token-id uint) (new-mileage uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
      (vehicle-info (unwrap! (map-get? vehicle-data token-id) err-vehicle-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (map-set vehicle-data token-id (merge vehicle-info { mileage: new-mileage }))
    (ok true)
  )
)

(define-public (authorize-dealer (dealer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-dealers dealer true)
    (ok true)
  )
)

(define-public (revoke-dealer (dealer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-delete authorized-dealers dealer)
    (ok true)
  )
)

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
  (ok none)
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? vehicle-nft token-id))
)

(define-read-only (get-vehicle-data (token-id uint))
  (ok (map-get? vehicle-data token-id))
)

(define-read-only (get-vehicle-by-vin (vin (string-ascii 17)))
  (match (map-get? vin-to-token-id vin)
    token-id (ok (map-get? vehicle-data token-id))
    (ok none)
  )
)

(define-read-only (get-vehicle-history (token-id uint))
  (ok (map-get? vehicle-history token-id))
)

(define-read-only (get-vehicle-listing (token-id uint))
  (ok (map-get? vehicle-listings token-id))
)

(define-read-only (is-authorized-dealer (dealer principal))
  (default-to false (map-get? authorized-dealers dealer))
)

(define-read-only (verify-ownership (token-id uint) (claimed-owner principal))
  (match (nft-get-owner? vehicle-nft token-id)
    actual-owner (ok (is-eq actual-owner claimed-owner))
    (ok false)
  )
)