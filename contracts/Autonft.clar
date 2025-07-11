
(define-non-fungible-token vehicle-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-listing-not-found (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-vehicle-not-found (err u104))
(define-constant err-already-registered (err u105))
(define-constant err-invalid-price (err u106))
(define-constant err-vehicle-not-available (err u107))
(define-constant err-rental-not-found (err u108))
(define-constant err-rental-not-active (err u109))
(define-constant err-rental-already-active (err u110))
(define-constant err-rental-period-invalid (err u111))
(define-constant err-deposit-insufficient (err u112))
(define-constant err-rental-expired (err u113))
(define-constant err-not-renter (err u114))
(define-constant err-not-rental-owner (err u115))

(define-data-var last-token-id uint u0)
(define-data-var last-rental-id uint u0)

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

(define-map vehicle-rental-status
  uint
  {
    is-available: bool,
    current-rental-id: (optional uint),
    daily-rate: uint,
    deposit-required: uint,
    max-rental-days: uint
  }
)

(define-map rental-agreements
  uint
  {
    vehicle-id: uint,
    renter: principal,
    owner: principal,
    start-block: uint,
    end-block: uint,
    daily-rate: uint,
    total-cost: uint,
    deposit-paid: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map active-rentals-by-vehicle uint uint)
(define-map user-active-rentals principal (list 10 uint))
(define-map rental-payments
  uint
  {
    total-paid: uint,
    deposit-returned: bool,
    payment-history: (list 10 {
      amount: uint,
      payment-date: uint,
      payment-type: (string-ascii 20)
    })
  }
)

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

(define-public (enable-rental (token-id uint) (daily-rate uint) (deposit-required uint) (max-rental-days uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (> daily-rate u0) err-invalid-price)
    (asserts! (> max-rental-days u0) err-rental-period-invalid)
    (asserts! (is-none (map-get? vehicle-listings token-id)) err-vehicle-not-available)
    (map-set vehicle-rental-status token-id {
      is-available: true,
      current-rental-id: none,
      daily-rate: daily-rate,
      deposit-required: deposit-required,
      max-rental-days: max-rental-days
    })
    (ok true)
  )
)

(define-public (disable-rental (token-id uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
      (rental-status (map-get? vehicle-rental-status token-id))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (is-some rental-status) err-vehicle-not-available)
    (asserts! (is-none (get current-rental-id (unwrap-panic rental-status))) err-rental-already-active)
    (map-delete vehicle-rental-status token-id)
    (ok true)
  )
)

(define-public (create-rental (token-id uint) (rental-days uint))
  (let
    (
      (rental-status (unwrap! (map-get? vehicle-rental-status token-id) err-vehicle-not-available))
      (owner (unwrap! (nft-get-owner? vehicle-nft token-id) err-vehicle-not-found))
      (rental-id (+ (var-get last-rental-id) u1))
      (daily-rate (get daily-rate rental-status))
      (deposit-required (get deposit-required rental-status))
      (max-days (get max-rental-days rental-status))
      (total-cost (+ (* daily-rate rental-days) deposit-required))
      (end-block (+ stacks-block-height (* rental-days u144)))
      (current-user-rentals (default-to (list) (map-get? user-active-rentals tx-sender)))
    )
    (asserts! (not (is-eq tx-sender owner)) err-not-token-owner)
    (asserts! (get is-available rental-status) err-vehicle-not-available)
    (asserts! (is-none (get current-rental-id rental-status)) err-rental-already-active)
    (asserts! (<= rental-days max-days) err-rental-period-invalid)
    (asserts! (> rental-days u0) err-rental-period-invalid)
    (asserts! (>= (stx-get-balance tx-sender) total-cost) err-insufficient-funds)
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    (map-set rental-agreements rental-id {
      vehicle-id: token-id,
      renter: tx-sender,
      owner: owner,
      start-block: stacks-block-height,
      end-block: end-block,
      daily-rate: daily-rate,
      total-cost: total-cost,
      deposit-paid: deposit-required,
      status: "active",
      created-at: stacks-block-height
    })
    (map-set active-rentals-by-vehicle token-id rental-id)
    (map-set vehicle-rental-status token-id (merge rental-status {
      is-available: false,
      current-rental-id: (some rental-id)
    }))
    (map-set user-active-rentals tx-sender 
      (unwrap! (as-max-len? (append current-user-rentals rental-id) u10) (err u999)))
    (map-set rental-payments rental-id {
      total-paid: total-cost,
      deposit-returned: false,
      payment-history: (list {
        amount: total-cost,
        payment-date: stacks-block-height,
        payment-type: "rental-payment"
      })
    })
    (var-set last-rental-id rental-id)
    (ok rental-id)
  )
)

(define-public (end-rental (rental-id uint))
  (let
    (
      (rental (unwrap! (map-get? rental-agreements rental-id) err-rental-not-found))
      (renter (get renter rental))
      (owner (get owner rental))
      (vehicle-id (get vehicle-id rental))
      (deposit-paid (get deposit-paid rental))
      (rental-status (unwrap! (map-get? vehicle-rental-status vehicle-id) err-vehicle-not-available))
      (payment-info (unwrap! (map-get? rental-payments rental-id) err-rental-not-found))
    )
    (asserts! (or (is-eq tx-sender renter) (is-eq tx-sender owner)) err-not-renter)
    (asserts! (is-eq (get status rental) "active") err-rental-not-active)
    (asserts! (or (>= stacks-block-height (get end-block rental)) (is-eq tx-sender owner)) err-rental-not-active)
    
    (map-set rental-agreements rental-id (merge rental {
      status: "completed"
    }))
    (map-delete active-rentals-by-vehicle vehicle-id)
    (map-set vehicle-rental-status vehicle-id (merge rental-status {
      is-available: true,
      current-rental-id: none
    }))
    
    (if (and (> deposit-paid u0) (not (get deposit-returned payment-info)))
      (begin
        (try! (as-contract (stx-transfer? deposit-paid tx-sender renter)))
        (map-set rental-payments rental-id (merge payment-info {
          deposit-returned: true,
          payment-history: (unwrap! (as-max-len? 
            (append (get payment-history payment-info) {
              amount: deposit-paid,
              payment-date: stacks-block-height,
              payment-type: "deposit-return"
            }) u10) (err u999))
        }))
      )
      true
    )
    (ok true)
  )
)

(define-public (extend-rental (rental-id uint) (additional-days uint))
  (let
    (
      (rental (unwrap! (map-get? rental-agreements rental-id) err-rental-not-found))
      (renter (get renter rental))
      (daily-rate (get daily-rate rental))
      (current-end-block (get end-block rental))
      (extension-cost (* daily-rate additional-days))
      (new-end-block (+ current-end-block (* additional-days u144)))
      (payment-info (unwrap! (map-get? rental-payments rental-id) err-rental-not-found))
    )
    (asserts! (is-eq tx-sender renter) err-not-renter)
    (asserts! (is-eq (get status rental) "active") err-rental-not-active)
    (asserts! (< stacks-block-height current-end-block) err-rental-expired)
    (asserts! (> additional-days u0) err-rental-period-invalid)
    (asserts! (>= (stx-get-balance tx-sender) extension-cost) err-insufficient-funds)
    
    (try! (stx-transfer? extension-cost tx-sender (get owner rental)))
    (map-set rental-agreements rental-id (merge rental {
      end-block: new-end-block,
      total-cost: (+ (get total-cost rental) extension-cost)
    }))
    (map-set rental-payments rental-id (merge payment-info {
      total-paid: (+ (get total-paid payment-info) extension-cost),
      payment-history: (unwrap! (as-max-len? 
        (append (get payment-history payment-info) {
          amount: extension-cost,
          payment-date: stacks-block-height,
          payment-type: "extension-payment"
        }) u10) (err u999))
    }))
    (ok true)
  )
)

(define-public (cancel-rental (rental-id uint))
  (let
    (
      (rental (unwrap! (map-get? rental-agreements rental-id) err-rental-not-found))
      (renter (get renter rental))
      (owner (get owner rental))
      (vehicle-id (get vehicle-id rental))
      (total-cost (get total-cost rental))
      (deposit-paid (get deposit-paid rental))
      (rental-status (unwrap! (map-get? vehicle-rental-status vehicle-id) err-vehicle-not-available))
      (payment-info (unwrap! (map-get? rental-payments rental-id) err-rental-not-found))
      (cancellation-fee (/ total-cost u10))
      (refund-amount (- total-cost cancellation-fee))
    )
    (asserts! (is-eq tx-sender renter) err-not-renter)
    (asserts! (is-eq (get status rental) "active") err-rental-not-active)
    (asserts! (< stacks-block-height (get start-block rental)) err-rental-not-active)
    
    (map-set rental-agreements rental-id (merge rental {
      status: "cancelled"
    }))
    (map-delete active-rentals-by-vehicle vehicle-id)
    (map-set vehicle-rental-status vehicle-id (merge rental-status {
      is-available: true,
      current-rental-id: none
    }))
    
    (try! (as-contract (stx-transfer? cancellation-fee tx-sender owner)))
    (try! (as-contract (stx-transfer? refund-amount tx-sender renter)))
    
    (map-set rental-payments rental-id (merge payment-info {
      deposit-returned: true,
      payment-history: (unwrap! (as-max-len? 
        (append (get payment-history payment-info) {
          amount: refund-amount,
          payment-date: stacks-block-height,
          payment-type: "cancellation-refund"
        }) u10) (err u999))
    }))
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

(define-read-only (get-rental-status (token-id uint))
  (ok (map-get? vehicle-rental-status token-id))
)

(define-read-only (get-rental-agreement (rental-id uint))
  (ok (map-get? rental-agreements rental-id))
)

(define-read-only (get-active-rental-by-vehicle (token-id uint))
  (ok (map-get? active-rentals-by-vehicle token-id))
)

(define-read-only (get-user-active-rentals (user principal))
  (ok (map-get? user-active-rentals user))
)

(define-read-only (get-rental-payments (rental-id uint))
  (ok (map-get? rental-payments rental-id))
)

(define-read-only (get-last-rental-id)
  (ok (var-get last-rental-id))
)

(define-read-only (is-vehicle-available-for-rental (token-id uint))
  (match (map-get? vehicle-rental-status token-id)
    rental-status (ok (and (get is-available rental-status) (is-none (get current-rental-id rental-status))))
    (ok false)
  )
)

(define-read-only (calculate-rental-cost (token-id uint) (days uint))
  (match (map-get? vehicle-rental-status token-id)
    rental-status 
      (ok (+ (* (get daily-rate rental-status) days) (get deposit-required rental-status)))
    (err err-vehicle-not-available)
  )
)

(define-read-only (get-rental-time-remaining (rental-id uint))
  (match (map-get? rental-agreements rental-id)
    rental
      (if (> (get end-block rental) stacks-block-height)
        (ok (- (get end-block rental) stacks-block-height))
        (ok u0)
      )
    (err err-rental-not-found)
  )
)

(define-read-only (is-rental-expired (rental-id uint))
  (match (map-get? rental-agreements rental-id)
    rental
      (ok (>= stacks-block-height (get end-block rental)))
    (err err-rental-not-found)
  )
)