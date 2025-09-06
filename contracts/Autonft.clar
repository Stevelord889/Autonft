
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
(define-constant err-service-provider-not-found (err u116))
(define-constant err-not-authorized-provider (err u117))
(define-constant err-maintenance-not-found (err u118))
(define-constant err-invalid-service-type (err u119))
(define-constant err-maintenance-already-exists (err u120))
(define-constant err-invalid-cost (err u121))
(define-constant err-provider-already-registered (err u122))
(define-constant err-not-insured (err u123))
(define-constant err-already-insured (err u124))
(define-constant err-claim-not-found (err u125))
(define-constant err-claim-already-processed (err u126))
(define-constant err-invalid-coverage-type (err u127))
(define-constant err-premium-calculation-failed (err u128))
(define-constant err-insufficient-coverage (err u129))

(define-data-var last-token-id uint u0)
(define-data-var last-rental-id uint u0)
(define-data-var last-maintenance-id uint u0)
(define-data-var last-service-provider-id uint u0)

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

(define-map service-providers
  uint
  {
    provider-address: principal,
    business-name: (string-ascii 100),
    service-types: (list 10 (string-ascii 50)),
    certification-level: uint,
    rating: uint,
    total-services: uint,
    is-active: bool,
    registered-at: uint
  }
)

(define-map provider-by-address principal uint)

(define-map maintenance-records
  uint
  {
    vehicle-id: uint,
    service-provider-id: uint,
    service-type: (string-ascii 50),
    description: (string-ascii 200),
    cost: uint,
    mileage-at-service: uint,
    service-date: uint,
    next-service-due: uint,
    parts-replaced: (list 5 (string-ascii 100)),
    is-warranty-work: bool,
    owner-at-time: principal
  }
)

(define-map vehicle-maintenance-history
  uint
  (list 20 uint)
)

(define-map maintenance-schedule
  uint
  {
    vehicle-id: uint,
    service-type: (string-ascii 50),
    due-mileage: uint,
    due-date: uint,
    is-overdue: bool,
    priority-level: uint
  }
)

(define-map provider-service-history
  uint
  (list 50 uint)
)

(define-map vehicle-maintenance-stats
  uint
  {
    total-maintenance-cost: uint,
    last-service-date: uint,
    services-count: uint,
    average-service-interval: uint,
    maintenance-rating: uint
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

(define-public (register-service-provider (business-name (string-ascii 100)) (service-types (list 10 (string-ascii 50))) (certification-level uint))
  (let
    (
      (provider-id (+ (var-get last-service-provider-id) u1))
      (existing-provider (map-get? provider-by-address tx-sender))
    )
    (asserts! (is-none existing-provider) err-provider-already-registered)
    (asserts! (> (len business-name) u0) err-invalid-service-type)
    (asserts! (> (len service-types) u0) err-invalid-service-type)
    (map-set service-providers provider-id {
      provider-address: tx-sender,
      business-name: business-name,
      service-types: service-types,
      certification-level: certification-level,
      rating: u500,
      total-services: u0,
      is-active: true,
      registered-at: stacks-block-height
    })
    (map-set provider-by-address tx-sender provider-id)
    (var-set last-service-provider-id provider-id)
    (ok provider-id)
  )
)

(define-public (update-provider-status (provider-id uint) (active bool))
  (let
    (
      (provider (unwrap! (map-get? service-providers provider-id) err-service-provider-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set service-providers provider-id (merge provider { is-active: active }))
    (ok true)
  )
)

(define-public (record-maintenance (vehicle-id uint) (service-type (string-ascii 50)) (description (string-ascii 200)) (cost uint) (parts-replaced (list 5 (string-ascii 100))) (is-warranty-work bool))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft vehicle-id) err-vehicle-not-found))
      (provider-id (unwrap! (map-get? provider-by-address tx-sender) err-not-authorized-provider))
      (provider (unwrap! (map-get? service-providers provider-id) err-service-provider-not-found))
      (vehicle-info (unwrap! (map-get? vehicle-data vehicle-id) err-vehicle-not-found))
      (maintenance-id (+ (var-get last-maintenance-id) u1))
      (current-mileage (get mileage vehicle-info))
      (current-history (default-to (list) (map-get? vehicle-maintenance-history vehicle-id)))
      (provider-history (default-to (list) (map-get? provider-service-history provider-id)))
      (current-stats (default-to { total-maintenance-cost: u0, last-service-date: u0, services-count: u0, average-service-interval: u0, maintenance-rating: u0 } (map-get? vehicle-maintenance-stats vehicle-id)))
    )
    (asserts! (get is-active provider) err-not-authorized-provider)
    (asserts! (> cost u0) err-invalid-cost)
    (asserts! (> (len service-type) u0) err-invalid-service-type)
    (map-set maintenance-records maintenance-id {
      vehicle-id: vehicle-id,
      service-provider-id: provider-id,
      service-type: service-type,
      description: description,
      cost: cost,
      mileage-at-service: current-mileage,
      service-date: stacks-block-height,
      next-service-due: (+ stacks-block-height u5000),
      parts-replaced: parts-replaced,
      is-warranty-work: is-warranty-work,
      owner-at-time: owner
    })
    (map-set vehicle-maintenance-history vehicle-id 
      (unwrap! (as-max-len? (append current-history maintenance-id) u20) (err u999)))
    (map-set provider-service-history provider-id 
      (unwrap! (as-max-len? (append provider-history maintenance-id) u50) (err u999)))
    (map-set service-providers provider-id (merge provider { 
      total-services: (+ (get total-services provider) u1) 
    }))
    (map-set vehicle-maintenance-stats vehicle-id {
      total-maintenance-cost: (+ (get total-maintenance-cost current-stats) cost),
      last-service-date: stacks-block-height,
      services-count: (+ (get services-count current-stats) u1),
      average-service-interval: (if (> (get services-count current-stats) u0) 
        (/ (- stacks-block-height (get last-service-date current-stats)) (get services-count current-stats)) u0),
      maintenance-rating: (if is-warranty-work u1000 u800)
    })
    (var-set last-maintenance-id maintenance-id)
    (ok maintenance-id)
  )
)

(define-public (schedule-maintenance (vehicle-id uint) (service-type (string-ascii 50)) (due-mileage uint) (due-date uint) (priority-level uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? vehicle-nft vehicle-id) err-vehicle-not-found))
      (vehicle-info (unwrap! (map-get? vehicle-data vehicle-id) err-vehicle-not-found))
      (current-mileage (get mileage vehicle-info))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (> due-mileage current-mileage) err-invalid-cost)
    (asserts! (> due-date stacks-block-height) err-invalid-cost)
    (asserts! (<= priority-level u3) err-invalid-service-type)
    (map-set maintenance-schedule vehicle-id {
      vehicle-id: vehicle-id,
      service-type: service-type,
      due-mileage: due-mileage,
      due-date: due-date,
      is-overdue: false,
      priority-level: priority-level
    })
    (ok true)
  )
)

(define-public (rate-service-provider (provider-id uint) (rating uint))
  (let
    (
      (provider (unwrap! (map-get? service-providers provider-id) err-service-provider-not-found))
      (current-rating (get rating provider))
      (total-services (get total-services provider))
      (new-rating (if (> total-services u0) 
        (/ (+ (* current-rating total-services) rating) (+ total-services u1)) rating))
    )
    (asserts! (<= rating u1000) err-invalid-cost)
    (asserts! (> rating u0) err-invalid-cost)
    (map-set service-providers provider-id (merge provider { rating: new-rating }))
    (ok true)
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

(define-read-only (get-service-provider (provider-id uint))
  (ok (map-get? service-providers provider-id))
)

(define-read-only (get-provider-by-address (provider-address principal))
  (match (map-get? provider-by-address provider-address)
    provider-id (ok (map-get? service-providers provider-id))
    (ok none)
  )
)

(define-read-only (get-maintenance-record (maintenance-id uint))
  (ok (map-get? maintenance-records maintenance-id))
)

(define-read-only (get-vehicle-maintenance-history (vehicle-id uint))
  (ok (map-get? vehicle-maintenance-history vehicle-id))
)

(define-read-only (get-vehicle-maintenance-stats (vehicle-id uint))
  (ok (map-get? vehicle-maintenance-stats vehicle-id))
)

(define-read-only (get-maintenance-schedule (vehicle-id uint))
  (ok (map-get? maintenance-schedule vehicle-id))
)

(define-read-only (get-provider-service-history (provider-id uint))
  (ok (map-get? provider-service-history provider-id))
)

(define-read-only (get-last-maintenance-id)
  (ok (var-get last-maintenance-id))
)

(define-read-only (get-last-service-provider-id)
  (ok (var-get last-service-provider-id))
)

(define-read-only (is-maintenance-overdue (vehicle-id uint))
  (match (map-get? maintenance-schedule vehicle-id)
    schedule
      (ok (or (>= stacks-block-height (get due-date schedule)) 
              (match (map-get? vehicle-data vehicle-id)
                vehicle-info (>= (get mileage vehicle-info) (get due-mileage schedule))
                false)))
    (ok false)
  )
)

(define-read-only (calculate-vehicle-maintenance-score (vehicle-id uint))
  (match (map-get? vehicle-maintenance-stats vehicle-id)
    stats
      (let
        (
          (services-count (get services-count stats))
          (maintenance-rating (get maintenance-rating stats))
          (total-cost (get total-maintenance-cost stats))
        )
        (if (> services-count u0)
          (ok (+ (* maintenance-rating u60) (* (if (< total-cost u50000) u40 u20) u1)))
          (ok u500)
        )
      )
    (ok u500)
  )
)

(define-read-only (get-next-maintenance-due (vehicle-id uint))
  (match (map-get? maintenance-schedule vehicle-id)
    schedule
      (match (map-get? vehicle-data vehicle-id)
        vehicle-info
          (let
            (
              (blocks-until-due (if (> (get due-date schedule) stacks-block-height) 
                (- (get due-date schedule) stacks-block-height) u0))
              (mileage-until-due (if (> (get due-mileage schedule) (get mileage vehicle-info)) 
                (- (get due-mileage schedule) (get mileage vehicle-info)) u0))
            )
            (ok { blocks-until-due: blocks-until-due, mileage-until-due: mileage-until-due })
          )
        (err err-vehicle-not-found)
      )
    (err err-maintenance-not-found)
  )
)

;; Vehicle Insurance System
(define-data-var last-insurance-policy-id uint u0)
(define-data-var last-claim-id uint u0)

;; Insurance coverage types and base rates
(define-constant COVERAGE-LIABILITY u1)
(define-constant COVERAGE-COLLISION u2)
(define-constant COVERAGE-COMPREHENSIVE u3)
(define-constant COVERAGE-FULL u4)

;; Base premium rates (per 1000 blocks ~ 7 days)
(define-constant BASE-LIABILITY-RATE u50000)
(define-constant BASE-COLLISION-RATE u75000)
(define-constant BASE-COMPREHENSIVE-RATE u60000)
(define-constant BASE-FULL-RATE u150000)

;; Insurance policies for vehicles
(define-map vehicle-insurance-policies
  uint ;; vehicle-id
  {
    policy-id: uint,
    coverage-type: uint,
    premium-amount: uint,
    coverage-limit: uint,
    deductible: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool,
    claims-count: uint,
    total-claims-paid: uint
  }
)

;; Insurance claims tracking
(define-map insurance-claims
  uint ;; claim-id
  {
    policy-id: uint,
    vehicle-id: uint,
    claimant: principal,
    claim-type: (string-ascii 50),
    description: (string-ascii 200),
    claim-amount: uint,
    filed-at: uint,
    status: (string-ascii 20),
    adjuster-notes: (string-ascii 300),
    settlement-amount: uint,
    processed-at: uint
  }
)

;; Purchase insurance policy for a vehicle
(define-public (purchase-vehicle-insurance
  (vehicle-id uint)
  (coverage-type uint)
  (coverage-duration uint) ;; in blocks
  (coverage-limit uint)
  (deductible uint)
)
  (let (
    (owner (unwrap! (nft-get-owner? vehicle-nft vehicle-id) err-vehicle-not-found))
    (vehicle-info (unwrap! (map-get? vehicle-data vehicle-id) err-vehicle-not-found))
    (existing-policy (map-get? vehicle-insurance-policies vehicle-id))
    (policy-id (+ (var-get last-insurance-policy-id) u1))
    (premium (calculate-insurance-premium vehicle-id coverage-type coverage-duration coverage-limit deductible))
  )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (is-none existing-policy) err-already-insured)
    (asserts! (<= coverage-type COVERAGE-FULL) err-invalid-coverage-type)
    (asserts! (> coverage-duration u0) err-invalid-cost)
    (asserts! (>= (stx-get-balance tx-sender) premium) err-insufficient-funds)
    
    ;; Transfer premium to contract
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    ;; Create insurance policy
    (map-set vehicle-insurance-policies vehicle-id {
      policy-id: policy-id,
      coverage-type: coverage-type,
      premium-amount: premium,
      coverage-limit: coverage-limit,
      deductible: deductible,
      start-block: stacks-block-height,
      end-block: (+ stacks-block-height coverage-duration),
      is-active: true,
      claims-count: u0,
      total-claims-paid: u0
    })
    
    (var-set last-insurance-policy-id policy-id)
    (ok policy-id)
  )
)

;; File an insurance claim
(define-public (file-insurance-claim
  (vehicle-id uint)
  (claim-type (string-ascii 50))
  (description (string-ascii 200))
  (claim-amount uint)
)
  (let (
    (owner (unwrap! (nft-get-owner? vehicle-nft vehicle-id) err-vehicle-not-found))
    (policy (unwrap! (map-get? vehicle-insurance-policies vehicle-id) err-not-insured))
    (claim-id (+ (var-get last-claim-id) u1))
  )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (get is-active policy) err-not-insured)
    (asserts! (< stacks-block-height (get end-block policy)) err-not-insured)
    (asserts! (<= claim-amount (get coverage-limit policy)) err-insufficient-coverage)
    (asserts! (> claim-amount u0) err-invalid-cost)
    
    ;; Create claim record
    (map-set insurance-claims claim-id {
      policy-id: (get policy-id policy),
      vehicle-id: vehicle-id,
      claimant: tx-sender,
      claim-type: claim-type,
      description: description,
      claim-amount: claim-amount,
      filed-at: stacks-block-height,
      status: "filed",
      adjuster-notes: "",
      settlement-amount: u0,
      processed-at: u0
    })
    
    ;; Update policy claims count
    (map-set vehicle-insurance-policies vehicle-id 
      (merge policy { claims-count: (+ (get claims-count policy) u1) }))
    
    (var-set last-claim-id claim-id)
    (ok claim-id)
  )
)

;; Process insurance claim (admin/adjuster function)
(define-public (process-insurance-claim
  (claim-id uint)
  (approved bool)
  (settlement-amount uint)
  (adjuster-notes (string-ascii 300))
)
  (let (
    (claim (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found))
    (policy (unwrap! (map-get? vehicle-insurance-policies (get vehicle-id claim)) err-not-insured))
    (final-settlement (if approved settlement-amount u0))
    (status (if approved "approved" "denied"))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) "filed") err-claim-already-processed)
    
    ;; Update claim status
    (map-set insurance-claims claim-id (merge claim {
      status: status,
      settlement-amount: final-settlement,
      adjuster-notes: adjuster-notes,
      processed-at: stacks-block-height
    }))
    
    ;; If approved, transfer settlement to claimant
    (if approved
      (begin
        (try! (as-contract (stx-transfer? final-settlement tx-sender (get claimant claim))))
        (map-set vehicle-insurance-policies (get vehicle-id claim)
          (merge policy { 
            total-claims-paid: (+ (get total-claims-paid policy) final-settlement)
          }))
      )
      true
    )
    (ok final-settlement)
  )
)

;; Calculate insurance premium based on vehicle and coverage factors
(define-private (calculate-insurance-premium
  (vehicle-id uint)
  (coverage-type uint)
  (duration uint)
  (coverage-limit uint)
  (deductible uint)
)
  (let (
    (vehicle-info (unwrap-panic (map-get? vehicle-data vehicle-id)))
    (maintenance-stats (default-to 
      { total-maintenance-cost: u0, last-service-date: u0, services-count: u0, average-service-interval: u0, maintenance-rating: u500 }
      (map-get? vehicle-maintenance-stats vehicle-id)))
    (base-rate (if (is-eq coverage-type COVERAGE-LIABILITY) 
                  BASE-LIABILITY-RATE
                  (if (is-eq coverage-type COVERAGE-COLLISION)
                     BASE-COLLISION-RATE
                     (if (is-eq coverage-type COVERAGE-COMPREHENSIVE)
                        BASE-COMPREHENSIVE-RATE
                        BASE-FULL-RATE))))
    (age-factor (if (> (- u2024 (get year vehicle-info)) u10) u120 u100))
    (maintenance-factor (/ (get maintenance-rating maintenance-stats) u10))
    (coverage-factor (/ coverage-limit u100000))
    (deductible-factor (if (> deductible u10000) u90 u100))
    (duration-periods (/ duration u1000))
    (total-premium (/ (* base-rate duration-periods age-factor maintenance-factor coverage-factor deductible-factor) u1000000))
  )
    total-premium
  )
)

;; Cancel insurance policy
(define-public (cancel-insurance-policy (vehicle-id uint))
  (let (
    (owner (unwrap! (nft-get-owner? vehicle-nft vehicle-id) err-vehicle-not-found))
    (policy (unwrap! (map-get? vehicle-insurance-policies vehicle-id) err-not-insured))
    (remaining-blocks (if (> (get end-block policy) stacks-block-height)
                        (- (get end-block policy) stacks-block-height) u0))
    (total-duration (- (get end-block policy) (get start-block policy)))
    (refund-amount (if (> remaining-blocks u0)
                     (/ (* (get premium-amount policy) remaining-blocks) total-duration) u0))
  )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (get is-active policy) err-not-insured)
    
    ;; Deactivate policy
    (map-set vehicle-insurance-policies vehicle-id (merge policy { is-active: false }))
    
    ;; Process refund if applicable
    (if (> refund-amount u1000) ;; Only refund if meaningful amount
      (try! (as-contract (stx-transfer? refund-amount tx-sender owner)))
      true
    )
    
    (ok refund-amount)
  )
)

;; Read-only functions for insurance
(define-read-only (get-vehicle-insurance-policy (vehicle-id uint))
  (ok (map-get? vehicle-insurance-policies vehicle-id))
)

(define-read-only (get-insurance-claim (claim-id uint))
  (ok (map-get? insurance-claims claim-id))
)

(define-read-only (is-vehicle-insured (vehicle-id uint))
  (match (map-get? vehicle-insurance-policies vehicle-id)
    policy (ok (and (get is-active policy) (< stacks-block-height (get end-block policy))))
    (ok false)
  )
)

(define-read-only (calculate-insurance-quote
  (vehicle-id uint)
  (coverage-type uint)
  (duration uint)
  (coverage-limit uint)
  (deductible uint)
)
  (let (
    (premium (calculate-insurance-premium vehicle-id coverage-type duration coverage-limit deductible))
  )
    (ok {
      premium-amount: premium,
      coverage-type: coverage-type,
      coverage-limit: coverage-limit,
      deductible: deductible,
      duration-blocks: duration
    })
  )
)



