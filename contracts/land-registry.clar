;; Land Registry Contract for Virtual Real Estate Metaverse
;; Manages virtual land ownership, trading, rental agreements, and revenue distribution

;; Define constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u2001))
(define-constant ERR_PARCEL_NOT_FOUND (err u2002))
(define-constant ERR_INSUFFICIENT_FUNDS (err u2003))
(define-constant ERR_PARCEL_NOT_FOR_SALE (err u2004))
(define-constant ERR_PARCEL_ALREADY_EXISTS (err u2005))
(define-constant ERR_INVALID_COORDINATES (err u2006))
(define-constant ERR_INVALID_PRICE (err u2007))
(define-constant ERR_RENTAL_ACTIVE (err u2008))
(define-constant ERR_NOT_OWNER (err u2009))
(define-constant ERR_INVALID_RENTAL_TERMS (err u2010))
(define-constant ERR_BUSINESS_NOT_FOUND (err u2011))
(define-constant ERR_INVALID_REVENUE_SHARE (err u2012))

;; Define data variables
(define-data-var total-parcels uint u0)
(define-data-var next-parcel-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% platform fee
(define-data-var total-sales-volume uint u0)
(define-data-var total-rental-income uint u0)
(define-data-var next-business-id uint u1)

;; Parcel types
(define-constant PARCEL_RESIDENTIAL u1)
(define-constant PARCEL_COMMERCIAL u2)
(define-constant PARCEL_ENTERTAINMENT u3)
(define-constant PARCEL_INDUSTRIAL u4)
(define-constant PARCEL_COMMUNITY u5)

;; Parcel status
(define-constant STATUS_OWNED u1)
(define-constant STATUS_FOR_SALE u2)
(define-constant STATUS_RENTED u3)
(define-constant STATUS_DEVELOPED u4)

;; Virtual land parcels
(define-map land-parcels
  uint ;; parcel-id
  {
    owner: principal,
    x-coordinate: int,
    y-coordinate: int,
    parcel-type: uint,
    size: uint,
    status: uint,
    price: uint,
    development-level: uint,
    created-at: uint,
    last-sale-price: uint,
    total-revenue-generated: uint
  }
)

;; Land ownership tracking
(define-map owner-parcels
  principal
  {
    owned-parcels: (list 100 uint),
    total-parcels: uint,
    total-value: uint
  }
)

;; Marketplace listings
(define-map marketplace-listings
  uint ;; parcel-id
  {
    seller: principal,
    price: uint,
    listed-at: uint,
    expires-at: uint,
    negotiable: bool
  }
)

;; Rental agreements
(define-map rental-agreements
  uint ;; parcel-id
  {
    tenant: principal,
    landlord: principal,
    monthly-rent: uint,
    security-deposit: uint,
    lease-start: uint,
    lease-end: uint,
    revenue-share-percentage: uint,
    total-rent-paid: uint
  }
)

;; Virtual businesses
(define-map virtual-businesses
  uint ;; business-id
  {
    owner: principal,
    parcel-id: uint,
    business-type: (string-ascii 50),
    name: (string-ascii 100),
    revenue-generated: uint,
    established-at: uint,
    active: bool
  }
)

;; Development permissions
(define-map development-permissions
  { parcel-id: uint, developer: principal }
  {
    permission-type: uint,
    granted-at: uint,
    expires-at: uint,
    fee-paid: uint
  }
)

;; Revenue distribution records
(define-map revenue-distributions
  { parcel-id: uint, period: uint }
  {
    total-revenue: uint,
    owner-share: uint,
    platform-share: uint,
    tenant-share: uint,
    distribution-date: uint
  }
)

;; Coordinate to parcel mapping
(define-map coordinate-parcels
  { x: int, y: int }
  uint ;; parcel-id
)

;; === PUBLIC FUNCTIONS ===

;; Create a new land parcel
(define-public (create-parcel (x-coord int) (y-coord int) (parcel-type uint) (size uint) (price uint))
  (let
    (
      (parcel-id (var-get next-parcel-id))
      (current-block block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= x-coord -1000) (<= x-coord 1000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= y-coord -1000) (<= y-coord 1000)) ERR_INVALID_COORDINATES)
    (asserts! (> price u0) ERR_INVALID_PRICE)
    (asserts! (is-none (map-get? coordinate-parcels { x: x-coord, y: y-coord })) ERR_PARCEL_ALREADY_EXISTS)
    
    ;; Create the parcel
    (map-set land-parcels parcel-id
      {
        owner: CONTRACT_OWNER,
        x-coordinate: x-coord,
        y-coordinate: y-coord,
        parcel-type: parcel-type,
        size: size,
        status: STATUS_FOR_SALE,
        price: price,
        development-level: u0,
        created-at: current-block,
        last-sale-price: u0,
        total-revenue-generated: u0
      }
    )
    
    ;; Map coordinates to parcel
    (map-set coordinate-parcels { x: x-coord, y: y-coord } parcel-id)
    
    ;; List on marketplace
    (map-set marketplace-listings parcel-id
      {
        seller: CONTRACT_OWNER,
        price: price,
        listed-at: current-block,
        expires-at: (+ current-block u4320), ;; 30 days
        negotiable: false
      }
    )
    
    ;; Update counters
    (var-set next-parcel-id (+ parcel-id u1))
    (var-set total-parcels (+ (var-get total-parcels) u1))
    
    (ok parcel-id)
  )
)

;; Purchase a land parcel
(define-public (purchase-parcel (parcel-id uint))
  (let
    (
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
      (listing-data (unwrap! (map-get? marketplace-listings parcel-id) ERR_PARCEL_NOT_FOR_SALE))
      (sale-price (get price listing-data))
      (platform-fee (/ (* sale-price (var-get platform-fee-rate)) u10000))
      (seller-amount (- sale-price platform-fee))
      (buyer-parcels (default-to { owned-parcels: (list), total-parcels: u0, total-value: u0 }
                                  (map-get? owner-parcels tx-sender)))
    )
    (asserts! (< block-height (get expires-at listing-data)) ERR_PARCEL_NOT_FOR_SALE)
    (asserts! (not (is-eq tx-sender (get seller listing-data))) ERR_NOT_AUTHORIZED)
    
    ;; Transfer payment to seller
    (try! (stx-transfer? seller-amount tx-sender (get seller listing-data)))
    
    ;; Transfer platform fee
    (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))
    
    ;; Update parcel ownership
    (map-set land-parcels parcel-id
      (merge parcel-data {
        owner: tx-sender,
        status: STATUS_OWNED,
        last-sale-price: sale-price
      })
    )
    
    ;; Update buyer's parcel list
    (map-set owner-parcels tx-sender
      {
        owned-parcels: (unwrap! (as-max-len? (append (get owned-parcels buyer-parcels) parcel-id) u100) ERR_NOT_AUTHORIZED),
        total-parcels: (+ (get total-parcels buyer-parcels) u1),
        total-value: (+ (get total-value buyer-parcels) sale-price)
      }
    )
    
    ;; Remove from marketplace
    (map-delete marketplace-listings parcel-id)
    
    ;; Update platform statistics
    (var-set total-sales-volume (+ (var-get total-sales-volume) sale-price))
    
    (ok true)
  )
)

;; List parcel for sale
(define-public (list-parcel-for-sale (parcel-id uint) (price uint) (duration uint) (negotiable bool))
  (let
    (
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner parcel-data)) ERR_NOT_OWNER)
    (asserts! (> price u0) ERR_INVALID_PRICE)
    (asserts! (not (is-eq (get status parcel-data) STATUS_RENTED)) ERR_RENTAL_ACTIVE)
    
    ;; Update parcel status
    (map-set land-parcels parcel-id
      (merge parcel-data {
        status: STATUS_FOR_SALE,
        price: price
      })
    )
    
    ;; Create marketplace listing
    (map-set marketplace-listings parcel-id
      {
        seller: tx-sender,
        price: price,
        listed-at: block-height,
        expires-at: (+ block-height duration),
        negotiable: negotiable
      }
    )
    
    (ok true)
  )
)

;; Create rental agreement
(define-public (create-rental-agreement (parcel-id uint) (tenant principal) (monthly-rent uint) (lease-duration uint) (revenue-share uint))
  (let
    (
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner parcel-data)) ERR_NOT_OWNER)
    (asserts! (> monthly-rent u0) ERR_INVALID_PRICE)
    (asserts! (<= revenue-share u100) ERR_INVALID_REVENUE_SHARE)
    (asserts! (not (is-eq (get status parcel-data) STATUS_RENTED)) ERR_RENTAL_ACTIVE)
    
    ;; Security deposit is 2x monthly rent
    (let ((security-deposit (* monthly-rent u2)))
      
      ;; Transfer security deposit from tenant
      (try! (stx-transfer? security-deposit tenant (as-contract tx-sender)))
      
      ;; Create rental agreement
      (map-set rental-agreements parcel-id
        {
          tenant: tenant,
          landlord: tx-sender,
          monthly-rent: monthly-rent,
          security-deposit: security-deposit,
          lease-start: block-height,
          lease-end: (+ block-height lease-duration),
          revenue-share-percentage: revenue-share,
          total-rent-paid: u0
        }
      )
      
      ;; Update parcel status
      (map-set land-parcels parcel-id
        (merge parcel-data {
          status: STATUS_RENTED
        })
      )
      
      (ok true)
    )
  )
)

;; Pay monthly rent
(define-public (pay-rent (parcel-id uint))
  (let
    (
      (rental-data (unwrap! (map-get? rental-agreements parcel-id) ERR_PARCEL_NOT_FOUND))
      (monthly-rent (get monthly-rent rental-data))
    )
    (asserts! (is-eq tx-sender (get tenant rental-data)) ERR_NOT_AUTHORIZED)
    (asserts! (<= block-height (get lease-end rental-data)) ERR_INVALID_RENTAL_TERMS)
    
    ;; Transfer rent to landlord
    (try! (stx-transfer? monthly-rent tx-sender (get landlord rental-data)))
    
    ;; Update rental record
    (map-set rental-agreements parcel-id
      (merge rental-data {
        total-rent-paid: (+ (get total-rent-paid rental-data) monthly-rent)
      })
    )
    
    ;; Update platform statistics
    (var-set total-rental-income (+ (var-get total-rental-income) monthly-rent))
    
    (ok true)
  )
)

;; Register a virtual business
(define-public (register-business (parcel-id uint) (business-type (string-ascii 50)) (business-name (string-ascii 100)))
  (let
    (
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
      (business-id (var-get next-business-id))
    )
    (asserts! (or (is-eq tx-sender (get owner parcel-data))
                  (is-some (map-get? rental-agreements parcel-id))) ERR_NOT_AUTHORIZED)
    
    ;; Create business registration
    (map-set virtual-businesses business-id
      {
        owner: tx-sender,
        parcel-id: parcel-id,
        business-type: business-type,
        name: business-name,
        revenue-generated: u0,
        established-at: block-height,
        active: true
      }
    )
    
    ;; Update parcel status if owned
    (if (is-eq tx-sender (get owner parcel-data))
      (map-set land-parcels parcel-id
        (merge parcel-data {
          status: STATUS_DEVELOPED
        })
      )
      true
    )
    
    ;; Update business counter
    (var-set next-business-id (+ business-id u1))
    
    (ok business-id)
  )
)

;; Report business revenue
(define-public (report-business-revenue (business-id uint) (revenue-amount uint))
  (let
    (
      (business-data (unwrap! (map-get? virtual-businesses business-id) ERR_BUSINESS_NOT_FOUND))
      (parcel-id (get parcel-id business-data))
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
      (rental-data (map-get? rental-agreements parcel-id))
    )
    (asserts! (is-eq tx-sender (get owner business-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get active business-data) ERR_BUSINESS_NOT_FOUND)
    
    ;; Calculate revenue sharing
    (let
      (
        (platform-fee (/ (* revenue-amount (var-get platform-fee-rate)) u10000))
        (remaining-revenue (- revenue-amount platform-fee))
      )
      
      ;; Handle revenue sharing based on rental status
      (match rental-data
        rental-info
        (let
          (
            (tenant-share (/ (* remaining-revenue (get revenue-share-percentage rental-info)) u100))
            (landlord-share (- remaining-revenue tenant-share))
          )
          ;; Transfer shares
          (try! (stx-transfer? tenant-share tx-sender (get tenant rental-info)))
          (try! (stx-transfer? landlord-share tx-sender (get landlord rental-info)))
          true
        )
        ;; No rental, owner gets all
        (try! (stx-transfer? remaining-revenue tx-sender (get owner parcel-data)))
      )
      
      ;; Transfer platform fee
      (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))
      
      ;; Update business revenue
      (map-set virtual-businesses business-id
        (merge business-data {
          revenue-generated: (+ (get revenue-generated business-data) revenue-amount)
        })
      )
      
      ;; Update parcel revenue
      (map-set land-parcels parcel-id
        (merge parcel-data {
          total-revenue-generated: (+ (get total-revenue-generated parcel-data) revenue-amount)
        })
      )
      
      (ok true)
    )
  )
)

;; Grant development permission
(define-public (grant-development-permission (parcel-id uint) (developer principal) (permission-type uint) (duration uint) (fee uint))
  (let
    (
      (parcel-data (unwrap! (map-get? land-parcels parcel-id) ERR_PARCEL_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner parcel-data)) ERR_NOT_OWNER)
    
    ;; Charge development fee
    (try! (stx-transfer? fee developer (get owner parcel-data)))
    
    ;; Grant permission
    (map-set development-permissions { parcel-id: parcel-id, developer: developer }
      {
        permission-type: permission-type,
        granted-at: block-height,
        expires-at: (+ block-height duration),
        fee-paid: fee
      }
    )
    
    (ok true)
  )
)

;; === READ-ONLY FUNCTIONS ===

(define-read-only (get-parcel-info (parcel-id uint))
  (map-get? land-parcels parcel-id)
)

(define-read-only (get-parcel-by-coordinates (x int) (y int))
  (match (map-get? coordinate-parcels { x: x, y: y })
    parcel-id (map-get? land-parcels parcel-id)
    none
  )
)

(define-read-only (get-owner-parcels (owner principal))
  (map-get? owner-parcels owner)
)

(define-read-only (get-marketplace-listing (parcel-id uint))
  (map-get? marketplace-listings parcel-id)
)

(define-read-only (get-rental-agreement (parcel-id uint))
  (map-get? rental-agreements parcel-id)
)

(define-read-only (get-business-info (business-id uint))
  (map-get? virtual-businesses business-id)
)

(define-read-only (get-platform-stats)
  {
    total-parcels: (var-get total-parcels),
    total-sales-volume: (var-get total-sales-volume),
    total-rental-income: (var-get total-rental-income),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

(define-read-only (get-development-permission (parcel-id uint) (developer principal))
  (map-get? development-permissions { parcel-id: parcel-id, developer: developer })
)

;; === ADMIN FUNCTIONS ===

(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_PRICE) ;; Max 10% fee
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (ok true)
  )
)


;; title: land-registry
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

