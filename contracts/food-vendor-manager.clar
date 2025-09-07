;; Mobile Food Vendor Management Smart Contract
;; Manages food truck permits, health inspections, notifications, and sales tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_VENDOR_NOT_FOUND (err u101))
(define-constant ERR_PERMIT_EXPIRED (err u102))
(define-constant ERR_INSPECTION_FAILED (err u103))
(define-constant ERR_INVALID_LOCATION (err u104))
(define-constant ERR_ALREADY_EXISTS (err u105))

;; Data Variables
(define-data-var next-vendor-id uint u1)
(define-data-var next-permit-id uint u1)
(define-data-var next-inspection-id uint u1)

;; Data Maps
(define-map vendors
  uint
  {
    owner: principal,
    name: (string-ascii 50),
    truck-id: (string-ascii 20),
    phone: (string-ascii 15),
    cuisine-type: (string-ascii 30),
    active: bool,
    total-sales: uint,
    rating: uint
  }
)

(define-map location-permits
  uint
  {
    vendor-id: uint,
    location: (string-ascii 100),
    issued-date: uint,
    expiry-date: uint,
    fee-paid: uint,
    active: bool
  }
)

(define-map health-inspections
  uint
  {
    vendor-id: uint,
    inspector: principal,
    inspection-date: uint,
    score: uint,
    passed: bool,
    notes: (string-ascii 200),
    next-due: uint
  }
)

(define-map vendor-locations
  uint
  {
    current-location: (string-ascii 100),
    last-updated: uint,
    permit-id: uint
  }
)

(define-map daily-sales
  { vendor-id: uint, date: uint }
  {
    revenue: uint,
    transactions: uint,
    popular-items: (string-ascii 100)
  }
)

(define-map customer-notifications
  { vendor-id: uint, customer: principal }
  {
    subscribed: bool,
    preferences: (string-ascii 50)
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-vendor-owner (vendor-id uint))
  (match (map-get? vendors vendor-id)
    vendor (is-eq tx-sender (get owner vendor))
    false
  )
)

(define-private (is-permit-valid (permit-id uint))
  (match (map-get? location-permits permit-id)
    permit (and 
             (get active permit)
             (> (get expiry-date permit) stacks-block-height)
           )
    false
  )
)

;; Public Functions

;; Register a new food vendor
(define-public (register-vendor (name (string-ascii 50)) (truck-id (string-ascii 20)) (phone (string-ascii 15)) (cuisine-type (string-ascii 30)))
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (asserts! (> (len name) u0) ERR_INVALID_LOCATION)
    (map-set vendors vendor-id
      {
        owner: tx-sender,
        name: name,
        truck-id: truck-id,
        phone: phone,
        cuisine-type: cuisine-type,
        active: true,
        total-sales: u0,
        rating: u5
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

;; Issue location permit
(define-public (issue-permit (vendor-id uint) (location (string-ascii 100)) (duration uint) (fee uint))
  (let
    (
      (permit-id (var-get next-permit-id))
      (expiry (+ stacks-block-height duration))
    )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? vendors vendor-id)) ERR_VENDOR_NOT_FOUND)
    (map-set location-permits permit-id
      {
        vendor-id: vendor-id,
        location: location,
        issued-date: stacks-block-height,
        expiry-date: expiry,
        fee-paid: fee,
        active: true
      }
    )
    (var-set next-permit-id (+ permit-id u1))
    (ok permit-id)
  )
)

;; Update vendor location
(define-public (update-location (vendor-id uint) (new-location (string-ascii 100)) (permit-id uint))
  (begin
    (asserts! (is-vendor-owner vendor-id) ERR_NOT_AUTHORIZED)
    (asserts! (is-permit-valid permit-id) ERR_PERMIT_EXPIRED)
    (map-set vendor-locations vendor-id
      {
        current-location: new-location,
        last-updated: stacks-block-height,
        permit-id: permit-id
      }
    )
    (ok true)
  )
)

;; Record health inspection
(define-public (record-inspection (vendor-id uint) (score uint) (passed bool) (notes (string-ascii 200)))
  (let
    (
      (inspection-id (var-get next-inspection-id))
      (next-due (+ stacks-block-height u2160)) ;; Approximately 3 months
    )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? vendors vendor-id)) ERR_VENDOR_NOT_FOUND)
    (map-set health-inspections inspection-id
      {
        vendor-id: vendor-id,
        inspector: tx-sender,
        inspection-date: stacks-block-height,
        score: score,
        passed: passed,
        notes: notes,
        next-due: next-due
      }
    )
    (var-set next-inspection-id (+ inspection-id u1))
    (ok inspection-id)
  )
)

;; Record daily sales
(define-public (record-sales (vendor-id uint) (date uint) (revenue uint) (transactions uint) (popular-items (string-ascii 100)))
  (begin
    (asserts! (is-vendor-owner vendor-id) ERR_NOT_AUTHORIZED)
    (map-set daily-sales { vendor-id: vendor-id, date: date }
      {
        revenue: revenue,
        transactions: transactions,
        popular-items: popular-items
      }
    )
    ;; Update total sales
    (match (map-get? vendors vendor-id)
      vendor (map-set vendors vendor-id (merge vendor { total-sales: (+ (get total-sales vendor) revenue) }))
      false
    )
    (ok true)
  )
)

;; Subscribe to notifications
(define-public (subscribe-notifications (vendor-id uint) (preferences (string-ascii 50)))
  (begin
    (asserts! (is-some (map-get? vendors vendor-id)) ERR_VENDOR_NOT_FOUND)
    (map-set customer-notifications { vendor-id: vendor-id, customer: tx-sender }
      {
        subscribed: true,
        preferences: preferences
      }
    )
    (ok true)
  )
)

;; Update vendor rating
(define-public (update-rating (vendor-id uint) (new-rating uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rating u10) ERR_INVALID_LOCATION)
    (asserts! (is-some (map-get? vendors vendor-id)) ERR_VENDOR_NOT_FOUND)
    (match (map-get? vendors vendor-id)
      vendor (map-set vendors vendor-id (merge vendor { rating: new-rating }))
      false
    )
    (ok true)
  )
)

;; Read-only functions

;; Get vendor details
(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors vendor-id)
)

;; Get vendor location
(define-read-only (get-vendor-location (vendor-id uint))
  (map-get? vendor-locations vendor-id)
)

;; Get permit details
(define-read-only (get-permit (permit-id uint))
  (map-get? location-permits permit-id)
)

;; Get inspection details
(define-read-only (get-inspection (inspection-id uint))
  (map-get? health-inspections inspection-id)
)

;; Get daily sales
(define-read-only (get-sales (vendor-id uint) (date uint))
  (map-get? daily-sales { vendor-id: vendor-id, date: date })
)

;; Get notification subscription
(define-read-only (get-subscription (vendor-id uint) (customer principal))
  (map-get? customer-notifications { vendor-id: vendor-id, customer: customer })
)

;; Get next IDs
(define-read-only (get-next-vendor-id)
  (var-get next-vendor-id)
)

(define-read-only (get-next-permit-id)
  (var-get next-permit-id)
)

(define-read-only (get-next-inspection-id)
  (var-get next-inspection-id)
)
