
;; title: rental-maintenance
;; version: 1.0
;; summary: Rental Property Maintenance Management Contract
;; description: A smart contract for managing rental property maintenance requests, vendor coordination, and expense tracking

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))

;; data vars
(define-data-var next-request-id uint u1)
(define-data-var next-vendor-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; data maps
(define-map maintenance-requests
  uint
  {
    tenant: principal,
    property-id: (string-ascii 50),
    description: (string-ascii 500),
    category: (string-ascii 50),
    priority: (string-ascii 10),
    status: (string-ascii 20),
    estimated-cost: uint,
    actual-cost: (optional uint),
    assigned-vendor: (optional uint),
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map vendors
  uint
  {
    name: (string-ascii 100),
    specialties: (list 10 (string-ascii 50)),
    contact: (string-ascii 100),
    rating: uint,
    active: bool,
    registered-by: principal
  }
)

(define-map property-expenses
  (string-ascii 50)
  {
    total-spent: uint,
    monthly-budget: uint,
    last-updated: uint
  }
)

(define-map tenant-properties
  principal
  (string-ascii 50)
)

;; public functions

(define-public (register-tenant (tenant principal) (property-id (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (ok (map-set tenant-properties tenant property-id))
  )
)

(define-public (submit-maintenance-request 
  (property-id (string-ascii 50))
  (description (string-ascii 500))
  (category (string-ascii 50))
  (priority (string-ascii 10))
  (estimated-cost uint)
)
  (let
    (
      (request-id (var-get next-request-id))
      (tenant-property (map-get? tenant-properties tx-sender))
    )
    (asserts! (is-some tenant-property) ERR-UNAUTHORIZED)
    (asserts! (is-eq (unwrap-panic tenant-property) property-id) ERR-UNAUTHORIZED)
    (map-set maintenance-requests request-id
      {
        tenant: tx-sender,
        property-id: property-id,
        description: description,
        category: category,
        priority: priority,
        status: "pending",
        estimated-cost: estimated-cost,
        actual-cost: none,
        assigned-vendor: none,
        created-at: stacks-block-height,
        completed-at: none
      }
    )
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (register-vendor 
  (name (string-ascii 100))
  (specialties (list 10 (string-ascii 50)))
  (contact (string-ascii 100))
)
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set vendors vendor-id
      {
        name: name,
        specialties: specialties,
        contact: contact,
        rating: u5,
        active: true,
        registered-by: tx-sender
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

(define-public (assign-vendor-to-request (request-id uint) (vendor-id uint))
  (let
    (
      (request (map-get? maintenance-requests request-id))
      (vendor (map-get? vendors vendor-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-some request) ERR-NOT-FOUND)
    (asserts! (is-some vendor) ERR-NOT-FOUND)
    (asserts! (get active (unwrap-panic vendor)) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status (unwrap-panic request)) "pending") ERR-INVALID-STATUS)
    
    (map-set maintenance-requests request-id
      (merge (unwrap-panic request)
        {
          assigned-vendor: (some vendor-id),
          status: "assigned"
        }
      )
    )
    (ok true)
  )
)

(define-public (update-request-status (request-id uint) (new-status (string-ascii 20)) (actual-cost (optional uint)))
  (let
    (
      (request (map-get? maintenance-requests request-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-some request) ERR-NOT-FOUND)
    
    (map-set maintenance-requests request-id
      (merge (unwrap-panic request)
        {
          status: new-status,
          actual-cost: actual-cost,
          completed-at: (if (is-eq new-status "completed") (some stacks-block-height) none)
        }
      )
    )
    
    ;; Update property expenses if completed with actual cost
    (match actual-cost
      cost (if (is-eq new-status "completed")
             (update-property-expense (get property-id (unwrap-panic request)) cost)
             (ok true))
      (ok true)
    )
  )
)

(define-public (set-property-budget (property-id (string-ascii 50)) (monthly-budget uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set property-expenses property-id
      {
        total-spent: (default-to u0 (get total-spent (map-get? property-expenses property-id))),
        monthly-budget: monthly-budget,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (update-vendor-rating (vendor-id uint) (new-rating uint))
  (let
    (
      (vendor (map-get? vendors vendor-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-some vendor) ERR-NOT-FOUND)
    (asserts! (<= new-rating u10) ERR-INVALID-STATUS)
    
    (map-set vendors vendor-id
      (merge (unwrap-panic vendor) { rating: new-rating })
    )
    (ok true)
  )
)

;; read only functions

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests request-id)
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors vendor-id)
)

(define-read-only (get-property-expenses (property-id (string-ascii 50)))
  (map-get? property-expenses property-id)
)

(define-read-only (get-tenant-property (tenant principal))
  (map-get? tenant-properties tenant)
)

(define-read-only (get-total-requests)
  (var-get next-request-id)
)

(define-read-only (get-total-vendors)
  (var-get next-vendor-id)
)

;; private functions

(define-private (update-property-expense (property-id (string-ascii 50)) (cost uint))
  (let
    (
      (current-expenses (default-to { total-spent: u0, monthly-budget: u0, last-updated: u0 }
                                    (map-get? property-expenses property-id)))
    )
    (map-set property-expenses property-id
      (merge current-expenses
        {
          total-spent: (+ (get total-spent current-expenses) cost),
          last-updated: stacks-block-height
        }
      )
    )
    (ok true)
  )
)

