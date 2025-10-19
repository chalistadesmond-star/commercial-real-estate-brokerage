(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u101))
(define-constant ERR_PROPERTY_NOT_FOUND (err u102))
(define-constant ERR_DEAL_EXISTS (err u103))

(define-data-var next-property-id uint u1)
(define-data-var next-deal-id uint u1)

(define-map properties
  { property-id: uint }
  {
    broker: principal,
    address: (string-ascii 200),
    property-type: (string-ascii 50),
    listing-price: uint,
    status: (string-ascii 20)
  }
)

(define-map deals
  { deal-id: uint }
  {
    property-id: uint,
    tenant: principal,
    broker: principal,
    deal-amount: uint,
    commission: uint,
    status: (string-ascii 20),
    closing-date: uint
  }
)

(define-public (list-property (address (string-ascii 200)) (property-type (string-ascii 50)) (listing-price uint))
  (let
    (
      (property-id (var-get next-property-id))
    )
    (map-set properties
      { property-id: property-id }
      {
        broker: tx-sender,
        address: address,
        property-type: property-type,
        listing-price: listing-price,
        status: "available"
      }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (create-deal (property-id uint) (tenant principal) (deal-amount uint) (commission uint))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (deal-id (var-get next-deal-id))
    )
    (asserts! (is-eq (get broker property-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set deals
      { deal-id: deal-id }
      {
        property-id: property-id,
        tenant: tenant,
        broker: tx-sender,
        deal-amount: deal-amount,
        commission: commission,
        status: "pending",
        closing-date: u0
      }
    )
    
    (var-set next-deal-id (+ deal-id u1))
    (ok deal-id)
  )
)

(define-public (close-deal (deal-id uint))
  (let
    (
      (deal-data (unwrap! (map-get? deals { deal-id: deal-id }) ERR_DEAL_EXISTS))
    )
    (asserts! (is-eq (get broker deal-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set deals
      { deal-id: deal-id }
      (merge deal-data { 
        status: "closed",
        closing-date: burn-block-height
      })
    )
    (ok true)
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-deal (deal-id uint))
  (map-get? deals { deal-id: deal-id })
)

