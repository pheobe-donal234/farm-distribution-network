
;; title: farm-distribution
;; version: 1.0.0
;; summary: Small Farm Distribution Network Contract
;; description: Manages harvest scheduling, delivery routing, quality tracking, and direct-to-consumer sales for small-scale farmers

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_PARAMS (err u103))
(define-constant ERR_INSUFFICIENT_QUANTITY (err u104))
(define-constant ERR_ORDER_NOT_PENDING (err u105))

;; data vars
(define-data-var next-farmer-id uint u1)
(define-data-var next-harvest-id uint u1)
(define-data-var next-order-id uint u1)

;; data maps
;; Farmers registry
(define-map farmers uint {
  address: principal,
  name: (string-ascii 50),
  location: (string-ascii 100),
  contact: (string-ascii 50),
  active: bool
})

;; Harvest registry with scheduling and quality tracking
(define-map harvests uint {
  farmer-id: uint,
  product: (string-ascii 30),
  quantity: uint,
  quality-grade: (string-ascii 10),
  harvest-date: uint,
  price-per-unit: uint,
  available-quantity: uint,
  location: (string-ascii 100)
})

;; Customer orders for direct-to-consumer sales
(define-map orders uint {
  customer: principal,
  harvest-id: uint,
  quantity: uint,
  total-price: uint,
  delivery-address: (string-ascii 150),
  status: (string-ascii 15),
  order-date: uint
})

;; Delivery routing information
(define-map deliveries uint {
  order-id: uint,
  route: (string-ascii 200),
  estimated-delivery: uint,
  delivery-status: (string-ascii 15)
})

;; Quality tracking history
(define-map quality-records uint {
  harvest-id: uint,
  inspector: principal,
  grade: (string-ascii 10),
  notes: (string-ascii 200),
  inspection-date: uint
})

;; public functions

;; Register a new farmer
(define-public (register-farmer (name (string-ascii 50)) (location (string-ascii 100)) (contact (string-ascii 50)))
  (let ((farmer-id (var-get next-farmer-id)))
    (asserts! (> (len name) u0) ERR_INVALID_PARAMS)
    (asserts! (> (len location) u0) ERR_INVALID_PARAMS)
    (map-set farmers farmer-id {
      address: tx-sender,
      name: name,
      location: location,
      contact: contact,
      active: true
    })
    (var-set next-farmer-id (+ farmer-id u1))
    (ok farmer-id)
  )
)

;; Record a harvest with quality information
(define-public (record-harvest 
    (farmer-id uint) 
    (product (string-ascii 30)) 
    (quantity uint) 
    (quality-grade (string-ascii 10)) 
    (price-per-unit uint) 
    (location (string-ascii 100)))
  (let ((harvest-id (var-get next-harvest-id))
        (farmer (map-get? farmers farmer-id)))
    (asserts! (is-some farmer) ERR_NOT_FOUND)
    (asserts! (is-eq tx-sender (get address (unwrap-panic farmer))) ERR_UNAUTHORIZED)
    (asserts! (> quantity u0) ERR_INVALID_PARAMS)
    (asserts! (> price-per-unit u0) ERR_INVALID_PARAMS)
    (map-set harvests harvest-id {
      farmer-id: farmer-id,
      product: product,
      quantity: quantity,
      quality-grade: quality-grade,
      harvest-date: stacks-block-height,
      price-per-unit: price-per-unit,
      available-quantity: quantity,
      location: location
    })
    (var-set next-harvest-id (+ harvest-id u1))
    (ok harvest-id)
  )
)

;; Place an order for farm products
(define-public (place-order 
    (harvest-id uint) 
    (quantity uint) 
    (delivery-address (string-ascii 150)))
  (let ((harvest (map-get? harvests harvest-id))
        (order-id (var-get next-order-id)))
    (asserts! (is-some harvest) ERR_NOT_FOUND)
    (let ((harvest-data (unwrap-panic harvest))
          (total-price (* quantity (get price-per-unit harvest-data))))
      (asserts! (>= (get available-quantity harvest-data) quantity) ERR_INSUFFICIENT_QUANTITY)
      (asserts! (> quantity u0) ERR_INVALID_PARAMS)
      ;; Update available quantity
      (map-set harvests harvest-id 
        (merge harvest-data { available-quantity: (- (get available-quantity harvest-data) quantity) }))
      ;; Create order
      (map-set orders order-id {
        customer: tx-sender,
        harvest-id: harvest-id,
        quantity: quantity,
        total-price: total-price,
        delivery-address: delivery-address,
        status: "pending",
        order-date: stacks-block-height
      })
      (var-set next-order-id (+ order-id u1))
      (ok order-id)
    )
  )
)

;; Update order status (farmer or delivery person only)
(define-public (update-order-status (order-id uint) (new-status (string-ascii 15)))
  (let ((order (map-get? orders order-id)))
    (asserts! (is-some order) ERR_NOT_FOUND)
    (let ((order-data (unwrap-panic order))
          (harvest (map-get? harvests (get harvest-id order-data))))
      (asserts! (is-some harvest) ERR_NOT_FOUND)
      (let ((farmer (map-get? farmers (get farmer-id (unwrap-panic harvest)))))
        (asserts! (is-some farmer) ERR_NOT_FOUND)
        ;; Only farmer who owns the harvest can update order status
        (asserts! (is-eq tx-sender (get address (unwrap-panic farmer))) ERR_UNAUTHORIZED)
        (map-set orders order-id (merge order-data { status: new-status }))
        (ok true)
      )
    )
  )
)

;; Schedule delivery route
(define-public (schedule-delivery 
    (order-id uint) 
    (route (string-ascii 200)) 
    (estimated-delivery uint))
  (let ((order (map-get? orders order-id)))
    (asserts! (is-some order) ERR_NOT_FOUND)
    (let ((order-data (unwrap-panic order))
          (harvest (map-get? harvests (get harvest-id order-data))))
      (asserts! (is-some harvest) ERR_NOT_FOUND)
      (let ((farmer (map-get? farmers (get farmer-id (unwrap-panic harvest)))))
        (asserts! (is-some farmer) ERR_NOT_FOUND)
        (asserts! (is-eq tx-sender (get address (unwrap-panic farmer))) ERR_UNAUTHORIZED)
        (map-set deliveries order-id {
          order-id: order-id,
          route: route,
          estimated-delivery: estimated-delivery,
          delivery-status: "scheduled"
        })
        (ok true)
      )
    )
  )
)

;; Record quality inspection
(define-public (record-quality-inspection 
    (harvest-id uint) 
    (grade (string-ascii 10)) 
    (notes (string-ascii 200)))
  (let ((harvest (map-get? harvests harvest-id))
        (record-id harvest-id)) ;; Using harvest-id as record-id for simplicity
    (asserts! (is-some harvest) ERR_NOT_FOUND)
    (map-set quality-records record-id {
      harvest-id: harvest-id,
      inspector: tx-sender,
      grade: grade,
      notes: notes,
      inspection-date: stacks-block-height
    })
    (ok record-id)
  )
)

;; read only functions

;; Get farmer information
(define-read-only (get-farmer (farmer-id uint))
  (map-get? farmers farmer-id)
)

;; Get harvest information
(define-read-only (get-harvest (harvest-id uint))
  (map-get? harvests harvest-id)
)

;; Get order information
(define-read-only (get-order (order-id uint))
  (map-get? orders order-id)
)

;; Get delivery information
(define-read-only (get-delivery (order-id uint))
  (map-get? deliveries order-id)
)

;; Get quality record
(define-read-only (get-quality-record (harvest-id uint))
  (map-get? quality-records harvest-id)
)

;; Get available harvests for purchase
(define-read-only (get-available-quantity (harvest-id uint))
  (match (map-get? harvests harvest-id)
    harvest (some (get available-quantity harvest))
    none
  )
)

;; Get farmer's harvests count (simplified version)
(define-read-only (get-next-ids)
  {
    farmer-id: (var-get next-farmer-id),
    harvest-id: (var-get next-harvest-id),
    order-id: (var-get next-order-id)
  }
)
