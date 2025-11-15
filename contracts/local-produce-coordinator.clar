;; Local Produce Coordinator
;; Manages farmers market operations and CSA subscriptions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-stock (err u105))

;; Order status
(define-constant status-pending u1)
(define-constant status-confirmed u2)
(define-constant status-delivered u3)
(define-constant status-cancelled u4)

;; Data Variables
(define-data-var next-producer-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var next-subscription-id uint u1)
(define-data-var total-sales uint u0)

;; Data Maps
(define-map producers
  principal
  {
    producer-id: uint,
    name: (string-ascii 50),
    verified: bool,
    total-sales: uint,
    rating: uint,
    rating-count: uint,
    registration-block: uint
  }
)

(define-map producer-ids uint principal)

(define-map products
  uint
  {
    product-id: uint,
    producer: principal,
    name: (string-ascii 50),
    category: (string-ascii 30),
    price: uint,
    stock: uint,
    available: bool
  }
)

(define-map orders
  uint
  {
    order-id: uint,
    buyer: principal,
    product-id: uint,
    quantity: uint,
    total-price: uint,
    status: uint,
    order-block: uint,
    delivery-block: uint
  }
)

(define-map csa-subscriptions
  uint
  {
    subscription-id: uint,
    member: principal,
    producer: principal,
    shares: uint,
    start-block: uint,
    end-block: uint,
    active: bool
  }
)

(define-map producer-product-count principal uint)

;; Read-only functions
(define-read-only (get-producer (producer principal))
  (map-get? producers producer)
)

(define-read-only (get-producer-by-id (id uint))
  (match (map-get? producer-ids id)
    producer-principal (map-get? producers producer-principal)
    none
  )
)

(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

(define-read-only (get-order (order-id uint))
  (map-get? orders order-id)
)

(define-read-only (get-subscription (subscription-id uint))
  (map-get? csa-subscriptions subscription-id)
)

(define-read-only (get-total-sales)
  (ok (var-get total-sales))
)

(define-read-only (get-producer-product-count (producer principal))
  (ok (default-to u0 (map-get? producer-product-count producer)))
)

;; Public functions

;; Register as a producer
(define-public (register-producer (name (string-ascii 50)))
  (let
    (
      (producer-id (var-get next-producer-id))
      (producer tx-sender)
    )
    (asserts! (is-none (map-get? producers producer)) err-already-exists)
    (map-set producers
      producer
      {
        producer-id: producer-id,
        name: name,
        verified: false,
        total-sales: u0,
        rating: u0,
        rating-count: u0,
        registration-block: stacks-block-height
      }
    )
    (map-set producer-ids producer-id producer)
    (var-set next-producer-id (+ producer-id u1))
    (ok producer-id)
  )
)

;; Verify a producer
(define-public (verify-producer (producer principal))
  (let
    (
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set producers
      producer
      (merge producer-data { verified: true })
    )
    (ok true)
  )
)

;; Add a product
(define-public (add-product (name (string-ascii 50)) (category (string-ascii 30)) (price uint) (stock uint))
  (let
    (
      (product-id (var-get next-product-id))
      (producer tx-sender)
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
      (product-count (default-to u0 (map-get? producer-product-count producer)))
    )
    (asserts! (get verified producer-data) err-unauthorized)
    (asserts! (> price u0) err-invalid-input)
    (asserts! (> stock u0) err-invalid-input)
    (map-set products
      product-id
      {
        product-id: product-id,
        producer: producer,
        name: name,
        category: category,
        price: price,
        stock: stock,
        available: true
      }
    )
    (map-set producer-product-count producer (+ product-count u1))
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Update product stock
(define-public (update-stock (product-id uint) (new-stock uint))
  (let
    (
      (product-data (unwrap! (map-get? products product-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get producer product-data)) err-unauthorized)
    (map-set products
      product-id
      (merge product-data { stock: new-stock })
    )
    (ok true)
  )
)

;; Place an order
(define-public (place-order (product-id uint) (quantity uint))
  (let
    (
      (order-id (var-get next-order-id))
      (product-data (unwrap! (map-get? products product-id) err-not-found))
      (producer (get producer product-data))
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
      (total-price (* (get price product-data) quantity))
    )
    (asserts! (get available product-data) err-unauthorized)
    (asserts! (>= (get stock product-data) quantity) err-insufficient-stock)
    (asserts! (> quantity u0) err-invalid-input)
    (map-set orders
      order-id
      {
        order-id: order-id,
        buyer: tx-sender,
        product-id: product-id,
        quantity: quantity,
        total-price: total-price,
        status: status-pending,
        order-block: stacks-block-height,
        delivery-block: u0
      }
    )
    (map-set products
      product-id
      (merge product-data { stock: (- (get stock product-data) quantity) })
    )
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

;; Confirm order
(define-public (confirm-order (order-id uint))
  (let
    (
      (order-data (unwrap! (map-get? orders order-id) err-not-found))
      (product-data (unwrap! (map-get? products (get product-id order-data)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get producer product-data)) err-unauthorized)
    (asserts! (is-eq (get status order-data) status-pending) err-invalid-input)
    (map-set orders
      order-id
      (merge order-data { status: status-confirmed })
    )
    (ok true)
  )
)

;; Complete delivery
(define-public (complete-delivery (order-id uint))
  (let
    (
      (order-data (unwrap! (map-get? orders order-id) err-not-found))
      (product-data (unwrap! (map-get? products (get product-id order-data)) err-not-found))
      (producer (get producer product-data))
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
    )
    (asserts! (is-eq tx-sender producer) err-unauthorized)
    (asserts! (is-eq (get status order-data) status-confirmed) err-invalid-input)
    (map-set orders
      order-id
      (merge order-data {
        status: status-delivered,
        delivery-block: stacks-block-height
      })
    )
    (map-set producers
      producer
      (merge producer-data { total-sales: (+ (get total-sales producer-data) (get total-price order-data)) })
    )
    (var-set total-sales (+ (var-get total-sales) (get total-price order-data)))
    (ok true)
  )
)

;; Rate a producer
(define-public (rate-producer (producer principal) (rating uint))
  (let
    (
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
      (current-total-rating (* (get rating producer-data) (get rating-count producer-data)))
      (new-rating-count (+ (get rating-count producer-data) u1))
      (new-average-rating (/ (+ current-total-rating rating) new-rating-count))
    )
    (asserts! (<= rating u10) err-invalid-input)
    (asserts! (> rating u0) err-invalid-input)
    (map-set producers
      producer
      (merge producer-data {
        rating: new-average-rating,
        rating-count: new-rating-count
      })
    )
    (ok true)
  )
)

;; Subscribe to CSA
(define-public (subscribe-csa (producer principal) (shares uint) (duration uint))
  (let
    (
      (subscription-id (var-get next-subscription-id))
      (producer-data (unwrap! (map-get? producers producer) err-not-found))
    )
    (asserts! (get verified producer-data) err-unauthorized)
    (asserts! (> shares u0) err-invalid-input)
    (asserts! (> duration u0) err-invalid-input)
    (map-set csa-subscriptions
      subscription-id
      {
        subscription-id: subscription-id,
        member: tx-sender,
        producer: producer,
        shares: shares,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration),
        active: true
      }
    )
    (var-set next-subscription-id (+ subscription-id u1))
    (ok subscription-id)
  )
)

;; Cancel CSA subscription
(define-public (cancel-subscription (subscription-id uint))
  (let
    (
      (subscription-data (unwrap! (map-get? csa-subscriptions subscription-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get member subscription-data)) err-unauthorized)
    (map-set csa-subscriptions
      subscription-id
      (merge subscription-data { active: false })
    )
    (ok true)
  )
)

