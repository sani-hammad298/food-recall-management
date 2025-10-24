(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))

(define-map recalls
  { recall-id: uint }
  {
    product-name: (string-ascii 100),
    coordinator: principal,
    status: (string-ascii 20),
    severity: (string-ascii 20),
    initiated-date: uint,
    affected-quantity: uint,
    disposal-status: (string-ascii 30)
  }
)

(define-map notifications
  { recall-id: uint, notification-id: uint }
  {
    recipient-type: (string-ascii 50),
    sent-date: uint,
    confirmation-received: bool
  }
)

(define-map disposal-records
  { recall-id: uint, disposal-id: uint }
  {
    quantity-disposed: uint,
    disposal-method: (string-ascii 50),
    disposal-date: uint,
    verified-by: principal
  }
)

(define-data-var recall-counter uint u0)
(define-data-var notification-counter uint u0)
(define-data-var disposal-counter uint u0)

(define-public (initiate-recall (product-name (string-ascii 100)) (severity (string-ascii 20)) (affected-quantity uint))
  (let
    (
      (new-recall-id (+ (var-get recall-counter) u1))
    )
    (asserts! (> (len product-name) u0) err-invalid-input)
    (asserts! (> affected-quantity u0) err-invalid-input)
    (map-set recalls
      { recall-id: new-recall-id }
      {
        product-name: product-name,
        coordinator: tx-sender,
        status: "active",
        severity: severity,
        initiated-date: burn-block-height,
        affected-quantity: affected-quantity,
        disposal-status: "pending"
      }
    )
    (var-set recall-counter new-recall-id)
    (ok new-recall-id)
  )
)

(define-public (send-notification (recall-id uint) (recipient-type (string-ascii 50)))
  (let
    (
      (recall (unwrap! (map-get? recalls { recall-id: recall-id }) err-not-found))
      (new-notification-id (+ (var-get notification-counter) u1))
    )
    (asserts! (is-eq (get coordinator recall) tx-sender) err-unauthorized)
    (asserts! (> (len recipient-type) u0) err-invalid-input)
    (map-set notifications
      { recall-id: recall-id, notification-id: new-notification-id }
      {
        recipient-type: recipient-type,
        sent-date: burn-block-height,
        confirmation-received: false
      }
    )
    (var-set notification-counter new-notification-id)
    (ok new-notification-id)
  )
)

(define-public (record-disposal (recall-id uint) (quantity-disposed uint) (disposal-method (string-ascii 50)))
  (let
    (
      (recall (unwrap! (map-get? recalls { recall-id: recall-id }) err-not-found))
      (new-disposal-id (+ (var-get disposal-counter) u1))
    )
    (asserts! (is-eq (get coordinator recall) tx-sender) err-unauthorized)
    (asserts! (> quantity-disposed u0) err-invalid-input)
    (map-set disposal-records
      { recall-id: recall-id, disposal-id: new-disposal-id }
      {
        quantity-disposed: quantity-disposed,
        disposal-method: disposal-method,
        disposal-date: burn-block-height,
        verified-by: tx-sender
      }
    )
    (var-set disposal-counter new-disposal-id)
    (ok new-disposal-id)
  )
)

(define-public (update-recall-status (recall-id uint) (new-status (string-ascii 20)))
  (let
    (
      (recall (unwrap! (map-get? recalls { recall-id: recall-id }) err-not-found))
    )
    (asserts! (is-eq (get coordinator recall) tx-sender) err-unauthorized)
    (map-set recalls
      { recall-id: recall-id }
      (merge recall { status: new-status })
    )
    (ok true)
  )
)

(define-public (confirm-notification (recall-id uint) (notification-id uint))
  (let
    (
      (notification (unwrap! (map-get? notifications { recall-id: recall-id, notification-id: notification-id }) err-not-found))
    )
    (map-set notifications
      { recall-id: recall-id, notification-id: notification-id }
      (merge notification { confirmation-received: true })
    )
    (ok true)
  )
)

(define-read-only (get-recall (recall-id uint))
  (ok (map-get? recalls { recall-id: recall-id }))
)

(define-read-only (get-notification (recall-id uint) (notification-id uint))
  (ok (map-get? notifications { recall-id: recall-id, notification-id: notification-id }))
)

(define-read-only (get-disposal-record (recall-id uint) (disposal-id uint))
  (ok (map-get? disposal-records { recall-id: recall-id, disposal-id: disposal-id }))
)

(define-read-only (get-recall-count)
  (ok (var-get recall-counter))
)

