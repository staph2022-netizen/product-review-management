;; Product Review Reputation Management

(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-rating (err u103))
(define-constant err-already-responded (err u104))

(define-map products
  { product-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    total-reviews: uint,
    average-rating: uint,
    positive-count: uint,
    negative-count: uint
  }
)

(define-map reviews
  { review-id: uint }
  {
    product-id: uint,
    reviewer: principal,
    rating: uint,
    review-text: (string-ascii 500),
    sentiment: (string-ascii 20),
    timestamp: uint,
    has-response: bool
  }
)

(define-map responses
  { review-id: uint }
  {
    response-text: (string-ascii 500),
    responder: principal,
    timestamp: uint
  }
)

(define-data-var product-counter uint u0)
(define-data-var review-counter uint u0)

(define-public (register-product (name (string-ascii 100)))
  (let
    (
      (product-id (+ (var-get product-counter) u1))
    )
    (map-set products
      { product-id: product-id }
      {
        name: name,
        owner: tx-sender,
        total-reviews: u0,
        average-rating: u0,
        positive-count: u0,
        negative-count: u0
      }
    )
    (var-set product-counter product-id)
    (ok product-id)
  )
)

(define-public (submit-review (product-id uint) (rating uint) (review-text (string-ascii 500)))
  (let
    (
      (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (review-id (+ (var-get review-counter) u1))
      (is-positive (>= rating u4))
      (sentiment (if is-positive "positive" "negative"))
      (new-total (+ (get total-reviews product-data) u1))
      (new-avg (/ (+ (* (get average-rating product-data) (get total-reviews product-data)) rating) new-total))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
    (map-set reviews
      { review-id: review-id }
      {
        product-id: product-id,
        reviewer: tx-sender,
        rating: rating,
        review-text: review-text,
        sentiment: sentiment,
        timestamp: stacks-block-height,
        has-response: false
      }
    )
    (map-set products
      { product-id: product-id }
      (merge product-data {
        total-reviews: new-total,
        average-rating: new-avg,
        positive-count: (if is-positive (+ (get positive-count product-data) u1) (get positive-count product-data)),
        negative-count: (if is-positive (get negative-count product-data) (+ (get negative-count product-data) u1))
      })
    )
    (var-set review-counter review-id)
    (ok review-id)
  )
)

(define-public (respond-to-review (review-id uint) (response-text (string-ascii 500)))
  (let
    (
      (review-data (unwrap! (map-get? reviews { review-id: review-id }) err-not-found))
      (product-data (unwrap! (map-get? products { product-id: (get product-id review-data) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner product-data)) err-unauthorized)
    (asserts! (not (get has-response review-data)) err-already-responded)
    (map-set responses
      { review-id: review-id }
      {
        response-text: response-text,
        responder: tx-sender,
        timestamp: stacks-block-height
      }
    )
    (map-set reviews
      { review-id: review-id }
      (merge review-data { has-response: true })
    )
    (ok true)
  )
)

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-review (review-id uint))
  (map-get? reviews { review-id: review-id })
)

(define-read-only (get-response (review-id uint))
  (map-get? responses { review-id: review-id })
)

(define-read-only (get-product-count)
  (ok (var-get product-counter))
)

(define-read-only (get-review-count)
  (ok (var-get review-counter))
)


;; title: review-reputation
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

