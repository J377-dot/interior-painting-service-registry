;; title: interior_painting_service_registry
;; version: 1.0.0
;; summary: Smart contract for Interior Painting Service Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

;; Data structures
(define-map painters
  { painter-id: uint }
  {
    name: (string-ascii 100),
    address: principal,
    hourly-rate: uint,
    experience-years: uint,
    rating: uint,
    registered-at: uint,
    active: bool
  }
)

(define-map service-requests
  { request-id: uint }
  {
    customer: principal,
    painter-id: uint,
    project-description: (string-ascii 256),
    estimated-hours: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: uint
  }
)

(define-map painter-reviews
  { request-id: uint }
  {
    reviewer: principal,
    painter-id: uint,
    rating: uint,
    comment: (string-ascii 200),
    review-date: uint
  }
)

;; State variables
(define-data-var next-painter-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var total-painters uint u0)

;; Register a new painter
(define-public (register-painter (name (string-ascii 100)) (hourly-rate uint) (experience-years uint))
  (let ((painter-id (var-get next-painter-id)))
    (if (> hourly-rate u0)
      (begin
        (map-set painters
          { painter-id: painter-id }
          {
            name: name,
            address: tx-sender,
            hourly-rate: hourly-rate,
            experience-years: experience-years,
            rating: u0,
            registered-at: burn-block-height,
            active: true
          }
        )
        (var-set next-painter-id (+ painter-id u1))
        (var-set total-painters (+ (var-get total-painters) u1))
        (ok painter-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Create a service request
(define-public (create-service-request (painter-id uint) (description (string-ascii 256)) (estimated-hours uint))
  (let ((request-id (var-get next-request-id)))
    (match (map-get? painters { painter-id: painter-id })
      painter-data
        (begin
          (map-set service-requests
            { request-id: request-id }
            {
              customer: tx-sender,
              painter-id: painter-id,
              project-description: description,
              estimated-hours: estimated-hours,
              status: "pending",
              created-at: burn-block-height,
              completed-at: u0
            }
          )
          (var-set next-request-id (+ request-id u1))
          (ok request-id)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Accept a service request (by painter)
(define-public (accept-request (request-id uint))
  (match (map-get? service-requests { request-id: request-id })
    request-data
      (match (map-get? painters { painter-id: (get painter-id request-data) })
        painter-data
          (if (is-eq (get address painter-data) tx-sender)
            (begin
              (map-set service-requests
                { request-id: request-id }
                (merge request-data { status: "accepted" })
              )
              (ok true)
            )
            (err ERR-UNAUTHORIZED)
          )
        (err ERR-NOT-FOUND)
      )
    (err ERR-NOT-FOUND)
  )
)

;; Complete a service request
(define-public (complete-request (request-id uint))
  (match (map-get? service-requests { request-id: request-id })
    request-data
      (if (is-eq (get customer request-data) tx-sender)
        (begin
          (map-set service-requests
            { request-id: request-id }
            (merge request-data { status: "completed", completed-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

;; Submit a review for a completed service
(define-public (submit-review (request-id uint) (rating uint) (comment (string-ascii 200)))
  (if (and (>= rating u1) (<= rating u5))
    (begin
      (map-set painter-reviews
        { request-id: request-id }
        {
          reviewer: tx-sender,
          painter-id: u0,
          rating: rating,
          comment: comment,
          review-date: burn-block-height
        }
      )
      (ok true)
    )
    (err ERR-INVALID-INPUT)
  )
)

;; Query: Get painter details
(define-read-only (get-painter (painter-id uint))
  (map-get? painters { painter-id: painter-id })
)

;; Query: Get service request details
(define-read-only (get-service-request (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

;; Query: Get total registered painters
(define-read-only (get-total-painters)
  (ok (var-get total-painters))
)
