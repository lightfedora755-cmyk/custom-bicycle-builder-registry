;; title: custom_bicycle_builder_registry
;; version: 1.0.0
;; summary: Smart contract for Custom Bicycle Builder Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-builder-id uint u1)
(define-data-var total-builds uint u0)

(define-map builders
  { builder-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    rating: uint,
    completed-builds: uint,
    created-at: uint,
    active: bool
  }
)

(define-map builder-portfolio
  { builder-id: uint, build-index: uint }
  {
    bike-name: (string-ascii 100),
    frame-material: (string-ascii 30),
    price: uint,
    completed-at: uint
  }
)

(define-map builder-by-owner
  { owner: principal }
  { builder-id: uint }
)

(define-public (register-builder (name (string-ascii 100)) (specialty (string-ascii 50)))
  (let ((builder-id (var-get next-builder-id)))
    (if (is-some (map-get? builder-by-owner { owner: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set builders
          { builder-id: builder-id }
          {
            owner: tx-sender,
            name: name,
            specialty: specialty,
            rating: u0,
            completed-builds: u0,
            created-at: burn-block-height,
            active: true
          }
        )
        (map-set builder-by-owner
          { owner: tx-sender }
          { builder-id: builder-id }
        )
        (var-set next-builder-id (+ builder-id u1))
        (ok builder-id)
      )
    )
  )
)

(define-public (add-build-to-portfolio (bike-name (string-ascii 100)) (frame-material (string-ascii 30)) (price uint))
  (let ((builder-lookup (map-get? builder-by-owner { owner: tx-sender })))
    (match builder-lookup
      builder-info
      (let ((builder-id (get builder-id builder-info)))
        (match (map-get? builders { builder-id: builder-id })
          builder-data
          (let ((build-count (get completed-builds builder-data)))
            (map-set builder-portfolio
              { builder-id: builder-id, build-index: build-count }
              {
                bike-name: bike-name,
                frame-material: frame-material,
                price: price,
                completed-at: burn-block-height
              }
            )
            (map-set builders
              { builder-id: builder-id }
              (merge builder-data { completed-builds: (+ build-count u1) })
            )
            (var-set total-builds (+ (var-get total-builds) u1))
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (update-builder-rating (builder-id uint) (new-rating uint))
  (if (>= new-rating u6)
    (err ERR-INVALID-INPUT)
    (match (map-get? builders { builder-id: builder-id })
      builder-data
      (if (is-eq (get owner builder-data) tx-sender)
        (begin
          (map-set builders
            { builder-id: builder-id }
            (merge builder-data { rating: new-rating })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-builder)
  (match (map-get? builder-by-owner { owner: tx-sender })
    builder-info
    (let ((builder-id (get builder-id builder-info)))
      (match (map-get? builders { builder-id: builder-id })
        builder-data
        (begin
          (map-set builders
            { builder-id: builder-id }
            (merge builder-data { active: false })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-builder-info (builder-id uint))
  (map-get? builders { builder-id: builder-id })
)

(define-read-only (get-builder-by-owner (owner principal))
  (map-get? builder-by-owner { owner: owner })
)

(define-read-only (get-portfolio-item (builder-id uint) (build-index uint))
  (map-get? builder-portfolio { builder-id: builder-id, build-index: build-index })
)

(define-read-only (get-total-builds)
  (ok (var-get total-builds))
)
