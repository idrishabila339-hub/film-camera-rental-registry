;; title: film_camera_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Film Camera Rental Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-RENTED (err u409))
(define-constant ERR-INVALID-RENTAL (err u400))

(define-data-var contract-owner principal tx-sender)
(define-data-var next-camera-id uint u1)
(define-data-var next-rental-id uint u1)

(define-map cameras
  { camera-id: uint }
  {
    model: (string-ascii 100),
    condition: (string-ascii 50),
    daily-rate: uint,
    owner: principal,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    camera-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    returned: bool
  }
)

(define-map rental-history
  { camera-id: uint }
  { total-rentals: uint, last-rental-block: uint }
)

(define-public (register-camera (model (string-ascii 100)) (condition (string-ascii 50)) (daily-rate uint))
  (let
    (
      (camera-id (var-get next-camera-id))
    )
    (map-set cameras
      { camera-id: camera-id }
      {
        model: model,
        condition: condition,
        daily-rate: daily-rate,
        owner: tx-sender,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-camera-id (+ camera-id u1))
    (ok camera-id)
  )
)

(define-public (rent-camera (camera-id uint) (rental-days uint))
  (let
    (
      (camera (map-get? cameras { camera-id: camera-id }))
      (rental-id (var-get next-rental-id))
      (total-cost (if (is-some camera)
        (* rental-days (get daily-rate (unwrap! camera ERR-NOT-FOUND)))
        u0
      ))
    )
    (match camera
      camera-data
      (if (get available camera-data)
        (begin
          (map-set rentals
            { rental-id: rental-id }
            {
              camera-id: camera-id,
              renter: tx-sender,
              start-block: burn-block-height,
              end-block: (+ burn-block-height (* rental-days u144)),
              total-cost: total-cost,
              returned: false
            }
          )
          (map-set cameras
            { camera-id: camera-id }
            (merge camera-data { available: false })
          )
          (var-set next-rental-id (+ rental-id u1))
          (ok rental-id)
        )
        ERR-ALREADY-RENTED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (return-camera (rental-id uint))
  (let
    (
      (rental (map-get? rentals { rental-id: rental-id }))
    )
    (match rental
      rental-data
      (if (not (get returned rental-data))
        (let
          (
            (camera-id (get camera-id rental-data))
            (camera (map-get? cameras { camera-id: camera-id }))
          )
          (match camera
            camera-data
            (begin
              (map-set rentals
                { rental-id: rental-id }
                (merge rental-data { returned: true })
              )
              (map-set cameras
                { camera-id: camera-id }
                (merge camera-data { available: true })
              )
              (ok true)
            )
            ERR-NOT-FOUND
          )
        )
        ERR-INVALID-RENTAL
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-camera-condition (camera-id uint) (new-condition (string-ascii 50)))
  (let
    (
      (camera (map-get? cameras { camera-id: camera-id }))
    )
    (match camera
      camera-data
      (if (is-eq tx-sender (get owner camera-data))
        (begin
          (map-set cameras
            { camera-id: camera-id }
            (merge camera-data { condition: new-condition })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-camera (camera-id uint))
  (map-get? cameras { camera-id: camera-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (is-camera-available (camera-id uint))
  (let
    (
      (camera (map-get? cameras { camera-id: camera-id }))
    )
    (match camera
      camera-data
      (ok (get available camera-data))
      ERR-NOT-FOUND
    )
  )
)
