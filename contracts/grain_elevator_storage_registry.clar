;; title: grain_elevator_storage_registry
;; version: 1.0.0
;; summary: Smart contract for Grain Elevator Storage Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-STORAGE-FULL u402)
(define-constant ERR-ALREADY-EXISTS u403)

(define-constant INITIAL-CAPACITY u1000000)

(define-map elevators
  { elevator-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    capacity: uint,
    current-storage: uint,
    created-at: uint
  }
)

(define-map grain-batches
  { batch-id: uint }
  {
    elevator-id: uint,
    grain-type: (string-ascii 50),
    quantity: uint,
    owner: principal,
    stored-at: uint,
    quality-grade: (string-ascii 10)
  }
)

(define-data-var next-elevator-id uint u1)
(define-data-var next-batch-id uint u1)

(define-public (register-elevator (name (string-ascii 100)) (capacity uint))
  (let ((elevator-id (var-get next-elevator-id)))
    (if (> capacity u0)
      (begin
        (map-set elevators
          { elevator-id: elevator-id }
          {
            owner: tx-sender,
            name: name,
            capacity: capacity,
            current-storage: u0,
            created-at: burn-block-height
          }
        )
        (var-set next-elevator-id (+ elevator-id u1))
        (ok elevator-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (store-grain (elevator-id uint) (grain-type (string-ascii 50)) (quantity uint) (quality-grade (string-ascii 10)))
  (let ((elevator (map-get? elevators { elevator-id: elevator-id })))
    (match elevator
      elevator-data
        (let ((available-space (- (get capacity elevator-data) (get current-storage elevator-data))))
          (if (>= available-space quantity)
            (begin
              (map-set grain-batches
                { batch-id: (var-get next-batch-id) }
                {
                  elevator-id: elevator-id,
                  grain-type: grain-type,
                  quantity: quantity,
                  owner: tx-sender,
                  stored-at: burn-block-height,
                  quality-grade: quality-grade
                }
              )
              (map-set elevators
                { elevator-id: elevator-id }
                (merge elevator-data { current-storage: (+ (get current-storage elevator-data) quantity) })
              )
              (var-set next-batch-id (+ (var-get next-batch-id) u1))
              (ok (var-get next-batch-id))
            )
            (err ERR-STORAGE-FULL)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (withdraw-grain (batch-id uint) (quantity uint))
  (let ((batch (map-get? grain-batches { batch-id: batch-id })))
    (match batch
      batch-data
        (if (is-eq (get owner batch-data) tx-sender)
          (if (<= quantity (get quantity batch-data))
            (let ((elevator-id (get elevator-id batch-data)))
              (map-set grain-batches
                { batch-id: batch-id }
                (merge batch-data { quantity: (- (get quantity batch-data) quantity) })
              )
              (let ((elevator (map-get? elevators { elevator-id: elevator-id })))
                (match elevator
                  elev-data
                    (begin
                      (map-set elevators
                        { elevator-id: elevator-id }
                        (merge elev-data { current-storage: (- (get current-storage elev-data) quantity) })
                      )
                      (ok true)
                    )
                  (err ERR-NOT-FOUND)
                )
              )
            )
            (err ERR-INVALID-AMOUNT)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-elevator-info (elevator-id uint))
  (map-get? elevators { elevator-id: elevator-id })
)

(define-read-only (get-batch-info (batch-id uint))
  (map-get? grain-batches { batch-id: batch-id })
)

(define-read-only (get-available-space (elevator-id uint))
  (let ((elevator (map-get? elevators { elevator-id: elevator-id })))
    (match elevator
      elevator-data (ok (- (get capacity elevator-data) (get current-storage elevator-data)))
      (err ERR-NOT-FOUND)
    )
  )
)
