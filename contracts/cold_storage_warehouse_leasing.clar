;; title: cold_storage_warehouse_leasing
;; version: 1.0.0
;; summary: Smart contract for Cold Storage Warehouse Leasing

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LEASE u400)
(define-constant ERR-LEASE-ACTIVE u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-map warehouses
  { warehouse-id: uint }
  { owner: principal, location: (string-ascii 100), capacity-sqft: uint, active: bool }
)

(define-map leases
  { lease-id: uint }
  { warehouse-id: uint, tenant: principal, start-block: uint, end-block: uint, monthly-rate: uint, active: bool }
)

(define-map lease-payments
  { lease-id: uint, payment-num: uint }
  { amount: uint, paid-block: uint, status: (string-ascii 20) }
)

(define-data-var warehouse-counter uint u0)
(define-data-var lease-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-warehouse (location (string-ascii 100)) (capacity-sqft uint))
  (let ((warehouse-id (var-get warehouse-counter)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set warehouses
          { warehouse-id: warehouse-id }
          { owner: tx-sender, location: location, capacity-sqft: capacity-sqft, active: true }
        )
        (var-set warehouse-counter (+ warehouse-id u1))
        (ok warehouse-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (create-lease (warehouse-id uint) (tenant principal) (duration-blocks uint) (monthly-rate uint))
  (let ((warehouse (map-get? warehouses { warehouse-id: warehouse-id })))
    (match warehouse
      warehouse-data
        (if (is-eq tx-sender (get owner warehouse-data))
          (let ((lease-id (var-get lease-counter)))
            (map-set leases
              { lease-id: lease-id }
              { warehouse-id: warehouse-id, tenant: tenant, start-block: burn-block-height, end-block: (+ burn-block-height duration-blocks), monthly-rate: monthly-rate, active: true }
            )
            (var-set lease-counter (+ lease-id u1))
            (ok lease-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-lease-payment (lease-id uint) (payment-num uint) (amount uint))
  (let ((lease (map-get? leases { lease-id: lease-id })))
    (match lease
      lease-data
        (if (is-eq tx-sender (get tenant lease-data))
          (begin
            (map-set lease-payments
              { lease-id: lease-id, payment-num: payment-num }
              { amount: amount, paid-block: burn-block-height, status: "paid" }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (terminate-lease (lease-id uint))
  (let ((lease (map-get? leases { lease-id: lease-id })))
    (match lease
      lease-data
        (if (and (is-eq tx-sender (get tenant lease-data)) (get active lease-data))
          (begin
            (map-set leases
              { lease-id: lease-id }
              (merge lease-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-warehouse (warehouse-id uint))
  (let ((warehouse (map-get? warehouses { warehouse-id: warehouse-id })))
    (match warehouse
      wh-data
        (if (is-eq tx-sender (get owner wh-data))
          (begin
            (map-set warehouses
              { warehouse-id: warehouse-id }
              (merge wh-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-warehouse (warehouse-id uint))
  (map-get? warehouses { warehouse-id: warehouse-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-lease-payment (lease-id uint) (payment-num uint))
  (map-get? lease-payments { lease-id: lease-id, payment-num: payment-num })
)
