(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u102))

(define-data-var admin principal tx-sender)
(define-data-var household-count uint u0)
(define-data-var reading-count uint u0)

(define-map households { id: uint } { owner: principal, location: (string-ascii 128), created: uint })
(define-map appliances { id: uint } { household-id: uint, name: (string-ascii 64), category: (string-ascii 32) })
(define-map consumption-data { id: uint } { appliance-id: uint, kwh: uint, timestamp: uint })
(define-map behavior-insights { household-id: uint } { peak-hour: uint, avg-daily: uint, efficiency-score: uint })

(define-public (register-household (location (string-ascii 128)))
  (let ((hid (var-get household-count)))
    (begin
      (map-set households { id: hid } { owner: tx-sender, location: location, created: burn-block-height })
      (var-set household-count (+ hid u1))
      (ok hid)
    )
  )
)

(define-public (add-appliance (household-id uint) (name (string-ascii 64)) (category (string-ascii 32)))
  (match (map-get? households { id: household-id })
    household
    (if (is-eq (get owner household) tx-sender)
      (let ((aid (var-get reading-count)))
        (begin
          (map-set appliances { id: aid } { household-id: household-id, name: name, category: category })
          (var-set reading-count (+ aid u1))
          (ok aid)
        )
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (record-consumption (appliance-id uint) (kwh uint))
  (match (map-get? appliances { id: appliance-id })
    appliance
    (let ((hid (get household-id appliance)))
      (match (map-get? households { id: hid })
        household
        (if (is-eq (get owner household) tx-sender)
          (let ((rid (var-get reading-count)))
            (begin
              (map-set consumption-data { id: rid } { appliance-id: appliance-id, kwh: kwh, timestamp: burn-block-height })
              (var-set reading-count (+ rid u1))
              (ok rid)
            )
          )
          ERR-UNAUTHORIZED
        )
        ERR-NOT-FOUND
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (update-insights (household-id uint) (peak-hour uint) (avg-daily uint) (score uint))
  (if (is-eq (var-get admin) tx-sender)
    (begin
      (map-set behavior-insights { household-id: household-id } { peak-hour: peak-hour, avg-daily: avg-daily, efficiency-score: score })
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-read-only (get-household (id uint))
  (map-get? households { id: id })
)

(define-read-only (get-appliance (id uint))
  (map-get? appliances { id: id })
)

(define-read-only (get-consumption (id uint))
  (map-get? consumption-data { id: id })
)

(define-read-only (get-insights (household-id uint))
  (map-get? behavior-insights { household-id: household-id })
)