;; Building Energy Tracker
;; A smart contract for tracking building energy consumption and efficiency metrics

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-DATA (err u101))
(define-constant ERR-BUILDING-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))

;; Data Variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-building-id uint u1)

;; Data Maps
(define-map buildings
  { building-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    created-at: uint,
    is-active: bool
  }
)

(define-map energy-readings
  { building-id: uint, month: uint, year: uint }
  {
    consumption-kwh: uint,
    renewable-kwh: uint,
    efficiency-score: uint,
    recorded-by: principal,
    recorded-at: uint
  }
)

(define-map building-targets
  { building-id: uint }
  {
    target-consumption: uint,
    target-efficiency: uint,
    baseline-year: uint
  }
)

;; Authorization check
(define-private (is-authorized (building-id uint))
  (let ((building-data (map-get? buildings { building-id: building-id })))
    (match building-data
      building (or (is-eq tx-sender (var-get contract-owner)) 
                   (is-eq tx-sender (get owner building)))
      false
    )
  )
)

;; Register a new building
(define-public (register-building (name (string-ascii 100)) (location (string-ascii 200)))
  (let ((building-id (var-get next-building-id)))
    (asserts! (> (len name) u0) ERR-INVALID-DATA)
    (asserts! (> (len location) u0) ERR-INVALID-DATA)
    
    (map-set buildings
      { building-id: building-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    
    (var-set next-building-id (+ building-id u1))
    (ok building-id)
  )
)

;; Record energy consumption data
(define-public (record-energy-data (building-id uint) (month uint) (year uint) 
                                 (consumption-kwh uint) (renewable-kwh uint))
  (let ((building-exists (is-some (map-get? buildings { building-id: building-id }))))
    (asserts! building-exists ERR-BUILDING-NOT-FOUND)
    (asserts! (is-authorized building-id) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= month u1) (<= month u12)) ERR-INVALID-DATA)
    (asserts! (> year u2020) ERR-INVALID-DATA)
    (asserts! (<= renewable-kwh consumption-kwh) ERR-INVALID-DATA)
    
    (let ((efficiency-score (if (> consumption-kwh u0)
                               (/ (* renewable-kwh u100) consumption-kwh)
                               u0)))
      (map-set energy-readings
        { building-id: building-id, month: month, year: year }
        {
          consumption-kwh: consumption-kwh,
          renewable-kwh: renewable-kwh,
          efficiency-score: efficiency-score,
          recorded-by: tx-sender,
          recorded-at: stacks-block-height
        }
      )
      (ok efficiency-score)
    )
  )
)

;; Set efficiency targets for a building
(define-public (set-efficiency-targets (building-id uint) (target-consumption uint) (target-efficiency uint) (baseline-year uint))
  (begin
    (asserts! (is-some (map-get? buildings { building-id: building-id })) ERR-BUILDING-NOT-FOUND)
    (asserts! (is-authorized building-id) ERR-NOT-AUTHORIZED)
    (asserts! (<= target-efficiency u100) ERR-INVALID-DATA)
    (asserts! (> baseline-year u2020) ERR-INVALID-DATA)
    
    (map-set building-targets
      { building-id: building-id }
      {
        target-consumption: target-consumption,
        target-efficiency: target-efficiency,
        baseline-year: baseline-year
      }
    )
    (ok true)
  )
)

;; Get building information
(define-read-only (get-building (building-id uint))
  (map-get? buildings { building-id: building-id })
)

;; Get energy reading for a specific period
(define-read-only (get-energy-reading (building-id uint) (month uint) (year uint))
  (map-get? energy-readings { building-id: building-id, month: month, year: year })
)

;; Get efficiency targets
(define-read-only (get-efficiency-targets (building-id uint))
  (map-get? building-targets { building-id: building-id })
)

;; Calculate annual consumption
(define-read-only (calculate-annual-consumption (building-id uint) (year uint))
  (let (
    (jan (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u1, year: year }))))
    (feb (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u2, year: year }))))
    (mar (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u3, year: year }))))
    (apr (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u4, year: year }))))
    (may (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u5, year: year }))))
    (jun (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u6, year: year }))))
    (jul (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u7, year: year }))))
    (aug (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u8, year: year }))))
    (sep (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u9, year: year }))))
    (oct (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u10, year: year }))))
    (nov (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u11, year: year }))))
    (dec (default-to u0 (get consumption-kwh (map-get? energy-readings { building-id: building-id, month: u12, year: year }))))
  )
  (+ jan feb mar apr may jun jul aug sep oct nov dec))
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get next building ID
(define-read-only (get-next-building-id)
  (var-get next-building-id)
)


