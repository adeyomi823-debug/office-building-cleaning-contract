;; title: office_building_cleaning_contract
;; version: 1.0.0
;; summary: Smart contract for Office Building Cleaning Contract

(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-contracts uint u0)

(define-map cleaning-contracts
  { contract-id: uint }
  {
    building-name: (string-ascii 100),
    contractor: principal,
    status: (string-ascii 20),
    monthly-rate: uint,
    created-at: uint,
    last-cleaned: uint
  }
)

(define-map contractor-payments
  { contractor: principal }
  {
    total-paid: uint,
    pending-amount: uint,
    last-payment-date: uint
  }
)

(define-map service-logs
  { log-id: uint }
  {
    contract-id: uint,
    service-date: uint,
    notes: (string-ascii 256),
    completed: bool
  }
)

(define-read-only (get-contract (contract-id uint))
  (map-get? cleaning-contracts { contract-id: contract-id })
)

(define-read-only (get-contractor-balance (contractor principal))
  (map-get? contractor-payments { contractor: contractor })
)

(define-read-only (get-total-contracts)
  (ok (var-get total-contracts))
)

(define-public (create-cleaning-contract (building-name (string-ascii 100)) (contractor principal) (monthly-rate uint))
  (let
    (
      (contract-id (+ (var-get total-contracts) u1))
    )
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set cleaning-contracts
          { contract-id: contract-id }
          {
            building-name: building-name,
            contractor: contractor,
            status: "active",
            monthly-rate: monthly-rate,
            created-at: burn-block-height,
            last-cleaned: burn-block-height
          }
        )
        (map-set contractor-payments
          { contractor: contractor }
          {
            total-paid: u0,
            pending-amount: monthly-rate,
            last-payment-date: burn-block-height
          }
        )
        (var-set total-contracts contract-id)
        (ok contract-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (log-cleaning-service (contract-id uint) (notes (string-ascii 256)))
  (let
    (
      (contract (map-get? cleaning-contracts { contract-id: contract-id }))
      (log-id (+ (var-get total-contracts) u1))
    )
    (match contract
      contract-data
      (if (is-eq tx-sender (get contractor contract-data))
        (begin
          (map-set cleaning-contracts
            { contract-id: contract-id }
            (merge contract-data { last-cleaned: burn-block-height })
          )
          (map-set service-logs
            { log-id: log-id }
            {
              contract-id: contract-id,
              service-date: burn-block-height,
              notes: notes,
              completed: true
            }
          )
          (ok log-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (process-payment (contractor principal) (amount uint))
  (let
    (
      (payment-info (map-get? contractor-payments { contractor: contractor }))
    )
    (if (is-eq tx-sender (var-get contract-owner))
      (match payment-info
        info
        (if (>= (get pending-amount info) amount)
          (begin
            (map-set contractor-payments
              { contractor: contractor }
              {
                total-paid: (+ (get total-paid info) amount),
                pending-amount: (- (get pending-amount info) amount),
                last-payment-date: burn-block-height
              }
            )
            (ok true)
          )
          (err ERR-INSUFFICIENT-BALANCE)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (update-contract-status (contract-id uint) (new-status (string-ascii 20)))
  (let
    (
      (contract (map-get? cleaning-contracts { contract-id: contract-id }))
    )
    (if (is-eq tx-sender (var-get contract-owner))
      (match contract
        contract-data
        (begin
          (map-set cleaning-contracts
            { contract-id: contract-id }
            (merge contract-data { status: new-status })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (renew-monthly-service (contract-id uint))
  (let
    (
      (contract (map-get? cleaning-contracts { contract-id: contract-id }))
    )
    (match contract
      contract-data
      (let
        (
          (contractor-addr (get contractor contract-data))
          (monthly-rate (get monthly-rate contract-data))
          (payment-info (map-get? contractor-payments { contractor: contractor-addr }))
        )
        (match payment-info
          info
          (begin
            (map-set contractor-payments
              { contractor: contractor-addr }
              {
                total-paid: (get total-paid info),
                pending-amount: (+ (get pending-amount info) monthly-rate),
                last-payment-date: (get last-payment-date info)
              }
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
