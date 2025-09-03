
;; title: fee-manager
;; version: 1.0.0
;; summary: Property Management Fee Calculation System
;; description: A transparent fee structure system with service itemization, performance metrics, and cost justification for property managers

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_PROPERTY_NOT_FOUND (err u102))
(define-constant ERR_SERVICE_NOT_FOUND (err u103))
(define-constant ERR_INVALID_RATING (err u104))
(define-constant MAX_MANAGEMENT_FEE_PERCENT u20) ;; 20% max
(define-constant MIN_PERFORMANCE_RATING u1)
(define-constant MAX_PERFORMANCE_RATING u5)

;; data vars
(define-data-var contract-owner principal CONTRACT_OWNER)
(define-data-var base-management-fee uint u8) ;; 8% base fee

;; data maps
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    manager: principal,
    monthly-rent: uint,
    property-value: uint,
    management-fee-percent: uint,
    performance-rating: uint,
    is-active: bool
  }
)

(define-map service-fees
  { service-id: uint }
  {
    name: (string-ascii 50),
    base-cost: uint,
    description: (string-ascii 200),
    is-recurring: bool,
    category: (string-ascii 20)
  }
)

(define-map property-services
  { property-id: uint, service-id: uint }
  {
    quantity: uint,
    custom-rate: (optional uint),
    last-performed: uint,
    frequency: uint, ;; months between service
    performance-quality: uint ;; 1-5 rating
  }
)

(define-map performance-history
  { property-id: uint, period: uint }
  {
    tenant-satisfaction: uint,
    maintenance-response-time: uint,
    vacancy-rate: uint,
    rent-collection-rate: uint,
    overall-rating: uint
  }
)

;; public functions

;; Register a new property for management
(define-public (register-property (property-id uint) (owner principal) (monthly-rent uint) (property-value uint))
  (let ((management-fee (var-get base-management-fee)))
    (asserts! (> monthly-rent u0) ERR_INVALID_AMOUNT)
    (asserts! (> property-value u0) ERR_INVALID_AMOUNT)
    (map-set properties
      { property-id: property-id }
      {
        owner: owner,
        manager: tx-sender,
        monthly-rent: monthly-rent,
        property-value: property-value,
        management-fee-percent: management-fee,
        performance-rating: u3, ;; default neutral rating
        is-active: true
      }
    )
    (ok true)
  )
)

;; Add or update a service offering
(define-public (add-service (service-id uint) (name (string-ascii 50)) (base-cost uint) (description (string-ascii 200)) (is-recurring bool) (category (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (> base-cost u0) ERR_INVALID_AMOUNT)
    (map-set service-fees
      { service-id: service-id }
      {
        name: name,
        base-cost: base-cost,
        description: description,
        is-recurring: is-recurring,
        category: category
      }
    )
    (ok true)
  )
)

;; Assign a service to a property
(define-public (assign-service-to-property (property-id uint) (service-id uint) (quantity uint) (custom-rate (optional uint)))
  (let ((property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
        (service-data (unwrap! (map-get? service-fees { service-id: service-id }) ERR_SERVICE_NOT_FOUND)))
    (asserts! (or (is-eq tx-sender (get owner property-data)) (is-eq tx-sender (get manager property-data))) ERR_NOT_AUTHORIZED)
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (map-set property-services
      { property-id: property-id, service-id: service-id }
      {
        quantity: quantity,
        custom-rate: custom-rate,
        last-performed: stacks-block-height,
        frequency: u1, ;; default monthly
        performance-quality: u3 ;; default neutral
      }
    )
    (ok true)
  )
)

;; Update performance metrics for a property
(define-public (update-performance (property-id uint) (period uint) (tenant-satisfaction uint) (maintenance-response-time uint) (vacancy-rate uint) (rent-collection-rate uint))
  (let ((property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get manager property-data)) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= tenant-satisfaction MIN_PERFORMANCE_RATING) (<= tenant-satisfaction MAX_PERFORMANCE_RATING)) ERR_INVALID_RATING)
    (asserts! (<= vacancy-rate u100) ERR_INVALID_AMOUNT)
    (asserts! (<= rent-collection-rate u100) ERR_INVALID_AMOUNT)
    (let ((overall-rating (calculate-overall-rating tenant-satisfaction maintenance-response-time vacancy-rate rent-collection-rate)))
      (map-set performance-history
        { property-id: property-id, period: period }
        {
          tenant-satisfaction: tenant-satisfaction,
          maintenance-response-time: maintenance-response-time,
          vacancy-rate: vacancy-rate,
          rent-collection-rate: rent-collection-rate,
          overall-rating: overall-rating
        }
      )
      ;; Update property performance rating
      (map-set properties
        { property-id: property-id }
        (merge property-data { performance-rating: overall-rating })
      )
      (ok overall-rating)
    )
  )
)

;; Adjust management fee based on performance
(define-public (adjust-management-fee (property-id uint) (new-fee-percent uint))
  (let ((property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner property-data)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee-percent MAX_MANAGEMENT_FEE_PERCENT) ERR_INVALID_AMOUNT)
    (map-set properties
      { property-id: property-id }
      (merge property-data { management-fee-percent: new-fee-percent })
    )
    (ok true)
  )
)

;; read only functions

;; Calculate total monthly management fee for a property
(define-read-only (get-monthly-management-fee (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property-data 
    (let ((base-fee (* (get monthly-rent property-data) (get management-fee-percent property-data))))
      (ok (/ base-fee u100))
    )
    ERR_PROPERTY_NOT_FOUND
  )
)

;; Calculate service fees for a property
(define-read-only (get-service-fee-total (property-id uint) (service-id uint))
  (match (map-get? property-services { property-id: property-id, service-id: service-id })
    service-assignment
    (match (map-get? service-fees { service-id: service-id })
      service-data
      (let ((rate (default-to (get base-cost service-data) (get custom-rate service-assignment))))
        (ok (* rate (get quantity service-assignment)))
      )
      ERR_SERVICE_NOT_FOUND
    )
    ERR_SERVICE_NOT_FOUND
  )
)

;; Get comprehensive fee breakdown for a property
(define-read-only (get-fee-breakdown (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property-data
    (let (
      (management-fee-result (get-monthly-management-fee property-id))
      (management-fee (unwrap-panic management-fee-result))
    )
      (ok {
        property-id: property-id,
        monthly-rent: (get monthly-rent property-data),
        management-fee-percent: (get management-fee-percent property-data),
        management-fee: management-fee,
        performance-rating: (get performance-rating property-data),
        manager: (get manager property-data)
      })
    )
    ERR_PROPERTY_NOT_FOUND
  )
)

;; Get property performance metrics
(define-read-only (get-performance-metrics (property-id uint) (period uint))
  (map-get? performance-history { property-id: property-id, period: period })
)

;; Get property details
(define-read-only (get-property-details (property-id uint))
  (map-get? properties { property-id: property-id })
)

;; Get service details
(define-read-only (get-service-details (service-id uint))
  (map-get? service-fees { service-id: service-id })
)

;; Check if performance justifies current fee
(define-read-only (is-fee-justified (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property-data
    (let ((performance (get performance-rating property-data))
          (current-fee (get management-fee-percent property-data))
          (base-fee (var-get base-management-fee)))
      (ok (or 
        (and (>= performance u4) (<= current-fee (+ base-fee u3))) ;; High performance allows +3%
        (and (is-eq performance u3) (<= current-fee (+ base-fee u1))) ;; Average performance allows +1%
        (and (<= performance u2) (<= current-fee base-fee)) ;; Low performance, base fee only
      ))
    )
    ERR_PROPERTY_NOT_FOUND
  )
)

;; private functions

;; Calculate overall performance rating from individual metrics
(define-private (calculate-overall-rating (tenant-satisfaction uint) (maintenance-response-time uint) (vacancy-rate uint) (rent-collection-rate uint))
  (let (
    (satisfaction-score tenant-satisfaction)
    (response-score (if (<= maintenance-response-time u24) u5 (if (<= maintenance-response-time u48) u4 (if (<= maintenance-response-time u72) u3 (if (<= maintenance-response-time u120) u2 u1)))))
    (vacancy-score (if (<= vacancy-rate u5) u5 (if (<= vacancy-rate u10) u4 (if (<= vacancy-rate u15) u3 (if (<= vacancy-rate u25) u2 u1)))))
    (collection-score (if (>= rent-collection-rate u98) u5 (if (>= rent-collection-rate u95) u4 (if (>= rent-collection-rate u90) u3 (if (>= rent-collection-rate u85) u2 u1)))))
    (total-score (+ satisfaction-score (+ response-score (+ vacancy-score collection-score))))
  )
    (if (>= total-score u18) u5
    (if (>= total-score u15) u4
    (if (>= total-score u12) u3
    (if (>= total-score u9) u2 u1))))
  )
)

