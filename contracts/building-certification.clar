;; Green Building Certification Smart Contract
;; A comprehensive system for sustainable construction verification with material tracking,
;; energy performance monitoring, and certification maintenance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_BUILDING_NOT_FOUND (err u101))
(define-constant ERR_MATERIAL_NOT_FOUND (err u102))
(define-constant ERR_INVALID_PERFORMANCE_DATA (err u103))
(define-constant ERR_CERTIFICATION_EXPIRED (err u104))
(define-constant ERR_INSUFFICIENT_SCORE (err u105))

;; Data structures
(define-map buildings 
  { building-id: uint } 
  {
    owner: principal,
    location: (string-ascii 100),
    construction-date: uint,
    total-area: uint,
    certification-level: (string-ascii 20),
    certification-date: uint,
    expiry-date: uint,
    is-active: bool
  }
)

(define-map materials
  { building-id: uint, material-id: uint }
  {
    material-type: (string-ascii 50),
    quantity: uint,
    sustainability-score: uint,
    supplier: (string-ascii 100),
    verification-date: uint,
    is-verified: bool
  }
)

(define-map energy-performance
  { building-id: uint, period: uint }
  {
    energy-consumption: uint,
    renewable-percentage: uint,
    water-usage: uint,
    waste-reduction: uint,
    carbon-footprint: uint,
    performance-score: uint
  }
)

;; Data variables
(define-data-var building-counter uint u0)
(define-data-var material-counter uint u0)
(define-data-var min-certification-score uint u70)

;; Private functions
(define-private (calculate-building-score (building-id uint))
  (let (
    (material-score (get-material-average-score building-id))
    (energy-score (get-latest-energy-score building-id))
  )
    (/ (+ material-score energy-score) u2)
  )
)

(define-private (get-material-average-score (building-id uint))
  (let (
    (total-materials (get-building-material-count building-id))
  )
    (if (is-eq total-materials u0)
      u50  ;; Default score if no materials
      (get-materials-weighted-score building-id)
    )
  )
)

(define-private (get-building-material-count (building-id uint))
  ;; Simplified: returns mock count for demonstration
  u5
)

(define-private (get-materials-weighted-score (building-id uint))
  ;; Simplified: returns average sustainability score
  u75
)

(define-private (get-latest-energy-score (building-id uint))
  (match (map-get? energy-performance { building-id: building-id, period: u1 })
    energy-data (get performance-score energy-data)
    u60  ;; Default score if no energy data
  )
)

;; Public functions

;; Register a new building for certification
(define-public (register-building (location (string-ascii 100)) (total-area uint))
  (let (
    (building-id (+ (var-get building-counter) u1))
    (current-time burn-block-height)
  )
    (map-set buildings
      { building-id: building-id }
      {
        owner: tx-sender,
        location: location,
        construction-date: current-time,
        total-area: total-area,
        certification-level: "PENDING",
        certification-date: u0,
        expiry-date: u0,
        is-active: true
      }
    )
    (var-set building-counter building-id)
    (ok building-id)
  )
)

;; Add sustainable material to building
(define-public (add-material (building-id uint) (material-type (string-ascii 50)) 
                           (quantity uint) (sustainability-score uint) 
                           (supplier (string-ascii 100)))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    (material-id (+ (var-get material-counter) u1))
  )
    (asserts! (is-eq (get owner building) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= sustainability-score u100) ERR_INVALID_PERFORMANCE_DATA)
    
    (map-set materials
      { building-id: building-id, material-id: material-id }
      {
        material-type: material-type,
        quantity: quantity,
        sustainability-score: sustainability-score,
        supplier: supplier,
        verification-date: burn-block-height,
        is-verified: true
      }
    )
    (var-set material-counter material-id)
    (ok material-id)
  )
)

;; Record energy performance data
(define-public (record-energy-performance (building-id uint) (period uint) 
                                        (energy-consumption uint) (renewable-percentage uint)
                                        (water-usage uint) (waste-reduction uint)
                                        (carbon-footprint uint))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    (performance-score (calculate-performance-score renewable-percentage waste-reduction))
  )
    (asserts! (is-eq (get owner building) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= renewable-percentage u100) ERR_INVALID_PERFORMANCE_DATA)
    (asserts! (<= waste-reduction u100) ERR_INVALID_PERFORMANCE_DATA)
    
    (map-set energy-performance
      { building-id: building-id, period: period }
      {
        energy-consumption: energy-consumption,
        renewable-percentage: renewable-percentage,
        water-usage: water-usage,
        waste-reduction: waste-reduction,
        carbon-footprint: carbon-footprint,
        performance-score: performance-score
      }
    )
    (ok performance-score)
  )
)

;; Calculate performance score from renewable energy and waste reduction
(define-private (calculate-performance-score (renewable-pct uint) (waste-reduction-pct uint))
  (/ (+ (* renewable-pct u6) (* waste-reduction-pct u4)) u10)
)

;; Issue certification based on building score
(define-public (issue-certification (building-id uint))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    (building-score (calculate-building-score building-id))
    (certification-level (determine-certification-level building-score))
    (current-time burn-block-height)
    (expiry-time (+ current-time u52560))  ;; Approximately 1 year in blocks
  )
    (asserts! (is-eq (get owner building) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (>= building-score (var-get min-certification-score)) ERR_INSUFFICIENT_SCORE)
    
    (map-set buildings
      { building-id: building-id }
      (merge building {
        certification-level: certification-level,
        certification-date: current-time,
        expiry-date: expiry-time
      })
    )
    (ok { certification-level: certification-level, score: building-score })
  )
)

;; Determine certification level based on score
(define-private (determine-certification-level (score uint))
  (if (>= score u90)
    "PLATINUM"
    (if (>= score u80)
      "GOLD"
      (if (>= score u70)
        "SILVER"
        "BRONZE"
      )
    )
  )
)

;; Renew certification
(define-public (renew-certification (building-id uint))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    (current-score (calculate-building-score building-id))
    (new-level (determine-certification-level current-score))
    (current-time burn-block-height)
    (new-expiry (+ current-time u52560))
  )
    (asserts! (is-eq (get owner building) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (>= current-score (var-get min-certification-score)) ERR_INSUFFICIENT_SCORE)
    
    (map-set buildings
      { building-id: building-id }
      (merge building {
        certification-level: new-level,
        certification-date: current-time,
        expiry-date: new-expiry
      })
    )
    (ok { certification-level: new-level, score: current-score })
  )
)

;; Read-only functions

;; Get building information
(define-read-only (get-building (building-id uint))
  (map-get? buildings { building-id: building-id })
)

;; Get material information
(define-read-only (get-material (building-id uint) (material-id uint))
  (map-get? materials { building-id: building-id, material-id: material-id })
)

;; Get energy performance data
(define-read-only (get-energy-performance (building-id uint) (period uint))
  (map-get? energy-performance { building-id: building-id, period: period })
)

;; Check if certification is valid
(define-read-only (is-certification-valid (building-id uint))
  (match (map-get? buildings { building-id: building-id })
    building (let (
      (expiry (get expiry-date building))
      (current-time burn-block-height)
    )
      (and (> expiry u0) (< current-time expiry) (get is-active building))
    )
    false
  )
)

;; Get building sustainability score
(define-read-only (get-building-score (building-id uint))
  (ok (calculate-building-score building-id))
)

;; Get current building counter
(define-read-only (get-building-counter)
  (var-get building-counter)
)

;; Admin functions (only contract owner)

;; Update minimum certification score
(define-public (set-min-certification-score (new-score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-score u100) ERR_INVALID_PERFORMANCE_DATA)
    (var-set min-certification-score new-score)
    (ok new-score)
  )
)

;; Deactivate building certification
(define-public (deactivate-building (building-id uint))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set buildings
      { building-id: building-id }
      (merge building { is-active: false })
    )
    (ok true)
  )
)


;; title: building-certification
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

