;; BridgeDash Environmental Monitoring Platform
;; A decentralized platform for verifiable environmental impact tracking and funding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-measurement (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-not-authorized (err u105))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-measurement-threshold uint u1000)

;; Token Definitions
(define-fungible-token bridge-token)
(define-fungible-token dash-token)

;; Data Maps
(define-map monitoring-sites
  { site-id: uint }
  {
    owner: principal,
    location-hash: (buff 32), ;; Encrypted location for privacy
    sensor-type: (string-ascii 50),
    active: bool,
    total-measurements: uint,
    created-at: uint
  }
)

(define-map environmental-measurements
  { measurement-id: uint }
  {
    site-id: uint,
    metric-type: (string-ascii 50), ;; carbon, biodiversity, water-quality, air-quality
    value: uint,
    timestamp: uint,
    verified: bool,
    verifier: (optional principal)
  }
)

(define-map environmental-projects
  { project-id: uint }
  {
    creator: principal,
    name: (string-utf8 100),
    target-metric: (string-ascii 50),
    target-value: uint,
    current-value: uint,
    funding-goal: uint,
    funds-raised: uint,
    active: bool,
    created-at: uint
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    threshold: uint,
    reward-amount: uint,
    achieved: bool,
    achieved-at: (optional uint)
  }
)

;; Counters
(define-data-var next-site-id uint u1)
(define-data-var next-measurement-id uint u1)
(define-data-var next-project-id uint u1)

;; Read-only functions
(define-read-only (get-monitoring-site (site-id uint))
  (map-get? monitoring-sites { site-id: site-id })
)

(define-read-only (get-measurement (measurement-id uint))
  (map-get? environmental-measurements { measurement-id: measurement-id })
)

(define-read-only (get-project (project-id uint))
  (map-get? environmental-projects { project-id: project-id })
)

(define-read-only (get-bridge-balance (account principal))
  (ok (ft-get-balance bridge-token account))
)

(define-read-only (get-dash-balance (account principal))
  (ok (ft-get-balance dash-token account))
)

;; Public functions

;; Register a new monitoring site
(define-public (register-monitoring-site 
  (location-hash (buff 32))
  (sensor-type (string-ascii 50))
)
  (let
    (
      (site-id (var-get next-site-id))
    )
    (asserts! (is-none (map-get? monitoring-sites { site-id: site-id })) err-already-exists)
    
    (map-set monitoring-sites
      { site-id: site-id }
      {
        owner: tx-sender,
        location-hash: location-hash,
        sensor-type: sensor-type,
        active: true,
        total-measurements: u0,
        created-at: block-height
      }
    )
    
    (var-set next-site-id (+ site-id u1))
    (ok site-id)
  )
)

;; Submit environmental measurement
(define-public (submit-measurement
  (site-id uint)
  (metric-type (string-ascii 50))
  (value uint)
)
  (let
    (
      (site (unwrap! (map-get? monitoring-sites { site-id: site-id }) err-not-found))
      (measurement-id (var-get next-measurement-id))
    )
    (asserts! (is-eq (get owner site) tx-sender) err-not-authorized)
    (asserts! (get active site) err-not-authorized)
    (asserts! (>= value (var-get min-measurement-threshold)) err-invalid-measurement)
    
    ;; Record measurement
    (map-set environmental-measurements
      { measurement-id: measurement-id }
      {
        site-id: site-id,
        metric-type: metric-type,
        value: value,
        timestamp: block-height,
        verified: false,
        verifier: none
      }
    )
    
    ;; Update site statistics
    (map-set monitoring-sites
      { site-id: site-id }
      (merge site { total-measurements: (+ (get total-measurements site) u1) })
    )
    
    ;; Mint BRIDGE tokens as governance reward
    (try! (ft-mint? bridge-token u100 tx-sender))
    
    (var-set next-measurement-id (+ measurement-id u1))
    (ok measurement-id)
  )
)

;; Verify measurement (oracle/validator function)
(define-public (verify-measurement (measurement-id uint))
  (let
    (
      (measurement (unwrap! (map-get? environmental-measurements { measurement-id: measurement-id }) err-not-found))
    )
    (asserts! (not (get verified measurement)) err-already-exists)
    
    (map-set environmental-measurements
      { measurement-id: measurement-id }
      (merge measurement { 
        verified: true,
        verifier: (some tx-sender)
      })
    )
    
    ;; Mint DASH tokens as impact credits
    (try! (ft-mint? dash-token (get value measurement) tx-sender))
    
    (ok true)
  )
)

;; Create environmental project
(define-public (create-environmental-project
  (name (string-utf8 100))
  (target-metric (string-ascii 50))
  (target-value uint)
  (funding-goal uint)
)
  (let
    (
      (project-id (var-get next-project-id))
    )
    (map-set environmental-projects
      { project-id: project-id }
      {
        creator: tx-sender,
        name: name,
        target-metric: target-metric,
        target-value: target-value,
        current-value: u0,
        funding-goal: funding-goal,
        funds-raised: u0,
        active: true,
        created-at: block-height
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Fund environmental project
(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? environmental-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (get active project) err-not-authorized)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set environmental-projects
      { project-id: project-id }
      (merge project { 
        funds-raised: (+ (get funds-raised project) amount)
      })
    )
    
    ;; Mint BRIDGE governance tokens to funder
    (try! (ft-mint? bridge-token (/ amount u10) tx-sender))
    
    (ok true)
  )
)

;; Update project progress with verified measurement
(define-public (update-project-progress
  (project-id uint)
  (measurement-id uint)
)
  (let
    (
      (project (unwrap! (map-get? environmental-projects { project-id: project-id }) err-not-found))
      (measurement (unwrap! (map-get? environmental-measurements { measurement-id: measurement-id }) err-not-found))
    )
    (asserts! (get verified measurement) err-not-authorized)
    (asserts! (is-eq (get target-metric project) (get metric-type measurement)) err-invalid-measurement)
    
    ;; Update project current value
    (map-set environmental-projects
      { project-id: project-id }
      (merge project { 
        current-value: (+ (get current-value project) (get value measurement))
      })
    )
    
    (ok true)
  )
)

;; Distribute milestone reward
(define-public (distribute-milestone-reward
  (project-id uint)
  (milestone-id uint)
  (recipient principal)
  (amount uint)
)
  (let
    (
      (project (unwrap! (map-get? environmental-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-not-authorized)
    (asserts! (>= (get funds-raised project) amount) err-insufficient-funds)
    
    ;; Transfer funds from contract to recipient
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

(define-public (toggle-site-status (site-id uint))
  (let
    (
      (site (unwrap! (map-get? monitoring-sites { site-id: site-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set monitoring-sites
      { site-id: site-id }
      (merge site { active: (not (get active site)) })
    )
    (ok true)
  )
)

;; Initialize
(begin
  (try! (ft-mint? bridge-token u1000000 contract-owner))
  (try! (ft-mint? dash-token u1000000 contract-owner))
)