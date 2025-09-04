;; Green Building Certification Smart Contract
;; Blockchain-verified sustainable construction practices

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-certification-expired (err u105))
(define-constant err-insufficient-score (err u106))

;; Data Variables
(define-data-var next-building-id uint u1)
(define-data-var next-auditor-id uint u1)
(define-data-var certification-fee uint u1000000) ;; 1 STX in microSTX

;; Data Maps
(define-map buildings
  { building-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    construction-type: (string-ascii 50),
    size: uint, ;; in square meters
    registration-block: uint,
    is-active: bool
  }
)

(define-map certifications
  { building-id: uint, cert-id: uint }
  {
    certification-level: (string-ascii 20), ;; PLATINUM, GOLD, SILVER, BRONZE
    sustainability-score: uint, ;; 0-100
    energy-efficiency: uint, ;; 0-100
    water-conservation: uint, ;; 0-100
    material-sustainability: uint, ;; 0-100
    indoor-air-quality: uint, ;; 0-100
    auditor-id: uint,
    issue-date: uint,
    expiry-date: uint,
    is-valid: bool
  }
)

(define-map certified-auditors
  { auditor-id: uint }
  {
    auditor-address: principal,
    name: (string-ascii 50),
    certification-authority: (string-ascii 50),
    specialization: (string-ascii 100),
    is-active: bool,
    registration-block: uint
  }
)

(define-map auditor-stats
  { auditor-id: uint }
  {
    total-certifications: uint,
    average-score: uint,
    last-activity: uint
  }
)

(define-map building-history
  { building-id: uint, entry-id: uint }
  {
    action: (string-ascii 50),
    details: (string-ascii 200),
    timestamp: uint,
    actor: principal
  }
)

;; Private Functions
(define-private (calculate-certification-level (score uint))
  (if (>= score u90)
    "PLATINUM"
    (if (>= score u80)
      "GOLD"
      (if (>= score u70)
        "SILVER"
        (if (>= score u60)
          "BRONZE"
          "NOT_CERTIFIED"))))
)

(define-private (calculate-overall-score (energy uint) (water uint) (material uint) (air uint))
  (/ (+ energy water material air) u4)
)

(define-private (is-certification-valid (building-id uint) (cert-id uint))
  (match (map-get? certifications { building-id: building-id, cert-id: cert-id })
    cert (and 
           (get is-valid cert)
           (> (get expiry-date cert) block-height))
    false)
)

(define-private (update-auditor-stats (auditor-id uint) (new-score uint))
  (let ((current-stats (default-to 
                         { total-certifications: u0, average-score: u0, last-activity: u0 }
                         (map-get? auditor-stats { auditor-id: auditor-id }))))
    (let ((total-certs (+ (get total-certifications current-stats) u1))
          (new-average (/ (+ (* (get average-score current-stats) (get total-certifications current-stats)) new-score) total-certs)))
      (map-set auditor-stats
        { auditor-id: auditor-id }
        {
          total-certifications: total-certs,
          average-score: new-average,
          last-activity: block-height
        })))
)

;; Public Functions

;; Register a new building
(define-public (register-building (location (string-ascii 100)) (construction-type (string-ascii 50)) (size uint))
  (let ((building-id (var-get next-building-id)))
    (asserts! (> size u0) err-invalid-input)
    (asserts! (> (len location) u0) err-invalid-input)
    (try! (stx-transfer? (var-get certification-fee) tx-sender contract-owner))
    (map-set buildings
      { building-id: building-id }
      {
        owner: tx-sender,
        location: location,
        construction-type: construction-type,
        size: size,
        registration-block: block-height,
        is-active: true
      })
    (var-set next-building-id (+ building-id u1))
    (ok building-id))
)

;; Register a certified auditor (only contract owner)
(define-public (register-auditor (auditor-address principal) (name (string-ascii 50)) 
                                (authority (string-ascii 50)) (specialization (string-ascii 100)))
  (asserts! (is-eq tx-sender contract-owner) err-owner-only)
  (let ((auditor-id (var-get next-auditor-id)))
    (map-set certified-auditors
      { auditor-id: auditor-id }
      {
        auditor-address: auditor-address,
        name: name,
        certification-authority: authority,
        specialization: specialization,
        is-active: true,
        registration-block: block-height
      })
    (var-set next-auditor-id (+ auditor-id u1))
    (ok auditor-id))
)

;; Issue green building certification
(define-public (issue-certification (building-id uint) (auditor-id uint) 
                                   (energy-efficiency uint) (water-conservation uint)
                                   (material-sustainability uint) (indoor-air-quality uint)
                                   (validity-period uint))
  (let ((building-info (unwrap! (map-get? buildings { building-id: building-id }) err-not-found))
        (auditor-info (unwrap! (map-get? certified-auditors { auditor-id: auditor-id }) err-not-found))
        (overall-score (calculate-overall-score energy-efficiency water-conservation material-sustainability indoor-air-quality))
        (cert-level (calculate-certification-level overall-score)))
    
    (asserts! (is-eq tx-sender (get auditor-address auditor-info)) err-unauthorized)
    (asserts! (get is-active auditor-info) err-unauthorized)
    (asserts! (get is-active building-info) err-not-found)
    (asserts! (and (<= energy-efficiency u100) (<= water-conservation u100) 
                   (<= material-sustainability u100) (<= indoor-air-quality u100)) err-invalid-input)
    (asserts! (>= overall-score u60) err-insufficient-score)
    
    (map-set certifications
      { building-id: building-id, cert-id: block-height }
      {
        certification-level: cert-level,
        sustainability-score: overall-score,
        energy-efficiency: energy-efficiency,
        water-conservation: water-conservation,
        material-sustainability: material-sustainability,
        indoor-air-quality: indoor-air-quality,
        auditor-id: auditor-id,
        issue-date: block-height,
        expiry-date: (+ block-height validity-period),
        is-valid: true
      })
    
    (update-auditor-stats auditor-id overall-score)
    (ok { cert-id: block-height, level: cert-level, score: overall-score }))
)

;; Revoke certification (auditor or owner only)
(define-public (revoke-certification (building-id uint) (cert-id uint) (reason (string-ascii 100)))
  (let ((cert-info (unwrap! (map-get? certifications { building-id: building-id, cert-id: cert-id }) err-not-found))
        (building-info (unwrap! (map-get? buildings { building-id: building-id }) err-not-found))
        (auditor-info (unwrap! (map-get? certified-auditors { auditor-id: (get auditor-id cert-info) }) err-not-found)))
    
    (asserts! (or (is-eq tx-sender contract-owner)
                  (is-eq tx-sender (get auditor-address auditor-info))
                  (is-eq tx-sender (get owner building-info))) err-unauthorized)
    
    (map-set certifications
      { building-id: building-id, cert-id: cert-id }
      (merge cert-info { is-valid: false }))
    
    (ok true))
)

;; Update certification fee (owner only)
(define-public (update-certification-fee (new-fee uint))
  (asserts! (is-eq tx-sender contract-owner) err-owner-only)
  (asserts! (> new-fee u0) err-invalid-input)
  (var-set certification-fee new-fee)
  (ok true)
)

;; Deactivate auditor (owner only)
(define-public (deactivate-auditor (auditor-id uint))
  (asserts! (is-eq tx-sender contract-owner) err-owner-only)
  (let ((auditor-info (unwrap! (map-get? certified-auditors { auditor-id: auditor-id }) err-not-found)))
    (map-set certified-auditors
      { auditor-id: auditor-id }
      (merge auditor-info { is-active: false }))
    (ok true))
)

;; Read-only Functions

(define-read-only (get-building-info (building-id uint))
  (map-get? buildings { building-id: building-id })
)

(define-read-only (get-certification (building-id uint) (cert-id uint))
  (map-get? certifications { building-id: building-id, cert-id: cert-id })
)

(define-read-only (get-auditor-info (auditor-id uint))
  (map-get? certified-auditors { auditor-id: auditor-id })
)

(define-read-only (get-auditor-stats (auditor-id uint))
  (map-get? auditor-stats { auditor-id: auditor-id })
)

(define-read-only (is-building-certified (building-id uint))
  (let ((latest-cert-id (- block-height u1)))
    (is-certification-valid building-id latest-cert-id))
)

(define-read-only (get-certification-fee)
  (var-get certification-fee)
)

(define-read-only (get-contract-owner)
  contract-owner
)