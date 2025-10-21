;; License Manager Smart Contract
;; Manages professional licenses with automatic renewal processing and compliance verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-license (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-license-suspended (err u105))
(define-constant err-license-expired (err u106))
(define-constant err-insufficient-ce (err u107))
(define-constant err-renewal-blocked (err u108))

;; License Status Constants
(define-constant status-active u1)
(define-constant status-expired u2)
(define-constant status-suspended u3)
(define-constant status-revoked u4)
(define-constant status-inactive u5)
(define-constant status-probation u6)

;; Professional Type Constants
(define-constant prof-medical u1)
(define-constant prof-legal u2)
(define-constant prof-engineering u3)
(define-constant prof-accounting u4)
(define-constant prof-education u5)
(define-constant prof-mental-health u6)
(define-constant prof-nursing u7)
(define-constant prof-pharmacy u8)
(define-constant prof-architecture u9)

;; Disciplinary Action Types
(define-constant action-warning u1)
(define-constant action-fine u2)
(define-constant action-probation u3)
(define-constant action-suspension u4)
(define-constant action-revocation u5)
(define-constant action-remediation u6)

;; Data Variables
(define-data-var next-license-id uint u1)
(define-data-var next-ce-record-id uint u1)
(define-data-var next-disciplinary-id uint u1)
(define-data-var next-renewal-id uint u1)
(define-data-var total-licenses uint u0)
(define-data-var total-active-licenses uint u0)
(define-data-var total-disciplinary-actions uint u0)

;; Data Maps
;; Professional license information
(define-map professional-licenses
  { license-id: uint }
  {
    licensee: principal,
    license-number: (string-ascii 50),
    professional-type: uint,
    specialization: (string-ascii 100),
    issuing-authority: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    renewal-date: uint,
    status: uint,
    license-level: (string-ascii 50),
    practice-locations: (list 5 (string-ascii 100)),
    ce-required-hours: uint,
    ce-completed-hours: uint,
    last-updated: uint,
    fees-paid: uint
  }
)

;; License number to ID mapping
(define-map license-number-to-id
  { license-number: (string-ascii 50) }
  { license-id: uint }
)

;; Licensee to license mapping
(define-map licensee-to-license
  { licensee: principal }
  { license-id: uint }
)

;; Authorized licensing boards and authorities
(define-map authorized-boards
  { board: principal }
  {
    board-name: (string-ascii 100),
    jurisdiction: (string-ascii 50),
    professional-types: (list 10 uint),
    authorization-date: uint,
    active: bool,
    licenses-issued: uint
  }
)

;; Continuing Education records
(define-map ce-records
  { ce-record-id: uint }
  {
    license-id: uint,
    course-title: (string-ascii 200),
    provider: (string-ascii 100),
    completion-date: uint,
    credit-hours: uint,
    course-type: (string-ascii 50),
    verification-code: (string-ascii 50),
    approved-by: principal,
    renewal-cycle: uint
  }
)

;; Disciplinary actions and sanctions
(define-map disciplinary-actions
  { disciplinary-id: uint }
  {
    license-id: uint,
    action-type: uint,
    violation-description: (string-ascii 500),
    action-date: uint,
    effective-date: uint,
    end-date: (optional uint),
    fine-amount: uint,
    issuing-board: principal,
    case-number: (string-ascii 50),
    public-record: bool,
    remediation-required: bool,
    appeal-deadline: uint
  }
)

;; License renewals and processing
(define-map license-renewals
  { renewal-id: uint }
  {
    license-id: uint,
    renewal-date: uint,
    new-expiry-date: uint,
    ce-hours-verified: uint,
    background-check: bool,
    fees-amount: uint,
    processing-board: principal,
    renewal-type: (string-ascii 50),
    conditions: (optional (string-ascii 200)),
    approved: bool
  }
)

;; CE providers and approved courses
(define-map approved-ce-providers
  { provider-id: uint }
  {
    provider-name: (string-ascii 100),
    accreditation: (string-ascii 100),
    professional-types: (list 10 uint),
    courses-offered: uint,
    approval-date: uint,
    active: bool
  }
)

;; Professional qualifications and certifications
(define-map professional-qualifications
  { license-id: uint }
  {
    education-level: (string-ascii 100),
    institution: (string-ascii 150),
    graduation-date: uint,
    board-certifications: (list 5 (string-ascii 100)),
    additional-credentials: (list 10 (string-ascii 100)),
    experience-years: uint,
    background-check-date: uint,
    references-verified: bool
  }
)

(define-data-var next-provider-id uint u1)

;; Private Functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

;; Check if caller is authorized licensing board
(define-private (is-authorized-board (board principal))
  (match (map-get? authorized-boards { board: board })
    board-info (get active board-info)
    false
  )
)

;; Get current timestamp
(define-private (get-current-time)
  stacks-block-height
)

;; Validate license data
(define-private (validate-license-data
                  (license-number (string-ascii 50))
                  (professional-type uint)
                  (expiry-date uint))
  (and
    (> (len license-number) u0)
    (and (>= professional-type u1) (<= professional-type u9))
    (> expiry-date (get-current-time))
  )
)

;; Check if license is active and valid
(define-private (is-license-active (license-info (tuple (licensee principal) (license-number (string-ascii 50)) (professional-type uint) (specialization (string-ascii 100)) (issuing-authority (string-ascii 100)) (issue-date uint) (expiry-date uint) (renewal-date uint) (status uint) (license-level (string-ascii 50)) (practice-locations (list 5 (string-ascii 100))) (ce-required-hours uint) (ce-completed-hours uint) (last-updated uint) (fees-paid uint))))
  (and
    (is-eq (get status license-info) status-active)
    (> (get expiry-date license-info) (get-current-time))
  )
)

;; Check CE requirements completion
(define-private (check-ce-compliance (license-info (tuple (licensee principal) (license-number (string-ascii 50)) (professional-type uint) (specialization (string-ascii 100)) (issuing-authority (string-ascii 100)) (issue-date uint) (expiry-date uint) (renewal-date uint) (status uint) (license-level (string-ascii 50)) (practice-locations (list 5 (string-ascii 100))) (ce-required-hours uint) (ce-completed-hours uint) (last-updated uint) (fees-paid uint))))
  (>= (get ce-completed-hours license-info) (get ce-required-hours license-info))
)

;; Calculate renewal fee based on license type
(define-private (calculate-renewal-fee (professional-type uint))
  (if (is-eq professional-type prof-medical)
    u500
    (if (is-eq professional-type prof-legal)
      u400
      (if (is-eq professional-type prof-engineering)
        u300
        u200
      )
    )
  )
)

;; Public Functions

;; Register authorized licensing board
(define-public (register-licensing-board
                 (board principal)
                 (board-name (string-ascii 100))
                 (jurisdiction (string-ascii 50))
                 (professional-types (list 10 uint)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set authorized-boards
      { board: board }
      {
        board-name: board-name,
        jurisdiction: jurisdiction,
        professional-types: professional-types,
        authorization-date: (get-current-time),
        active: true,
        licenses-issued: u0
      }
    )
    (ok true)
  )
)

;; Issue new professional license
(define-public (issue-license
                 (licensee principal)
                 (license-number (string-ascii 50))
                 (professional-type uint)
                 (specialization (string-ascii 100))
                 (expiry-date uint)
                 (license-level (string-ascii 50))
                 (practice-locations (list 5 (string-ascii 100)))
                 (ce-required-hours uint))
  (let
    (
      (license-id (var-get next-license-id))
      (current-time (get-current-time))
    )
    (begin
      ;; Verify caller is authorized board
      (asserts! (is-authorized-board tx-sender) err-unauthorized)
      
      ;; Validate license data
      (asserts! (validate-license-data license-number professional-type expiry-date) err-invalid-license)
      
      ;; Check license number doesn't exist
      (asserts! (is-none (map-get? license-number-to-id { license-number: license-number })) err-already-exists)
      
      ;; Create license record
      (map-set professional-licenses
        { license-id: license-id }
        {
          licensee: licensee,
          license-number: license-number,
          professional-type: professional-type,
          specialization: specialization,
          issuing-authority: "State Licensing Board",
          issue-date: current-time,
          expiry-date: expiry-date,
          renewal-date: current-time,
          status: status-active,
          license-level: license-level,
          practice-locations: practice-locations,
          ce-required-hours: ce-required-hours,
          ce-completed-hours: u0,
          last-updated: current-time,
          fees-paid: u0
        }
      )
      
      ;; Create mappings
      (map-set license-number-to-id
        { license-number: license-number }
        { license-id: license-id }
      )
      
      (map-set licensee-to-license
        { licensee: licensee }
        { license-id: license-id }
      )
      
      ;; Update board statistics
      (match (map-get? authorized-boards { board: tx-sender })
        board-info
          (map-set authorized-boards
            { board: tx-sender }
            (merge board-info { licenses-issued: (+ (get licenses-issued board-info) u1) })
          )
        false
      )
      
      ;; Update counters
      (var-set next-license-id (+ license-id u1))
      (var-set total-licenses (+ (var-get total-licenses) u1))
      (var-set total-active-licenses (+ (var-get total-active-licenses) u1))
      
      (ok license-id)
    )
  )
)

;; Add continuing education credits
(define-public (add-ce-credits
                 (license-id uint)
                 (course-title (string-ascii 200))
                 (provider (string-ascii 100))
                 (credit-hours uint)
                 (course-type (string-ascii 50))
                 (verification-code (string-ascii 50)))
  (let
    (
      (ce-record-id (var-get next-ce-record-id))
      (current-time (get-current-time))
      (license-info (unwrap! (map-get? professional-licenses { license-id: license-id }) err-not-found))
    )
    (begin
      ;; Verify caller is authorized board or licensee
      (asserts! (or
        (is-authorized-board tx-sender)
        (is-eq tx-sender (get licensee license-info))
      ) err-unauthorized)
      
      ;; Add CE record
      (map-set ce-records
        { ce-record-id: ce-record-id }
        {
          license-id: license-id,
          course-title: course-title,
          provider: provider,
          completion-date: current-time,
          credit-hours: credit-hours,
          course-type: course-type,
          verification-code: verification-code,
          approved-by: tx-sender,
          renewal-cycle: (get renewal-date license-info)
        }
      )
      
      ;; Update license CE hours
      (map-set professional-licenses
        { license-id: license-id }
        (merge license-info {
          ce-completed-hours: (+ (get ce-completed-hours license-info) credit-hours),
          last-updated: current-time
        })
      )
      
      (var-set next-ce-record-id (+ ce-record-id u1))
      
      (ok ce-record-id)
    )
  )
)

;; Process disciplinary action
(define-public (process-disciplinary-action
                 (license-id uint)
                 (action-type uint)
                 (violation-description (string-ascii 500))
                 (effective-date uint)
                 (end-date (optional uint))
                 (fine-amount uint)
                 (case-number (string-ascii 50))
                 (public-record bool))
  (let
    (
      (disciplinary-id (var-get next-disciplinary-id))
      (current-time (get-current-time))
      (license-info (unwrap! (map-get? professional-licenses { license-id: license-id }) err-not-found))
      (new-status (if (>= action-type action-suspension)
                    (if (is-eq action-type action-revocation) status-revoked status-suspended)
                    (if (is-eq action-type action-probation) status-probation status-active)
                  ))
    )
    (begin
      ;; Verify caller is authorized board
      (asserts! (is-authorized-board tx-sender) err-unauthorized)
      
      ;; Record disciplinary action
      (map-set disciplinary-actions
        { disciplinary-id: disciplinary-id }
        {
          license-id: license-id,
          action-type: action-type,
          violation-description: violation-description,
          action-date: current-time,
          effective-date: effective-date,
          end-date: end-date,
          fine-amount: fine-amount,
          issuing-board: tx-sender,
          case-number: case-number,
          public-record: public-record,
          remediation-required: (>= action-type action-probation),
          appeal-deadline: (+ current-time u30) ;; 30 blocks appeal window
        }
      )
      
      ;; Update license status
      (map-set professional-licenses
        { license-id: license-id }
        (merge license-info {
          status: new-status,
          last-updated: current-time
        })
      )
      
      ;; Update active license count if suspended/revoked
      (if (> new-status status-active)
        (var-set total-active-licenses (- (var-get total-active-licenses) u1))
        true
      )
      
      (var-set next-disciplinary-id (+ disciplinary-id u1))
      (var-set total-disciplinary-actions (+ (var-get total-disciplinary-actions) u1))
      
      (ok disciplinary-id)
    )
  )
)

;; Process license renewal
(define-public (process-renewal
                 (license-id uint)
                 (new-expiry-date uint)
                 (background-check bool)
                 (renewal-type (string-ascii 50))
                 (conditions (optional (string-ascii 200))))
  (let
    (
      (renewal-id (var-get next-renewal-id))
      (current-time (get-current-time))
      (license-info (unwrap! (map-get? professional-licenses { license-id: license-id }) err-not-found))
      (renewal-fee (calculate-renewal-fee (get professional-type license-info)))
      (ce-compliant (check-ce-compliance license-info))
      (can-renew (and
        (is-eq (get status license-info) status-active)
        ce-compliant
        background-check
      ))
    )
    (begin
      ;; Verify caller is authorized board
      (asserts! (is-authorized-board tx-sender) err-unauthorized)
      
      ;; Check renewal eligibility
      (asserts! can-renew err-renewal-blocked)
      
      ;; Record renewal
      (map-set license-renewals
        { renewal-id: renewal-id }
        {
          license-id: license-id,
          renewal-date: current-time,
          new-expiry-date: new-expiry-date,
          ce-hours-verified: (get ce-completed-hours license-info),
          background-check: background-check,
          fees-amount: renewal-fee,
          processing-board: tx-sender,
          renewal-type: renewal-type,
          conditions: conditions,
          approved: true
        }
      )
      
      ;; Update license with renewal information
      (map-set professional-licenses
        { license-id: license-id }
        (merge license-info {
          expiry-date: new-expiry-date,
          renewal-date: current-time,
          ce-completed-hours: u0, ;; Reset CE hours for next cycle
          last-updated: current-time,
          fees-paid: (+ (get fees-paid license-info) renewal-fee)
        })
      )
      
      (var-set next-renewal-id (+ renewal-id u1))
      
      (ok renewal-id)
    )
  )
)

;; Update license status
(define-public (update-license-status
                 (license-id uint)
                 (new-status uint))
  (let
    (
      (license-info (unwrap! (map-get? professional-licenses { license-id: license-id }) err-not-found))
      (current-time (get-current-time))
    )
    (begin
      ;; Verify caller is authorized board
      (asserts! (is-authorized-board tx-sender) err-unauthorized)
      
      ;; Update license status
      (map-set professional-licenses
        { license-id: license-id }
        (merge license-info {
          status: new-status,
          last-updated: current-time
        })
      )
      
      (ok true)
    )
  )
)

;; Read-only functions

;; Get license information
(define-read-only (get-license (license-id uint))
  (map-get? professional-licenses { license-id: license-id })
)

;; Get license by number
(define-read-only (get-license-by-number (license-number (string-ascii 50)))
  (match (map-get? license-number-to-id { license-number: license-number })
    license-mapping
      (let
        (
          (license-id (get license-id license-mapping))
        )
        (map-get? professional-licenses { license-id: license-id })
      )
    none
  )
)

;; Get license by licensee
(define-read-only (get-license-by-licensee (licensee principal))
  (match (map-get? licensee-to-license { licensee: licensee })
    licensee-mapping
      (let
        (
          (license-id (get license-id licensee-mapping))
        )
        (map-get? professional-licenses { license-id: license-id })
      )
    none
  )
)

;; Get CE record
(define-read-only (get-ce-record (ce-record-id uint))
  (map-get? ce-records { ce-record-id: ce-record-id })
)

;; Get disciplinary action
(define-read-only (get-disciplinary-action (disciplinary-id uint))
  (map-get? disciplinary-actions { disciplinary-id: disciplinary-id })
)

;; Get renewal information
(define-read-only (get-renewal-info (renewal-id uint))
  (map-get? license-renewals { renewal-id: renewal-id })
)

;; Get licensing board info
(define-read-only (get-board-info (board principal))
  (map-get? authorized-boards { board: board })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-licenses: (var-get total-licenses),
    total-active-licenses: (var-get total-active-licenses),
    total-disciplinary-actions: (var-get total-disciplinary-actions),
    next-license-id: (var-get next-license-id)
  }
)

;; Check if board is authorized
(define-read-only (is-board-authorized (board principal))
  (is-authorized-board board)
)

;; Check license validity
(define-read-only (verify-license (license-number (string-ascii 50)))
  (match (get-license-by-number license-number)
    license-info
      {
        valid: (is-license-active license-info),
        status: (get status license-info),
        expiry-date: (get expiry-date license-info),
        professional-type: (get professional-type license-info)
      }
    { valid: false, status: u0, expiry-date: u0, professional-type: u0 }
  )
)
