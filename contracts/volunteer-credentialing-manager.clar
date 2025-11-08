;; title: volunteer-credentialing-manager
;; version: 1.0.0
;; summary: Emergency management platform for verifying volunteer credentials and coordinating disaster deployments
;; description: Manages volunteer registration, credential verification, training tracking, certification monitoring, and qualified deployment coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-invalid-value (err u105))
(define-constant err-expired (err u106))
(define-constant err-not-qualified (err u107))
(define-constant err-already-deployed (err u108))

;; Data Variables
(define-data-var total-volunteers uint u0)
(define-data-var total-credentials uint u0)
(define-data-var total-trainings uint u0)
(define-data-var total-deployments uint u0)
(define-data-var administrator principal contract-owner)

;; Data Maps

;; Volunteer profiles
(define-map volunteers
  { volunteer-id: principal }
  {
    name: (string-ascii 100),
    contact: (string-ascii 100),
    registered-at: uint,
    status: (string-ascii 20),
    background-check: bool,
    background-check-date: (optional uint),
    specialty: (string-ascii 50)
  }
)

;; Credentials (certifications, licenses, qualifications)
(define-map credentials
  { credential-id: uint }
  {
    volunteer: principal,
    credential-type: (string-ascii 50),
    credential-name: (string-ascii 100),
    issuing-org: (string-ascii 100),
    issued-date: uint,
    expiry-date: uint,
    status: (string-ascii 20),
    verified-by: (optional principal),
    verified-at: (optional uint)
  }
)

;; Training programs
(define-map trainings
  { training-id: uint }
  {
    volunteer: principal,
    training-name: (string-ascii 100),
    training-org: principal,
    completed-date: uint,
    competency-level: (string-ascii 20),
    certificate-number: (string-ascii 50),
    valid-until: uint
  }
)

;; Disaster events
(define-map disasters
  { disaster-id: uint }
  {
    disaster-type: (string-ascii 50),
    location: (string-ascii 100),
    severity: (string-ascii 20),
    start-date: uint,
    status: (string-ascii 20),
    coordinator: principal,
    required-skills: (string-ascii 200)
  }
)

;; Volunteer deployments
(define-map deployments
  { deployment-id: uint }
  {
    disaster-id: uint,
    volunteer: principal,
    assigned-role: (string-ascii 50),
    deployed-at: uint,
    expected-duration: uint,
    status: (string-ascii 20),
    coordinator: principal,
    completed-at: (optional uint)
  }
)

;; Authorized agencies (can verify credentials)
(define-map authorized-agencies
  { agency: principal }
  { authorized: bool, agency-name: (string-ascii 100) }
)

;; Authorized training organizations
(define-map authorized-trainers
  { trainer: principal }
  { authorized: bool, organization-name: (string-ascii 100) }
)

;; Authorized disaster coordinators
(define-map authorized-coordinators
  { coordinator: principal }
  { authorized: bool, jurisdiction: (string-ascii 100) }
)

(define-data-var credential-nonce uint u0)
(define-data-var training-nonce uint u0)
(define-data-var disaster-nonce uint u0)
(define-data-var deployment-nonce uint u0)

;; Public Functions

;; Register volunteer
(define-public (register-volunteer (name (string-ascii 100)) (contact (string-ascii 100)) (specialty (string-ascii 50)))
  (let
    (
      (volunteer-id tx-sender)
    )
    (asserts! (is-none (map-get? volunteers { volunteer-id: volunteer-id })) err-already-exists)
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        name: name,
        contact: contact,
        registered-at: block-height,
        status: "registered",
        background-check: false,
        background-check-date: none,
        specialty: specialty
      }
    )
    
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok volunteer-id)
  )
)

;; Submit credential
(define-public (submit-credential (credential-type (string-ascii 50)) (credential-name (string-ascii 100)) (issuing-org (string-ascii 100)) (issued-date uint) (expiry-date uint))
  (let
    (
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: tx-sender }) err-not-found))
      (credential-id (var-get credential-nonce))
    )
    (asserts! (> expiry-date block-height) err-invalid-value)
    
    (map-set credentials
      { credential-id: credential-id }
      {
        volunteer: tx-sender,
        credential-type: credential-type,
        credential-name: credential-name,
        issuing-org: issuing-org,
        issued-date: issued-date,
        expiry-date: expiry-date,
        status: "pending",
        verified-by: none,
        verified-at: none
      }
    )
    
    (var-set credential-nonce (+ credential-id u1))
    (var-set total-credentials (+ (var-get total-credentials) u1))
    (ok credential-id)
  )
)

;; Verify credential (by authorized agency)
(define-public (verify-credential (credential-id uint) (approved bool))
  (let
    (
      (credential (unwrap! (map-get? credentials { credential-id: credential-id }) err-not-found))
    )
    (asserts! (is-authorized-agency tx-sender) err-unauthorized)
    (asserts! (is-eq (get status credential) "pending") err-invalid-status)
    
    (map-set credentials
      { credential-id: credential-id }
      (merge credential {
        status: (if approved "verified" "rejected"),
        verified-by: (some tx-sender),
        verified-at: (some block-height)
      })
    )
    
    (ok approved)
  )
)

;; Complete background check
(define-public (complete-background-check (volunteer-id principal) (passed bool))
  (let
    (
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
    )
    (asserts! (is-authorized-agency tx-sender) err-unauthorized)
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer {
        background-check: passed,
        background-check-date: (some block-height),
        status: (if passed "cleared" "disqualified")
      })
    )
    
    (ok passed)
  )
)

;; Record training completion
(define-public (record-training (volunteer-id principal) (training-name (string-ascii 100)) (competency-level (string-ascii 20)) (certificate-number (string-ascii 50)) (valid-duration uint))
  (let
    (
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
      (training-id (var-get training-nonce))
    )
    (asserts! (is-authorized-trainer tx-sender) err-unauthorized)
    
    (map-set trainings
      { training-id: training-id }
      {
        volunteer: volunteer-id,
        training-name: training-name,
        training-org: tx-sender,
        completed-date: block-height,
        competency-level: competency-level,
        certificate-number: certificate-number,
        valid-until: (+ block-height valid-duration)
      }
    )
    
    (var-set training-nonce (+ training-id u1))
    (var-set total-trainings (+ (var-get total-trainings) u1))
    (ok training-id)
  )
)

;; Create disaster event
(define-public (create-disaster (disaster-type (string-ascii 50)) (location (string-ascii 100)) (severity (string-ascii 20)) (required-skills (string-ascii 200)))
  (let
    (
      (disaster-id (var-get disaster-nonce))
    )
    (asserts! (is-authorized-coordinator tx-sender) err-unauthorized)
    
    (map-set disasters
      { disaster-id: disaster-id }
      {
        disaster-type: disaster-type,
        location: location,
        severity: severity,
        start-date: block-height,
        status: "active",
        coordinator: tx-sender,
        required-skills: required-skills
      }
    )
    
    (var-set disaster-nonce (+ disaster-id u1))
    (ok disaster-id)
  )
)

;; Deploy volunteer to disaster
(define-public (deploy-volunteer (disaster-id uint) (volunteer-id principal) (assigned-role (string-ascii 50)) (expected-duration uint))
  (let
    (
      (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-not-found))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
      (deployment-id (var-get deployment-nonce))
    )
    (asserts! (is-authorized-coordinator tx-sender) err-unauthorized)
    (asserts! (is-eq (get status disaster) "active") err-invalid-status)
    (asserts! (get background-check volunteer) err-not-qualified)
    (asserts! (or (is-eq (get status volunteer) "cleared") (is-eq (get status volunteer) "qualified")) err-not-qualified)
    
    (map-set deployments
      { deployment-id: deployment-id }
      {
        disaster-id: disaster-id,
        volunteer: volunteer-id,
        assigned-role: assigned-role,
        deployed-at: block-height,
        expected-duration: expected-duration,
        status: "deployed",
        coordinator: tx-sender,
        completed-at: none
      }
    )
    
    ;; Update volunteer status
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { status: "deployed" })
    )
    
    (var-set deployment-nonce (+ deployment-id u1))
    (var-set total-deployments (+ (var-get total-deployments) u1))
    (ok deployment-id)
  )
)

;; Complete deployment
(define-public (complete-deployment (deployment-id uint))
  (let
    (
      (deployment (unwrap! (map-get? deployments { deployment-id: deployment-id }) err-not-found))
      (volunteer (unwrap! (map-get? volunteers { volunteer-id: (get volunteer deployment) }) err-not-found))
    )
    (asserts! (is-authorized-coordinator tx-sender) err-unauthorized)
    (asserts! (is-eq (get status deployment) "deployed") err-invalid-status)
    
    (map-set deployments
      { deployment-id: deployment-id }
      (merge deployment {
        status: "completed",
        completed-at: (some block-height)
      })
    )
    
    ;; Update volunteer status back to qualified
    (map-set volunteers
      { volunteer-id: (get volunteer deployment) }
      (merge volunteer { status: "qualified" })
    )
    
    (ok true)
  )
)

;; Close disaster event
(define-public (close-disaster (disaster-id uint))
  (let
    (
      (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator disaster)) err-unauthorized)
    (asserts! (is-eq (get status disaster) "active") err-invalid-status)
    
    (map-set disasters
      { disaster-id: disaster-id }
      (merge disaster { status: "closed" })
    )
    
    (ok true)
  )
)

;; Authorize agency
(define-public (authorize-agency (agency principal) (agency-name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get administrator)) err-owner-only)
    (ok (map-set authorized-agencies
      { agency: agency }
      { authorized: true, agency-name: agency-name }
    ))
  )
)

;; Authorize training organization
(define-public (authorize-trainer (trainer principal) (organization-name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get administrator)) err-owner-only)
    (ok (map-set authorized-trainers
      { trainer: trainer }
      { authorized: true, organization-name: organization-name }
    ))
  )
)

;; Authorize disaster coordinator
(define-public (authorize-coordinator (coordinator principal) (jurisdiction (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get administrator)) err-owner-only)
    (ok (map-set authorized-coordinators
      { coordinator: coordinator }
      { authorized: true, jurisdiction: jurisdiction }
    ))
  )
)

;; Read-only Functions

;; Get volunteer profile
(define-read-only (get-volunteer (volunteer-id principal))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

;; Get credential details
(define-read-only (get-credential (credential-id uint))
  (map-get? credentials { credential-id: credential-id })
)

;; Get training record
(define-read-only (get-training (training-id uint))
  (map-get? trainings { training-id: training-id })
)

;; Get disaster details
(define-read-only (get-disaster (disaster-id uint))
  (map-get? disasters { disaster-id: disaster-id })
)

;; Get deployment details
(define-read-only (get-deployment (deployment-id uint))
  (map-get? deployments { deployment-id: deployment-id })
)

;; Get total volunteers
(define-read-only (get-total-volunteers)
  (ok (var-get total-volunteers))
)

;; Get total credentials
(define-read-only (get-total-credentials)
  (ok (var-get total-credentials))
)

;; Get total trainings
(define-read-only (get-total-trainings)
  (ok (var-get total-trainings))
)

;; Get total deployments
(define-read-only (get-total-deployments)
  (ok (var-get total-deployments))
)

;; Check if volunteer is qualified
(define-read-only (is-volunteer-qualified (volunteer-id principal))
  (match (map-get? volunteers { volunteer-id: volunteer-id })
    volunteer (ok (and 
      (get background-check volunteer)
      (or 
        (is-eq (get status volunteer) "cleared")
        (is-eq (get status volunteer) "qualified")
      )
    ))
    (ok false)
  )
)

;; Private Functions

;; Check if caller is authorized agency
(define-private (is-authorized-agency (agency principal))
  (default-to false (get authorized (map-get? authorized-agencies { agency: agency })))
)

;; Check if caller is authorized trainer
(define-private (is-authorized-trainer (trainer principal))
  (default-to false (get authorized (map-get? authorized-trainers { trainer: trainer })))
)

;; Check if caller is authorized coordinator
(define-private (is-authorized-coordinator (coordinator principal))
  (default-to false (get authorized (map-get? authorized-coordinators { coordinator: coordinator })))
)

