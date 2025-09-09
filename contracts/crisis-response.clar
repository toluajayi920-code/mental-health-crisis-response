;; Mental Health Crisis Response System
;; A blockchain-based crisis intervention system providing immediate support access,
;; counselor availability management, emergency contacts, and follow-up care coordination.

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-COUNSELOR-NOT-AVAILABLE (err u104))

;; Crisis severity levels
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MEDIUM u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)

;; Response status types
(define-constant STATUS-PENDING u1)
(define-constant STATUS-ASSIGNED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-RESOLVED u4)

;; Data structures
(define-map crisis-requests
  { request-id: uint }
  {
    requester: principal,
    severity: uint,
    location: (string-ascii 100),
    description: (string-ascii 500),
    timestamp: uint,
    status: uint,
    assigned-counselor: (optional principal)
  }
)

(define-map counselors
  { counselor: principal }
  {
    name: (string-ascii 50),
    specialization: (string-ascii 100),
    is-available: bool,
    current-cases: uint,
    max-cases: uint
  }
)

(define-map emergency-contacts
  { user: principal }
  {
    contact-name: (string-ascii 50),
    phone: (string-ascii 15),
    relationship: (string-ascii 30)
  }
)

(define-map follow-up-care
  { request-id: uint }
  {
    counselor: principal,
    next-appointment: uint,
    care-plan: (string-ascii 300),
    completed: bool
  }
)

;; Global counters
(define-data-var next-request-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Private functions
(define-private (is-valid-severity (severity uint))
  (and (>= severity SEVERITY-LOW) (<= severity SEVERITY-CRITICAL))
)

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (find-available-counselor)
  (ok none) ;; Simplified - in production would iterate through available counselors
)

;; Public functions

;; Submit a crisis support request
(define-public (submit-crisis-request (severity uint) (location (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (request-id (var-get next-request-id))
      (timestamp burn-block-height)
    )
    (asserts! (is-valid-severity severity) ERR-INVALID-INPUT)
    (asserts! (> (len location) u0) ERR-INVALID-INPUT)
    (asserts! (> (len description) u0) ERR-INVALID-INPUT)
    
    (map-set crisis-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        severity: severity,
        location: location,
        description: description,
        timestamp: timestamp,
        status: STATUS-PENDING,
        assigned-counselor: none
      }
    )
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Register as a counselor (only contract owner can approve)
(define-public (register-counselor (counselor principal) (name (string-ascii 50)) (specialization (string-ascii 100)) (max-cases uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> max-cases u0) ERR-INVALID-INPUT)
    
    (map-set counselors
      { counselor: counselor }
      {
        name: name,
        specialization: specialization,
        is-available: true,
        current-cases: u0,
        max-cases: max-cases
      }
    )
    
    (ok true)
  )
)

;; Assign counselor to crisis request
(define-public (assign-counselor (request-id uint) (counselor principal))
  (let
    (
      (request (unwrap! (map-get? crisis-requests { request-id: request-id }) ERR-NOT-FOUND))
      (counselor-data (unwrap! (map-get? counselors { counselor: counselor }) ERR-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (get is-available counselor-data) ERR-COUNSELOR-NOT-AVAILABLE)
    (asserts! (< (get current-cases counselor-data) (get max-cases counselor-data)) ERR-COUNSELOR-NOT-AVAILABLE)
    
    ;; Update request status and assign counselor
    (map-set crisis-requests
      { request-id: request-id }
      (merge request { status: STATUS-ASSIGNED, assigned-counselor: (some counselor) })
    )
    
    ;; Update counselor's case count
    (map-set counselors
      { counselor: counselor }
      (merge counselor-data { current-cases: (+ (get current-cases counselor-data) u1) })
    )
    
    (ok true)
  )
)

;; Update crisis request status
(define-public (update-request-status (request-id uint) (new-status uint))
  (let
    (
      (request (unwrap! (map-get? crisis-requests { request-id: request-id }) ERR-NOT-FOUND))
    )
    (asserts! (or (is-contract-owner) 
                  (is-eq tx-sender (get requester request))
                  (is-eq (some tx-sender) (get assigned-counselor request))) ERR-NOT-AUTHORIZED)
    
    (map-set crisis-requests
      { request-id: request-id }
      (merge request { status: new-status })
    )
    
    (ok true)
  )
)

;; Set emergency contact
(define-public (set-emergency-contact (contact-name (string-ascii 50)) (phone (string-ascii 15)) (relationship (string-ascii 30)))
  (begin
    (asserts! (> (len contact-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len phone) u0) ERR-INVALID-INPUT)
    
    (map-set emergency-contacts
      { user: tx-sender }
      {
        contact-name: contact-name,
        phone: phone,
        relationship: relationship
      }
    )
    
    (ok true)
  )
)

;; Create follow-up care plan
(define-public (create-follow-up-care (request-id uint) (next-appointment uint) (care-plan (string-ascii 300)))
  (let
    (
      (request (unwrap! (map-get? crisis-requests { request-id: request-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (some tx-sender) (get assigned-counselor request)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len care-plan) u0) ERR-INVALID-INPUT)
    
    (map-set follow-up-care
      { request-id: request-id }
      {
        counselor: tx-sender,
        next-appointment: next-appointment,
        care-plan: care-plan,
        completed: false
      }
    )
    
    (ok true)
  )
)

;; Toggle counselor availability
(define-public (toggle-availability)
  (let
    (
      (counselor-data (unwrap! (map-get? counselors { counselor: tx-sender }) ERR-NOT-FOUND))
    )
    (map-set counselors
      { counselor: tx-sender }
      (merge counselor-data { is-available: (not (get is-available counselor-data)) })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get crisis request details
(define-read-only (get-crisis-request (request-id uint))
  (map-get? crisis-requests { request-id: request-id })
)

;; Get counselor information
(define-read-only (get-counselor (counselor principal))
  (map-get? counselors { counselor: counselor })
)

;; Get emergency contact
(define-read-only (get-emergency-contact (user principal))
  (map-get? emergency-contacts { user: user })
)

;; Get follow-up care plan
(define-read-only (get-follow-up-care (request-id uint))
  (map-get? follow-up-care { request-id: request-id })
)

;; Get next request ID
(define-read-only (get-next-request-id)
  (var-get next-request-id)
)
