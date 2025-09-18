;; Caregiver Coordination Hub Contract
;; Manages caregiver registration, scheduling, care plan execution, and quality assessment

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_CAREGIVER_NOT_FOUND (err u201))
(define-constant ERR_SENIOR_NOT_FOUND (err u202))
(define-constant ERR_CARE_PLAN_NOT_FOUND (err u203))
(define-constant ERR_SCHEDULE_CONFLICT (err u204))
(define-constant ERR_INVALID_RATING (err u205))
(define-constant ERR_ALREADY_REGISTERED (err u206))
(define-constant ERR_INVALID_CREDENTIALS (err u207))

;; Data Variables
(define-data-var next-caregiver-id uint u1)
(define-data-var next-care-plan-id uint u1)
(define-data-var next-schedule-id uint u1)
(define-data-var next-feedback-id uint u1)

;; Data Maps
(define-map caregiver-registry
  { caregiver-id: uint }
  {
    caregiver-address: principal,
    name: (string-ascii 100),
    credentials: (list 10 (string-ascii 50)),
    specializations: (list 5 (string-ascii 50)),
    certification-level: (string-ascii 30),
    background-verified: bool,
    registration-block: uint,
    is-active: bool,
    total-hours: uint,
    average-rating: uint
  }
)

(define-map caregiver-by-address
  { caregiver-address: principal }
  { caregiver-id: uint }
)

(define-map care-plans
  { care-plan-id: uint }
  {
    senior-id: uint,
    created-by: principal,
    care-objectives: (string-ascii 500),
    required-tasks: (list 20 (string-ascii 100)),
    schedule-frequency: (string-ascii 20),
    estimated-hours: uint,
    special-requirements: (string-ascii 300),
    creation-block: uint,
    is-active: bool,
    last-updated: uint
  }
)

(define-map care-schedules
  { schedule-id: uint }
  {
    care-plan-id: uint,
    caregiver-id: uint,
    senior-id: uint,
    scheduled-start: uint,
    scheduled-end: uint,
    status: (string-ascii 20),
    assigned-tasks: (list 10 (string-ascii 100)),
    actual-start: uint,
    actual-end: uint,
    completion-notes: (string-ascii 400)
  }
)

(define-map task-completions
  { schedule-id: uint, task-index: uint }
  {
    task-description: (string-ascii 100),
    completed: bool,
    completion-time: uint,
    notes: (string-ascii 200),
    quality-rating: uint
  }
)

(define-map caregiver-availability
  { caregiver-id: uint, time-slot: uint }
  {
    available: bool,
    max-hours: uint,
    preference-score: uint,
    location-radius: uint
  }
)

(define-map family-feedback
  { feedback-id: uint }
  {
    senior-id: uint,
    caregiver-id: uint,
    schedule-id: uint,
    submitted-by: principal,
    overall-rating: uint,
    punctuality-rating: uint,
    communication-rating: uint,
    care-quality-rating: uint,
    comments: (string-ascii 400),
    submission-block: uint
  }
)

(define-map caregiver-credentials
  { caregiver-id: uint, credential-type: (string-ascii 50) }
  {
    issuing-authority: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    verification-status: (string-ascii 20),
    verified-by: (optional principal)
  }
)

(define-map family-communications
  { senior-id: uint, communication-id: uint }
  {
    from-caregiver: uint,
    message-type: (string-ascii 30),
    message-content: (string-ascii 300),
    timestamp: uint,
    read-status: bool,
    priority: (string-ascii 10)
  }
)

;; Helper Functions
(define-private (get-caregiver-id-by-address (caregiver-address principal))
  (match (map-get? caregiver-by-address { caregiver-address: caregiver-address })
    caregiver-data (some (get caregiver-id caregiver-data))
    none
  )
)

(define-private (is-authorized-caregiver (caregiver-address principal))
  (is-some (get-caregiver-id-by-address caregiver-address))
)

(define-private (calculate-caregiver-match-score (caregiver-id uint) (care-plan-id uint))
  ;; Simple matching algorithm based on specialization and availability
  (let 
    (
      (base-score u50)
    )
    base-score ;; Simplified for now
  )
)

;; Public Functions

;; Register caregiver
(define-public (register-caregiver
  (name (string-ascii 100))
  (credentials (list 10 (string-ascii 50)))
  (specializations (list 5 (string-ascii 50)))
  (certification-level (string-ascii 30))
)
  (let 
    (
      (caregiver-id (var-get next-caregiver-id))
      (caregiver-address tx-sender)
    )
    (asserts! (is-none (get-caregiver-id-by-address caregiver-address)) ERR_ALREADY_REGISTERED)
    
    (map-set caregiver-registry
      { caregiver-id: caregiver-id }
      {
        caregiver-address: caregiver-address,
        name: name,
        credentials: credentials,
        specializations: specializations,
        certification-level: certification-level,
        background-verified: false,
        registration-block: burn-block-height,
        is-active: true,
        total-hours: u0,
        average-rating: u0
      }
    )
    
    (map-set caregiver-by-address
      { caregiver-address: caregiver-address }
      { caregiver-id: caregiver-id }
    )
    
    (var-set next-caregiver-id (+ caregiver-id u1))
    (ok caregiver-id)
  )
)

;; Verify caregiver background (admin only)
(define-public (verify-caregiver-background (caregiver-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? caregiver-registry { caregiver-id: caregiver-id })) ERR_CAREGIVER_NOT_FOUND)
    
    (match (map-get? caregiver-registry { caregiver-id: caregiver-id })
      caregiver-data
      (begin
        (map-set caregiver-registry
          { caregiver-id: caregiver-id }
          (merge caregiver-data { background-verified: true })
        )
        (ok true)
      )
      ERR_CAREGIVER_NOT_FOUND
    )
  )
)

;; Create care plan
(define-public (create-care-plan
  (senior-id uint)
  (care-objectives (string-ascii 500))
  (required-tasks (list 20 (string-ascii 100)))
  (schedule-frequency (string-ascii 20))
  (estimated-hours uint)
  (special-requirements (string-ascii 300))
)
  (let 
    (
      (care-plan-id (var-get next-care-plan-id))
    )
    (map-set care-plans
      { care-plan-id: care-plan-id }
      {
        senior-id: senior-id,
        created-by: tx-sender,
        care-objectives: care-objectives,
        required-tasks: required-tasks,
        schedule-frequency: schedule-frequency,
        estimated-hours: estimated-hours,
        special-requirements: special-requirements,
        creation-block: burn-block-height,
        is-active: true,
        last-updated: burn-block-height
      }
    )
    
    (var-set next-care-plan-id (+ care-plan-id u1))
    (ok care-plan-id)
  )
)

;; Schedule care session
(define-public (schedule-care-session
  (care-plan-id uint)
  (caregiver-id uint)
  (scheduled-start uint)
  (scheduled-end uint)
  (assigned-tasks (list 10 (string-ascii 100)))
)
  (let 
    (
      (schedule-id (var-get next-schedule-id))
    )
    (asserts! (is-some (map-get? care-plans { care-plan-id: care-plan-id })) ERR_CARE_PLAN_NOT_FOUND)
    (asserts! (is-some (map-get? caregiver-registry { caregiver-id: caregiver-id })) ERR_CAREGIVER_NOT_FOUND)
    (asserts! (< scheduled-start scheduled-end) ERR_INVALID_CREDENTIALS)
    
    ;; Get senior-id from care plan
    (match (map-get? care-plans { care-plan-id: care-plan-id })
      care-plan-data
      (begin
        (map-set care-schedules
          { schedule-id: schedule-id }
          {
            care-plan-id: care-plan-id,
            caregiver-id: caregiver-id,
            senior-id: (get senior-id care-plan-data),
            scheduled-start: scheduled-start,
            scheduled-end: scheduled-end,
            status: "SCHEDULED",
            assigned-tasks: assigned-tasks,
            actual-start: u0,
            actual-end: u0,
            completion-notes: ""
          }
        )
        
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
      )
      ERR_CARE_PLAN_NOT_FOUND
    )
  )
)

;; Start care session
(define-public (start-care-session (schedule-id uint))
  (let 
    (
      (caregiver-address tx-sender)
    )
    (match (get-caregiver-id-by-address caregiver-address)
      caregiver-id
      (match (map-get? care-schedules { schedule-id: schedule-id })
        schedule-data
        (begin
          (asserts! (is-eq (get caregiver-id schedule-data) caregiver-id) ERR_NOT_AUTHORIZED)
          (asserts! (is-eq (get status schedule-data) "SCHEDULED") ERR_NOT_AUTHORIZED)
          
          (map-set care-schedules
            { schedule-id: schedule-id }
            (merge schedule-data 
              {
                status: "IN_PROGRESS",
                actual-start: burn-block-height
              }
            )
          )
          (ok true)
        )
        ERR_NOT_AUTHORIZED
      )
      ERR_NOT_AUTHORIZED
    )
  )
)

;; Complete task
(define-public (complete-task
  (schedule-id uint)
  (task-index uint)
  (task-description (string-ascii 100))
  (notes (string-ascii 200))
  (quality-rating uint)
)
  (let 
    (
      (caregiver-address tx-sender)
    )
    (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR_INVALID_RATING)
    (asserts! (is-authorized-caregiver caregiver-address) ERR_NOT_AUTHORIZED)
    
    (map-set task-completions
      { schedule-id: schedule-id, task-index: task-index }
      {
        task-description: task-description,
        completed: true,
        completion-time: burn-block-height,
        notes: notes,
        quality-rating: quality-rating
      }
    )
    (ok true)
  )
)

;; End care session
(define-public (end-care-session
  (schedule-id uint)
  (completion-notes (string-ascii 400))
)
  (let 
    (
      (caregiver-address tx-sender)
    )
    (match (get-caregiver-id-by-address caregiver-address)
      caregiver-id
      (match (map-get? care-schedules { schedule-id: schedule-id })
        schedule-data
        (begin
          (asserts! (is-eq (get caregiver-id schedule-data) caregiver-id) ERR_NOT_AUTHORIZED)
          (asserts! (is-eq (get status schedule-data) "IN_PROGRESS") ERR_NOT_AUTHORIZED)
          
          (map-set care-schedules
            { schedule-id: schedule-id }
            (merge schedule-data 
              {
                status: "COMPLETED",
                actual-end: burn-block-height,
                completion-notes: completion-notes
              }
            )
          )
          
          ;; Update caregiver total hours
          (match (map-get? caregiver-registry { caregiver-id: caregiver-id })
            caregiver-data
            (let 
              (
                (session-hours (- burn-block-height (get actual-start schedule-data)))
              )
              (map-set caregiver-registry
                { caregiver-id: caregiver-id }
                (merge caregiver-data { total-hours: (+ (get total-hours caregiver-data) session-hours) })
              )
            )
            false
          )
          
          (ok true)
        )
        ERR_NOT_AUTHORIZED
      )
      ERR_NOT_AUTHORIZED
    )
  )
)

;; Submit family feedback
(define-public (submit-family-feedback
  (senior-id uint)
  (caregiver-id uint)
  (schedule-id uint)
  (overall-rating uint)
  (punctuality-rating uint)
  (communication-rating uint)
  (care-quality-rating uint)
  (comments (string-ascii 400))
)
  (let 
    (
      (feedback-id (var-get next-feedback-id))
    )
    (asserts! (and (>= overall-rating u1) (<= overall-rating u5)) ERR_INVALID_RATING)
    (asserts! (and (>= punctuality-rating u1) (<= punctuality-rating u5)) ERR_INVALID_RATING)
    (asserts! (and (>= communication-rating u1) (<= communication-rating u5)) ERR_INVALID_RATING)
    (asserts! (and (>= care-quality-rating u1) (<= care-quality-rating u5)) ERR_INVALID_RATING)
    
    (map-set family-feedback
      { feedback-id: feedback-id }
      {
        senior-id: senior-id,
        caregiver-id: caregiver-id,
        schedule-id: schedule-id,
        submitted-by: tx-sender,
        overall-rating: overall-rating,
        punctuality-rating: punctuality-rating,
        communication-rating: communication-rating,
        care-quality-rating: care-quality-rating,
        comments: comments,
        submission-block: burn-block-height
      }
    )
    
    (var-set next-feedback-id (+ feedback-id u1))
    (ok feedback-id)
  )
)

;; Send family communication
(define-public (send-family-communication
  (senior-id uint)
  (message-type (string-ascii 30))
  (message-content (string-ascii 300))
  (priority (string-ascii 10))
)
  (let 
    (
      (caregiver-address tx-sender)
      (communication-id burn-block-height) ;; Use block height as unique ID
    )
    (match (get-caregiver-id-by-address caregiver-address)
      caregiver-id
      (begin
        (map-set family-communications
          { senior-id: senior-id, communication-id: communication-id }
          {
            from-caregiver: caregiver-id,
            message-type: message-type,
            message-content: message-content,
            timestamp: burn-block-height,
            read-status: false,
            priority: priority
          }
        )
        (ok communication-id)
      )
      ERR_NOT_AUTHORIZED
    )
  )
)

;; Read-only Functions

;; Get caregiver profile
(define-read-only (get-caregiver-profile (caregiver-id uint))
  (map-get? caregiver-registry { caregiver-id: caregiver-id })
)

;; Get caregiver by address
(define-read-only (get-caregiver-by-address (caregiver-address principal))
  (match (get-caregiver-id-by-address caregiver-address)
    caregiver-id (get-caregiver-profile caregiver-id)
    none
  )
)

;; Get care plan
(define-read-only (get-care-plan (care-plan-id uint))
  (map-get? care-plans { care-plan-id: care-plan-id })
)

;; Get care schedule
(define-read-only (get-care-schedule (schedule-id uint))
  (map-get? care-schedules { schedule-id: schedule-id })
)

;; Get task completion
(define-read-only (get-task-completion (schedule-id uint) (task-index uint))
  (map-get? task-completions { schedule-id: schedule-id, task-index: task-index })
)

;; Get family feedback
(define-read-only (get-family-feedback (feedback-id uint))
  (map-get? family-feedback { feedback-id: feedback-id })
)

;; Get caregiver credentials
(define-read-only (get-caregiver-credentials (caregiver-id uint) (credential-type (string-ascii 50)))
  (map-get? caregiver-credentials { caregiver-id: caregiver-id, credential-type: credential-type })
)

;; Get family communication
(define-read-only (get-family-communication (senior-id uint) (communication-id uint))
  (map-get? family-communications { senior-id: senior-id, communication-id: communication-id })
)

;; Get caregiver availability
(define-read-only (get-caregiver-availability (caregiver-id uint) (time-slot uint))
  (map-get? caregiver-availability { caregiver-id: caregiver-id, time-slot: time-slot })
)

;; Get next IDs
(define-read-only (get-next-caregiver-id)
  (var-get next-caregiver-id)
)

(define-read-only (get-next-care-plan-id)
  (var-get next-care-plan-id)
)

(define-read-only (get-next-schedule-id)
  (var-get next-schedule-id)
)

(define-read-only (get-next-feedback-id)
  (var-get next-feedback-id)
)

;; title: caregiver-coordination-hub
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

