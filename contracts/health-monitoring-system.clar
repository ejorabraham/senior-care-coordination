;; Health Monitoring System Contract
;; Manages senior health monitoring, medication tracking, and emergency response coordination

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_SENIOR_NOT_FOUND (err u101))
(define-constant ERR_DEVICE_NOT_FOUND (err u102))
(define-constant ERR_MEDICATION_NOT_FOUND (err u103))
(define-constant ERR_INVALID_VITAL_RANGE (err u104))
(define-constant ERR_EMERGENCY_ACTIVE (err u105))
(define-constant ERR_ALREADY_REGISTERED (err u106))
(define-constant ERR_INVALID_PARAMETERS (err u107))

;; Emergency thresholds
(define-constant HEART_RATE_MIN u50)
(define-constant HEART_RATE_MAX u120)
(define-constant BLOOD_PRESSURE_SYSTOLIC_MAX u180)
(define-constant BLOOD_PRESSURE_DIASTOLIC_MAX u110)
(define-constant TEMPERATURE_MIN u950) ;; 95.0degF * 10
(define-constant TEMPERATURE_MAX u1040) ;; 104.0degF * 10

;; Data Variables
(define-data-var next-senior-id uint u1)
(define-data-var next-device-id uint u1)
(define-data-var next-medication-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var emergency-response-active bool false)

;; Data Maps
(define-map senior-profiles
  { senior-id: uint }
  {
    senior-address: principal,
    name: (string-ascii 100),
    age: uint,
    emergency-contacts: (list 5 principal),
    healthcare-provider: (optional principal),
    registration-block: uint,
    is-active: bool,
    last-checkin: uint
  }
)

(define-map senior-by-address
  { senior-address: principal }
  { senior-id: uint }
)

(define-map health-devices
  { device-id: uint }
  {
    senior-id: uint,
    device-type: (string-ascii 50),
    device-identifier: (string-ascii 100),
    is-active: bool,
    last-reading: uint,
    registration-block: uint,
    battery-level: uint
  }
)

(define-map vital-readings
  { senior-id: uint, reading-timestamp: uint }
  {
    heart-rate: uint,
    blood-pressure-systolic: uint,
    blood-pressure-diastolic: uint,
    temperature: uint,
    blood-oxygen: uint,
    activity-level: uint,
    device-id: uint,
    reading-block: uint
  }
)

(define-map medication-schedule
  { medication-id: uint }
  {
    senior-id: uint,
    medication-name: (string-ascii 100),
    dosage: (string-ascii 50),
    frequency-hours: uint,
    start-time: uint,
    end-time: uint,
    prescribed-by: principal,
    is-active: bool,
    last-taken: uint
  }
)

(define-map medication-adherence
  { senior-id: uint, medication-id: uint, scheduled-time: uint }
  {
    taken-time: uint,
    was-taken: bool,
    notes: (string-ascii 200),
    reminder-sent: bool
  }
)

(define-map health-alerts
  { alert-id: uint }
  {
    senior-id: uint,
    alert-type: (string-ascii 50),
    severity: (string-ascii 20),
    description: (string-ascii 300),
    triggered-by: (string-ascii 100),
    alert-timestamp: uint,
    resolved: bool,
    resolved-by: (optional principal),
    resolution-notes: (string-ascii 300)
  }
)

(define-map emergency-protocols
  { senior-id: uint }
  {
    auto-alert-enabled: bool,
    emergency-contacts: (list 5 principal),
    preferred-hospital: (string-ascii 100),
    medical-conditions: (string-ascii 300),
    emergency-medications: (string-ascii 200),
    last-updated: uint
  }
)

(define-map caregiver-permissions
  { senior-id: uint, caregiver: principal }
  {
    access-level: (string-ascii 20),
    granted-by: principal,
    granted-at: uint,
    is-active: bool,
    permissions: (list 10 (string-ascii 30))
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (get-senior-id-by-address (senior-address principal))
  (match (map-get? senior-by-address { senior-address: senior-address })
    senior-data (some (get senior-id senior-data))
    none
  )
)

(define-private (has-caregiver-access (senior-id uint) (caregiver principal))
  (match (map-get? caregiver-permissions { senior-id: senior-id, caregiver: caregiver })
    permission-data (get is-active permission-data)
    false
  )
)

(define-private (is-emergency-condition (heart-rate uint) (bp-systolic uint) (bp-diastolic uint) (temperature uint))
  (or 
    (or (< heart-rate HEART_RATE_MIN) (> heart-rate HEART_RATE_MAX))
    (or (> bp-systolic BLOOD_PRESSURE_SYSTOLIC_MAX) (> bp-diastolic BLOOD_PRESSURE_DIASTOLIC_MAX))
    (or (< temperature TEMPERATURE_MIN) (> temperature TEMPERATURE_MAX))
  )
)

;; Public Functions

;; Register senior profile
(define-public (register-senior
  (name (string-ascii 100))
  (age uint)
  (emergency-contacts (list 5 principal))
  (healthcare-provider (optional principal))
)
  (let 
    (
      (senior-id (var-get next-senior-id))
      (senior-address tx-sender)
    )
    (asserts! (and (> age u0) (<= age u120)) ERR_INVALID_PARAMETERS)
    (asserts! (is-none (get-senior-id-by-address senior-address)) ERR_ALREADY_REGISTERED)
    
    (map-set senior-profiles
      { senior-id: senior-id }
      {
        senior-address: senior-address,
        name: name,
        age: age,
        emergency-contacts: emergency-contacts,
        healthcare-provider: healthcare-provider,
        registration-block: burn-block-height,
        is-active: true,
        last-checkin: burn-block-height
      }
    )
    
    (map-set senior-by-address
      { senior-address: senior-address }
      { senior-id: senior-id }
    )
    
    ;; Initialize emergency protocol
    (map-set emergency-protocols
      { senior-id: senior-id }
      {
        auto-alert-enabled: true,
        emergency-contacts: emergency-contacts,
        preferred-hospital: "",
        medical-conditions: "",
        emergency-medications: "",
        last-updated: burn-block-height
      }
    )
    
    (var-set next-senior-id (+ senior-id u1))
    (ok senior-id)
  )
)

;; Register health monitoring device
(define-public (register-device
  (device-type (string-ascii 50))
  (device-identifier (string-ascii 100))
)
  (let 
    (
      (device-id (var-get next-device-id))
      (senior-address tx-sender)
    )
    (match (get-senior-id-by-address senior-address)
      senior-id
      (begin
        (map-set health-devices
          { device-id: device-id }
          {
            senior-id: senior-id,
            device-type: device-type,
            device-identifier: device-identifier,
            is-active: true,
            last-reading: u0,
            registration-block: burn-block-height,
            battery-level: u100
          }
        )
        (var-set next-device-id (+ device-id u1))
        (ok device-id)
      )
      ERR_SENIOR_NOT_FOUND
    )
  )
)

;; Submit vital readings
(define-public (submit-vital-reading
  (heart-rate uint)
  (blood-pressure-systolic uint)
  (blood-pressure-diastolic uint)
  (temperature uint)
  (blood-oxygen uint)
  (activity-level uint)
  (device-id uint)
)
  (let 
    (
      (reading-timestamp burn-block-height)
      (senior-address tx-sender)
    )
    (match (get-senior-id-by-address senior-address)
      senior-id
      (begin
        ;; Validate device belongs to senior
        (asserts! (is-some (map-get? health-devices { device-id: device-id })) ERR_DEVICE_NOT_FOUND)
        
        ;; Store vital reading
        (map-set vital-readings
          { senior-id: senior-id, reading-timestamp: reading-timestamp }
          {
            heart-rate: heart-rate,
            blood-pressure-systolic: blood-pressure-systolic,
            blood-pressure-diastolic: blood-pressure-diastolic,
            temperature: temperature,
            blood-oxygen: blood-oxygen,
            activity-level: activity-level,
            device-id: device-id,
            reading-block: reading-timestamp
          }
        )
        
        ;; Update senior last checkin
        (match (map-get? senior-profiles { senior-id: senior-id })
          senior-data
          (map-set senior-profiles
            { senior-id: senior-id }
            (merge senior-data { last-checkin: reading-timestamp })
          )
          false
        )
        
        ;; Check for emergency conditions
        (if (is-emergency-condition heart-rate blood-pressure-systolic blood-pressure-diastolic temperature)
          (begin
            (try! (trigger-health-alert senior-id "CRITICAL" "Emergency vital signs detected" "vital-monitoring"))
            true
          )
          false
        )
        
        (ok reading-timestamp)
      )
      ERR_SENIOR_NOT_FOUND
    )
  )
)

;; Add medication to schedule
(define-public (add-medication
  (medication-name (string-ascii 100))
  (dosage (string-ascii 50))
  (frequency-hours uint)
  (start-time uint)
  (end-time uint)
  (prescribed-by principal)
)
  (let 
    (
      (medication-id (var-get next-medication-id))
      (senior-address tx-sender)
    )
    (match (get-senior-id-by-address senior-address)
      senior-id
      (begin
        (asserts! (and (> frequency-hours u0) (<= frequency-hours u168)) ERR_INVALID_PARAMETERS)
        (asserts! (< start-time end-time) ERR_INVALID_PARAMETERS)
        
        (map-set medication-schedule
          { medication-id: medication-id }
          {
            senior-id: senior-id,
            medication-name: medication-name,
            dosage: dosage,
            frequency-hours: frequency-hours,
            start-time: start-time,
            end-time: end-time,
            prescribed-by: prescribed-by,
            is-active: true,
            last-taken: u0
          }
        )
        
        (var-set next-medication-id (+ medication-id u1))
        (ok medication-id)
      )
      ERR_SENIOR_NOT_FOUND
    )
  )
)

;; Record medication taken
(define-public (record-medication-taken
  (medication-id uint)
  (taken-time uint)
  (notes (string-ascii 200))
)
  (let 
    (
      (senior-address tx-sender)
    )
    (match (get-senior-id-by-address senior-address)
      senior-id
      (begin
        (asserts! (is-some (map-get? medication-schedule { medication-id: medication-id })) ERR_MEDICATION_NOT_FOUND)
        
        (map-set medication-adherence
          { senior-id: senior-id, medication-id: medication-id, scheduled-time: taken-time }
          {
            taken-time: taken-time,
            was-taken: true,
            notes: notes,
            reminder-sent: false
          }
        )
        
        ;; Update medication last taken time
        (match (map-get? medication-schedule { medication-id: medication-id })
          med-data
          (map-set medication-schedule
            { medication-id: medication-id }
            (merge med-data { last-taken: taken-time })
          )
          false
        )
        
        (ok true)
      )
      ERR_SENIOR_NOT_FOUND
    )
  )
)

;; Trigger health alert
(define-public (trigger-health-alert
  (senior-id uint)
  (severity (string-ascii 20))
  (description (string-ascii 300))
  (triggered-by (string-ascii 100))
)
  (let 
    (
      (alert-id (var-get next-alert-id))
    )
    (asserts! (or (is-contract-owner) (has-caregiver-access senior-id tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? senior-profiles { senior-id: senior-id })) ERR_SENIOR_NOT_FOUND)
    
    (map-set health-alerts
      { alert-id: alert-id }
      {
        senior-id: senior-id,
        alert-type: "HEALTH",
        severity: severity,
        description: description,
        triggered-by: triggered-by,
        alert-timestamp: burn-block-height,
        resolved: false,
        resolved-by: none,
        resolution-notes: ""
      }
    )
    
    ;; If critical, activate emergency response
    (if (is-eq severity "CRITICAL")
      (var-set emergency-response-active true)
      false
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

;; Grant caregiver access
(define-public (grant-caregiver-access
  (caregiver principal)
  (access-level (string-ascii 20))
  (permissions (list 10 (string-ascii 30)))
)
  (let 
    (
      (senior-address tx-sender)
    )
    (match (get-senior-id-by-address senior-address)
      senior-id
      (begin
        (map-set caregiver-permissions
          { senior-id: senior-id, caregiver: caregiver }
          {
            access-level: access-level,
            granted-by: senior-address,
            granted-at: burn-block-height,
            is-active: true,
            permissions: permissions
          }
        )
        (ok true)
      )
      ERR_SENIOR_NOT_FOUND
    )
  )
)

;; Resolve health alert
(define-public (resolve-alert
  (alert-id uint)
  (resolution-notes (string-ascii 300))
)
  (begin
    (asserts! (is-some (map-get? health-alerts { alert-id: alert-id })) ERR_NOT_AUTHORIZED)
    
    (match (map-get? health-alerts { alert-id: alert-id })
      alert-data
      (begin
        (asserts! (or (is-contract-owner) (has-caregiver-access (get senior-id alert-data) tx-sender)) ERR_NOT_AUTHORIZED)
        
        (map-set health-alerts
          { alert-id: alert-id }
          (merge alert-data 
            {
              resolved: true,
              resolved-by: (some tx-sender),
              resolution-notes: resolution-notes
            }
          )
        )
        (ok true)
      )
      ERR_NOT_AUTHORIZED
    )
  )
)

;; Read-only Functions

;; Get senior profile
(define-read-only (get-senior-profile (senior-id uint))
  (map-get? senior-profiles { senior-id: senior-id })
)

;; Get senior by address
(define-read-only (get-senior-by-address (senior-address principal))
  (match (get-senior-id-by-address senior-address)
    senior-id (get-senior-profile senior-id)
    none
  )
)

;; Get vital reading
(define-read-only (get-vital-reading (senior-id uint) (reading-timestamp uint))
  (map-get? vital-readings { senior-id: senior-id, reading-timestamp: reading-timestamp })
)

;; Get device info
(define-read-only (get-device-info (device-id uint))
  (map-get? health-devices { device-id: device-id })
)

;; Get medication schedule
(define-read-only (get-medication-schedule (medication-id uint))
  (map-get? medication-schedule { medication-id: medication-id })
)

;; Get medication adherence
(define-read-only (get-medication-adherence (senior-id uint) (medication-id uint) (scheduled-time uint))
  (map-get? medication-adherence { senior-id: senior-id, medication-id: medication-id, scheduled-time: scheduled-time })
)

;; Get health alert
(define-read-only (get-health-alert (alert-id uint))
  (map-get? health-alerts { alert-id: alert-id })
)

;; Get emergency protocol
(define-read-only (get-emergency-protocol (senior-id uint))
  (map-get? emergency-protocols { senior-id: senior-id })
)

;; Get caregiver permissions
(define-read-only (get-caregiver-permissions (senior-id uint) (caregiver principal))
  (map-get? caregiver-permissions { senior-id: senior-id, caregiver: caregiver })
)

;; Check if emergency response is active
(define-read-only (is-emergency-response-active)
  (var-get emergency-response-active)
)

;; Get next IDs
(define-read-only (get-next-senior-id)
  (var-get next-senior-id)
)

(define-read-only (get-next-device-id)
  (var-get next-device-id)
)

(define-read-only (get-next-medication-id)
  (var-get next-medication-id)
)

(define-read-only (get-next-alert-id)
  (var-get next-alert-id)
)

;; title: health-monitoring-system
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

