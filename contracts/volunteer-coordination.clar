;; Volunteer Coordination Contract
;; Coordinate volunteers for beautification projects and maintenance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-data (err u203))
(define-constant err-already-registered (err u204))
(define-constant err-project-full (err u205))
(define-constant err-not-assigned (err u206))

;; Data variables
(define-data-var total-volunteers uint u0)
(define-data-var total-assignments uint u0)
(define-data-var reward-per-hour uint u50000) ;; 0.05 STX per hour

;; Data maps
(define-map volunteers
  { volunteer: principal }
  {
    name: (string-ascii 100),
    skills: (string-ascii 300),
    availability: (string-ascii 200),
    contact-info: (string-ascii 200),
    total-hours: uint,
    projects-completed: uint,
    rating: uint, ;; 1-100
    rewards-earned: uint,
    active: bool,
    registered-at: uint
  }
)

(define-map project-assignments
  { assignment-id: uint }
  {
    volunteer: principal,
    proposal-id: uint,
    task-description: (string-ascii 300),
    estimated-hours: uint,
    actual-hours: (optional uint),
    start-date: uint,
    end-date: (optional uint),
    status: (string-ascii 20), ;; "assigned", "in-progress", "completed", "cancelled"
    rating: (optional uint),
    supervisor: (optional principal)
  }
)

(define-map volunteer-schedules
  { volunteer: principal, date: uint }
  {
    available: bool,
    hours-available: uint,
    assignments: (list 5 uint)
  }
)

(define-map project-needs
  { proposal-id: uint }
  {
    volunteers-needed: uint,
    volunteers-assigned: uint,
    skills-required: (string-ascii 300),
    estimated-total-hours: uint,
    actual-total-hours: uint,
    project-lead: (optional principal)
  }
)

(define-map work-sessions
  { session-id: uint }
  {
    volunteer: principal,
    assignment-id: uint,
    date: uint,
    hours-worked: uint,
    task-completed: (string-ascii 200),
    verified: bool,
    verified-by: (optional principal)
  }
)

;; Public functions

;; Register as volunteer
(define-public (register-volunteer 
    (name (string-ascii 100))
    (skills (string-ascii 300))
    (availability (string-ascii 200))
    (contact-info (string-ascii 200))
  )
  (let 
    (
      (existing-volunteer (map-get? volunteers { volunteer: tx-sender }))
    )
    
    (asserts! (is-none existing-volunteer) err-already-registered)
    (asserts! (> (len name) u0) err-invalid-data)
    
    (map-set volunteers
      { volunteer: tx-sender }
      {
        name: name,
        skills: skills,
        availability: availability,
        contact-info: contact-info,
        total-hours: u0,
        projects-completed: u0,
        rating: u100,
        rewards-earned: u0,
        active: true,
        registered-at: block-height
      }
    )
    
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok tx-sender)
  )
)

;; Create project volunteer needs
(define-public (create-project-needs 
    (proposal-id uint)
    (volunteers-needed uint)
    (skills-required (string-ascii 300))
    (estimated-total-hours uint)
  )
  (let 
    (
      (existing-needs (map-get? project-needs { proposal-id: proposal-id }))
    )
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> volunteers-needed u0) err-invalid-data)
    (asserts! (> estimated-total-hours u0) err-invalid-data)
    
    (map-set project-needs
      { proposal-id: proposal-id }
      {
        volunteers-needed: volunteers-needed,
        volunteers-assigned: u0,
        skills-required: skills-required,
        estimated-total-hours: estimated-total-hours,
        actual-total-hours: u0,
        project-lead: none
      }
    )
    
    (ok proposal-id)
  )
)

;; Assign volunteer to project
(define-public (assign-volunteer 
    (volunteer principal)
    (proposal-id uint)
    (task-description (string-ascii 300))
    (estimated-hours uint)
    (start-date uint)
  )
  (let 
    (
      (assignment-id (+ (var-get total-assignments) u1))
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: volunteer }) err-not-found))
      (project-needs-info (unwrap! (map-get? project-needs { proposal-id: proposal-id }) err-not-found))
    )
    
    (asserts! (or 
                (is-eq tx-sender contract-owner)
                (is-eq tx-sender volunteer) ;; self-assignment
              ) err-unauthorized)
    (asserts! (get active volunteer-info) err-invalid-data)
    (asserts! (< (get volunteers-assigned project-needs-info) (get volunteers-needed project-needs-info)) err-project-full)
    
    ;; Create assignment
    (map-set project-assignments
      { assignment-id: assignment-id }
      {
        volunteer: volunteer,
        proposal-id: proposal-id,
        task-description: task-description,
        estimated-hours: estimated-hours,
        actual-hours: none,
        start-date: start-date,
        end-date: none,
        status: "assigned",
        rating: none,
        supervisor: (some contract-owner)
      }
    )
    
    ;; Update project needs
    (map-set project-needs
      { proposal-id: proposal-id }
      (merge project-needs-info {
        volunteers-assigned: (+ (get volunteers-assigned project-needs-info) u1)
      })
    )
    
    (var-set total-assignments assignment-id)
    (ok assignment-id)
  )
)

;; Log work session
(define-public (log-work-session 
    (assignment-id uint)
    (hours-worked uint)
    (task-completed (string-ascii 200))
  )
  (let 
    (
      (assignment-info (unwrap! (map-get? project-assignments { assignment-id: assignment-id }) err-not-found))
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: tx-sender }) err-not-found))
      (session-id (+ assignment-id block-height)) ;; Simple unique ID
    )
    
    (asserts! (is-eq tx-sender (get volunteer assignment-info)) err-unauthorized)
    (asserts! (is-eq (get status assignment-info) "assigned") err-invalid-data)
    (asserts! (> hours-worked u0) err-invalid-data)
    
    ;; Log work session
    (map-set work-sessions
      { session-id: session-id }
      {
        volunteer: tx-sender,
        assignment-id: assignment-id,
        date: block-height,
        hours-worked: hours-worked,
        task-completed: task-completed,
        verified: false,
        verified-by: none
      }
    )
    
    ;; Update assignment status
    (map-set project-assignments
      { assignment-id: assignment-id }
      (merge assignment-info { status: "in-progress" })
    )
    
    (ok session-id)
  )
)

;; Complete assignment
(define-public (complete-assignment (assignment-id uint) (total-hours uint))
  (let 
    (
      (assignment-info (unwrap! (map-get? project-assignments { assignment-id: assignment-id }) err-not-found))
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: (get volunteer assignment-info) }) err-not-found))
      (reward-amount (* total-hours (var-get reward-per-hour)))
    )
    
    (asserts! (is-eq tx-sender (get volunteer assignment-info)) err-unauthorized)
    (asserts! (is-eq (get status assignment-info) "in-progress") err-invalid-data)
    (asserts! (> total-hours u0) err-invalid-data)
    
    ;; Update assignment
    (map-set project-assignments
      { assignment-id: assignment-id }
      (merge assignment-info {
        actual-hours: (some total-hours),
        end-date: (some block-height),
        status: "completed"
      })
    )
    
    ;; Update volunteer statistics
    (map-set volunteers
      { volunteer: (get volunteer assignment-info) }
      (merge volunteer-info {
        total-hours: (+ (get total-hours volunteer-info) total-hours),
        projects-completed: (+ (get projects-completed volunteer-info) u1),
        rewards-earned: (+ (get rewards-earned volunteer-info) reward-amount)
      })
    )
    
    ;; Pay reward
    (try! (stx-transfer? reward-amount contract-owner (get volunteer assignment-info)))
    
    (ok reward-amount)
  )
)

;; Verify work session
(define-public (verify-work-session (session-id uint) (verified bool))
  (let 
    (
      (session-info (unwrap! (map-get? work-sessions { session-id: session-id }) err-not-found))
    )
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set work-sessions
      { session-id: session-id }
      (merge session-info {
        verified: verified,
        verified-by: (some tx-sender)
      })
    )
    
    (ok verified)
  )
)

;; Update volunteer availability
(define-public (update-availability 
    (date uint)
    (available bool)
    (hours-available uint)
  )
  (let 
    (
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: tx-sender }) err-not-found))
    )
    
    (asserts! (get active volunteer-info) err-invalid-data)
    
    (map-set volunteer-schedules
      { volunteer: tx-sender, date: date }
      {
        available: available,
        hours-available: hours-available,
        assignments: (list)
      }
    )
    
    (ok available)
  )
)

;; Read-only functions

(define-read-only (get-volunteer-info (volunteer principal))
  (map-get? volunteers { volunteer: volunteer })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? project-assignments { assignment-id: assignment-id })
)

(define-read-only (get-project-needs (proposal-id uint))
  (map-get? project-needs { proposal-id: proposal-id })
)

(define-read-only (get-work-session (session-id uint))
  (map-get? work-sessions { session-id: session-id })
)

(define-read-only (get-volunteer-schedule (volunteer principal) (date uint))
  (map-get? volunteer-schedules { volunteer: volunteer, date: date })
)

(define-read-only (get-total-volunteers)
  (var-get total-volunteers)
)

(define-read-only (get-total-assignments)
  (var-get total-assignments)
)

(define-read-only (is-volunteer-active (volunteer principal))
  (match (map-get? volunteers { volunteer: volunteer })
    info (get active info)
    false
  )
)


;; title: volunteer-coordination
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

