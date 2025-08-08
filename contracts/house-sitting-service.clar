;; Simple House Sitting Network
;; A comprehensive home care matching system for travelers and caregivers

;; ===========================================
;; CONTRACT 1: PROFILE MANAGEMENT & MATCHING
;; ===========================================

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROFILE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-RATING (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-INPUT (err u104))

;; User profile types
(define-constant PROFILE-TYPE-HOMEOWNER u1)
(define-constant PROFILE-TYPE-CAREGIVER u2)

;; Data structures
(define-map user-profiles principal {
    profile-type: uint,
    name: (string-ascii 50),
    bio: (string-ascii 500),
    location: (string-ascii 100),
    contact-info: (string-ascii 200),
    rating: uint,
    total-ratings: uint,
    verified: bool,
    active: bool,
    created-at: uint
})

(define-map caregiver-skills principal (list 10 (string-ascii 50)))

(define-map homeowner-preferences principal {
    preferred-experience-level: uint,
    special-requirements: (string-ascii 300),
    pet-care-needed: bool,
    plant-care-needed: bool,
    security-level: uint
})

(define-map profile-matches {homeowner: principal, caregiver: principal} {
    compatibility-score: uint,
    mutual-interest: bool,
    created-at: uint
})

;; Profile management functions
(define-public (create-profile
    (profile-type uint)
    (name (string-ascii 50))
    (bio (string-ascii 500))
    (location (string-ascii 100))
    (contact-info (string-ascii 200)))
    (let ((caller tx-sender))
        (asserts! (is-none (map-get? user-profiles caller)) ERR-ALREADY-EXISTS)
        (asserts! (or (is-eq profile-type PROFILE-TYPE-HOMEOWNER)
                     (is-eq profile-type PROFILE-TYPE-CAREGIVER)) ERR-INVALID-INPUT)
        (asserts! (> (len name) u0) ERR-INVALID-INPUT)

        (map-set user-profiles caller {
            profile-type: profile-type,
            name: name,
            bio: bio,
            location: location,
            contact-info: contact-info,
            rating: u0,
            total-ratings: u0,
            verified: false,
            active: true,
            created-at: stacks-block-height
        })
        (ok true)))

(define-public (update-profile
    (name (string-ascii 50))
    (bio (string-ascii 500))
    (contact-info (string-ascii 200))
    (active bool))
    (let ((caller tx-sender)
          (existing-profile (unwrap! (map-get? user-profiles caller) ERR-PROFILE-NOT-FOUND)))
        (map-set user-profiles caller
            (merge existing-profile {
                name: name,
                bio: bio,
                contact-info: contact-info,
                active: active
            }))
        (ok true)))

(define-public (add-caregiver-skills (skills (list 10 (string-ascii 50))))
    (let ((caller tx-sender))
        (asserts! (is-some (map-get? user-profiles caller)) ERR-PROFILE-NOT-FOUND)
        (map-set caregiver-skills caller skills)
        (ok true)))

(define-public (set-homeowner-preferences
    (experience-level uint)
    (requirements (string-ascii 300))
    (pet-care bool)
    (plant-care bool)
    (security-level uint))
    (let ((caller tx-sender))
        (asserts! (is-some (map-get? user-profiles caller)) ERR-PROFILE-NOT-FOUND)
        (asserts! (<= security-level u5) ERR-INVALID-INPUT)

        (map-set homeowner-preferences caller {
            preferred-experience-level: experience-level,
            special-requirements: requirements,
            pet-care-needed: pet-care,
            plant-care-needed: plant-care,
            security-level: security-level
        })
        (ok true)))

(define-public (rate-user (user-to-rate principal) (rating uint))
    (let ((caller tx-sender)
          (user-profile (unwrap! (map-get? user-profiles user-to-rate) ERR-PROFILE-NOT-FOUND)))
        (asserts! (not (is-eq caller user-to-rate)) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)

        (let ((current-total (get total-ratings user-profile))
              (current-rating (get rating user-profile))
              (new-total (+ current-total u1))
              (new-rating (/ (+ (* current-rating current-total) rating) new-total)))

            (map-set user-profiles user-to-rate
                (merge user-profile {
                    rating: new-rating,
                    total-ratings: new-total
                }))
            (ok true))))

;; Matching functions
(define-public (create-match (homeowner principal) (caregiver principal) (score uint))
    (let ((caller tx-sender)
          (homeowner-profile (unwrap! (map-get? user-profiles homeowner) ERR-PROFILE-NOT-FOUND))
          (caregiver-profile (unwrap! (map-get? user-profiles caregiver) ERR-PROFILE-NOT-FOUND)))

        (asserts! (is-eq (get profile-type homeowner-profile) PROFILE-TYPE-HOMEOWNER) ERR-INVALID-INPUT)
        (asserts! (is-eq (get profile-type caregiver-profile) PROFILE-TYPE-CAREGIVER) ERR-INVALID-INPUT)
        (asserts! (<= score u100) ERR-INVALID-INPUT)

        (map-set profile-matches {homeowner: homeowner, caregiver: caregiver} {
            compatibility-score: score,
            mutual-interest: false,
            created-at: stacks-block-height
        })
        (ok true)))

(define-public (express-mutual-interest (homeowner principal) (caregiver principal))
    (let ((caller tx-sender)
          (match-key {homeowner: homeowner, caregiver: caregiver})
          (existing-match (unwrap! (map-get? profile-matches match-key) ERR-PROFILE-NOT-FOUND)))

        (asserts! (or (is-eq caller homeowner) (is-eq caller caregiver)) ERR-NOT-AUTHORIZED)

        (map-set profile-matches match-key
            (merge existing-match {mutual-interest: true}))
        (ok true)))

;; Read-only functions
(define-read-only (get-profile (user principal))
    (map-get? user-profiles user))

(define-read-only (get-caregiver-skills (caregiver principal))
    (map-get? caregiver-skills caregiver))

(define-read-only (get-homeowner-preferences (homeowner principal))
    (map-get? homeowner-preferences homeowner))

(define-read-only (get-match (homeowner principal) (caregiver principal))
    (map-get? profile-matches {homeowner: homeowner, caregiver: caregiver}))

(define-read-only (is-profile-active (user principal))
    (match (map-get? user-profiles user)
        profile (get active profile)
        false))

;; ===========================================
;; CONTRACT 2: BOOKING & TASK MANAGEMENT
;; ===========================================

;; Additional error constants
(define-constant ERR-BOOKING-NOT-FOUND (err u200))
(define-constant ERR-INVALID-STATUS (err u201))
(define-constant ERR-INVALID-DATES (err u202))
(define-constant ERR-TASK-NOT-FOUND (err u203))
(define-constant ERR-BOOKING-EXISTS (err u204))

;; Booking status constants
(define-constant STATUS-PENDING u1)
(define-constant STATUS-CONFIRMED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-CANCELLED u5)

;; Task priority constants
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-CRITICAL u4)

;; Booking data structure
(define-map bookings uint {
    homeowner: principal,
    caregiver: principal,
    start-date: uint,
    end-date: uint,
    status: uint,
    total-payment: uint,
    special-instructions: (string-ascii 500),
    created-at: uint,
    confirmed-at: (optional uint),
    completed-at: (optional uint)
})

;; Task checklist structure
(define-map tasks {booking-id: uint, task-id: uint} {
    description: (string-ascii 200),
    priority: uint,
    frequency: (string-ascii 50), ;; "daily", "weekly", "once", etc.
    completed: bool,
    completed-at: (optional uint),
    notes: (string-ascii 300)
})

;; Check-in records
(define-map check-ins {booking-id: uint, check-in-id: uint} {
    caregiver: principal,
    timestamp: uint,
    status-report: (string-ascii 500),
    photo-hash: (optional (string-ascii 64)),
    location-verified: bool,
    emergency-noted: bool
})

;; Counters
(define-data-var next-booking-id uint u1)
(define-data-var next-task-id uint u1)
(define-data-var next-checkin-id uint u1)

;; Booking functions
(define-public (create-booking
    (caregiver principal)
    (start-date uint)
    (end-date uint)
    (payment uint)
    (instructions (string-ascii 500)))
    (let ((caller tx-sender)
          (booking-id (var-get next-booking-id))
          (homeowner-profile (unwrap! (map-get? user-profiles caller) ERR-PROFILE-NOT-FOUND))
          (caregiver-profile (unwrap! (map-get? user-profiles caregiver) ERR-PROFILE-NOT-FOUND)))

        (asserts! (is-eq (get profile-type homeowner-profile) PROFILE-TYPE-HOMEOWNER) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get profile-type caregiver-profile) PROFILE-TYPE-CAREGIVER) ERR-INVALID-INPUT)
        (asserts! (< start-date end-date) ERR-INVALID-DATES)
        (asserts! (> start-date stacks-block-height) ERR-INVALID-DATES)

        (map-set bookings booking-id {
            homeowner: caller,
            caregiver: caregiver,
            start-date: start-date,
            end-date: end-date,
            status: STATUS-PENDING,
            total-payment: payment,
            special-instructions: instructions,
            created-at: stacks-block-height,
            confirmed-at: none,
            completed-at: none
        })

        (var-set next-booking-id (+ booking-id u1))
        (ok booking-id)))

(define-public (confirm-booking (booking-id uint))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND)))

        (asserts! (is-eq caller (get caregiver booking)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-INVALID-STATUS)

        (map-set bookings booking-id
            (merge booking {
                status: STATUS-CONFIRMED,
                confirmed-at: (some stacks-block-height)
            }))
        (ok true)))

(define-public (start-booking (booking-id uint))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND)))

        (asserts! (is-eq caller (get caregiver booking)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status booking) STATUS-CONFIRMED) ERR-INVALID-STATUS)
        (asserts! (>= stacks-block-height (get start-date booking)) ERR-INVALID-DATES)

        (map-set bookings booking-id
            (merge booking {status: STATUS-IN-PROGRESS}))
        (ok true)))

(define-public (complete-booking (booking-id uint))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND)))

        (asserts! (or (is-eq caller (get caregiver booking))
                     (is-eq caller (get homeowner booking))) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status booking) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)

        (map-set bookings booking-id
            (merge booking {
                status: STATUS-COMPLETED,
                completed-at: (some stacks-block-height)
            }))
        (ok true)))

;; Task management functions
(define-public (add-task
    (booking-id uint)
    (description (string-ascii 200))
    (priority uint)
    (frequency (string-ascii 50)))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
          (task-id (var-get next-task-id)))

        (asserts! (is-eq caller (get homeowner booking)) ERR-NOT-AUTHORIZED)
        (asserts! (<= priority PRIORITY-CRITICAL) ERR-INVALID-INPUT)

        (map-set tasks {booking-id: booking-id, task-id: task-id} {
            description: description,
            priority: priority,
            frequency: frequency,
            completed: false,
            completed-at: none,
            notes: ""
        })

        (var-set next-task-id (+ task-id u1))
        (ok task-id)))

(define-public (complete-task
    (booking-id uint)
    (task-id uint)
    (notes (string-ascii 300)))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
          (task-key {booking-id: booking-id, task-id: task-id})
          (task (unwrap! (map-get? tasks task-key) ERR-TASK-NOT-FOUND)))

        (asserts! (is-eq caller (get caregiver booking)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get completed task)) ERR-INVALID-STATUS)

        (map-set tasks task-key
            (merge task {
                completed: true,
                completed-at: (some stacks-block-height),
                notes: notes
            }))
        (ok true)))

;; Check-in functions
(define-public (create-checkin
    (booking-id uint)
    (status-report (string-ascii 500))
    (photo-hash (optional (string-ascii 64)))
    (location-verified bool)
    (emergency-noted bool))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
          (checkin-id (var-get next-checkin-id)))

        (asserts! (is-eq caller (get caregiver booking)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status booking) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)

        (map-set check-ins {booking-id: booking-id, check-in-id: checkin-id} {
            caregiver: caller,
            timestamp: stacks-block-height,
            status-report: status-report,
            photo-hash: photo-hash,
            location-verified: location-verified,
            emergency-noted: emergency-noted
        })

        (var-set next-checkin-id (+ checkin-id u1))
        (ok checkin-id)))

;; Read-only functions
(define-read-only (get-booking (booking-id uint))
    (map-get? bookings booking-id))

(define-read-only (get-task (booking-id uint) (task-id uint))
    (map-get? tasks {booking-id: booking-id, task-id: task-id}))

(define-read-only (get-checkin (booking-id uint) (checkin-id uint))
    (map-get? check-ins {booking-id: booking-id, check-in-id: checkin-id}))

(define-read-only (get-booking-status (booking-id uint))
    (match (map-get? bookings booking-id)
        booking (get status booking)
        u0))

(define-read-only (get-next-booking-id)
    (var-get next-booking-id))

(define-read-only (count-completed-tasks (booking-id uint))
    ;; This would need to be implemented with a more complex iteration
    ;; For now, returns a placeholder
    u0)

;; Emergency contact function
(define-public (report-emergency (booking-id uint) (emergency-details (string-ascii 500)))
    (let ((caller tx-sender)
          (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND)))

        (asserts! (or (is-eq caller (get caregiver booking))
                     (is-eq caller (get homeowner booking))) ERR-NOT-AUTHORIZED)

        ;; Create emergency check-in
        (unwrap-panic (create-checkin booking-id emergency-details none false true))
        (ok true)))

;; Contract initialization
(define-data-var contract-owner principal tx-sender)

(define-read-only (get-contract-owner)
    (var-get contract-owner))

;; Admin functions
(define-public (verify-profile (user principal))
    (let ((caller tx-sender)
          (user-profile (unwrap! (map-get? user-profiles user) ERR-PROFILE-NOT-FOUND)))

        (asserts! (is-eq caller (var-get contract-owner)) ERR-NOT-AUTHORIZED)

        (map-set user-profiles user
            (merge user-profile {verified: true}))
        (ok true)))

(define-public (set-contract-owner (new-owner principal))
    (let ((caller tx-sender))
        (asserts! (is-eq caller (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (var-set contract-owner new-owner)
        (ok true)))
