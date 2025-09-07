;; Community Theater Management Smart Contract
;; Manages auditions, rehearsals, ticket sales, and volunteer coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-already-registered (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-date (err u106))

;; Data Variables
(define-data-var production-counter uint u0)
(define-data-var audition-counter uint u0)
(define-data-var rehearsal-counter uint u0)
(define-data-var ticket-counter uint u0)
(define-data-var volunteer-counter uint u0)

;; Data Maps

;; Productions
(define-map productions uint {
  name: (string-ascii 100),
  director: principal,
  start-date: uint,
  end-date: uint,
  ticket-price: uint,
  total-tickets: uint,
  sold-tickets: uint,
  active: bool
})

;; Auditions
(define-map auditions uint {
  production-id: uint,
  role: (string-ascii 50),
  audition-date: uint,
  requirements: (string-ascii 200),
  slots-available: uint,
  slots-filled: uint,
  active: bool
})

;; Audition Applications
(define-map audition-applications { audition-id: uint, applicant: principal } {
  name: (string-ascii 100),
  experience: (string-ascii 300),
  contact: (string-ascii 100),
  applied-at: uint
})

;; Rehearsals
(define-map rehearsals uint {
  production-id: uint,
  date: uint,
  start-time: uint,
  end-time: uint,
  location: (string-ascii 100),
  notes: (string-ascii 200)
})

;; Tickets
(define-map tickets uint {
  production-id: uint,
  buyer: principal,
  seat-number: uint,
  purchase-date: uint,
  price: uint
})

;; Volunteers
(define-map volunteers uint {
  name: (string-ascii 100),
  email: (string-ascii 100),
  skills: (string-ascii 200),
  availability: (string-ascii 100),
  registered-by: principal,
  registered-at: uint,
  active: bool
})

;; Volunteer Assignments
(define-map volunteer-assignments { volunteer-id: uint, production-id: uint } {
  role: (string-ascii 100),
  assigned-at: uint,
  assigned-by: principal
})

;; Public Functions

;; Production Management
(define-public (create-production (name (string-ascii 100)) (director principal) (start-date uint) (end-date uint) (ticket-price uint) (total-tickets uint))
  (let ((production-id (+ (var-get production-counter) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (< start-date end-date) err-invalid-date)
    (map-set productions production-id {
      name: name,
      director: director,
      start-date: start-date,
      end-date: end-date,
      ticket-price: ticket-price,
      total-tickets: total-tickets,
      sold-tickets: u0,
      active: true
    })
    (var-set production-counter production-id)
    (ok production-id)
  )
)

(define-public (update-production (production-id uint) (name (string-ascii 100)) (start-date uint) (end-date uint) (ticket-price uint))
  (let ((production (unwrap! (map-get? productions production-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (< start-date end-date) err-invalid-date)
    (map-set productions production-id (merge production {
      name: name,
      start-date: start-date,
      end-date: end-date,
      ticket-price: ticket-price
    }))
    (ok true)
  )
)

;; Audition Management
(define-public (create-audition (production-id uint) (role (string-ascii 50)) (audition-date uint) (requirements (string-ascii 200)) (slots-available uint))
  (let ((audition-id (+ (var-get audition-counter) u1)))
    (asserts! (is-some (map-get? productions production-id)) err-not-found)
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set auditions audition-id {
      production-id: production-id,
      role: role,
      audition-date: audition-date,
      requirements: requirements,
      slots-available: slots-available,
      slots-filled: u0,
      active: true
    })
    (var-set audition-counter audition-id)
    (ok audition-id)
  )
)

(define-public (apply-for-audition (audition-id uint) (name (string-ascii 100)) (experience (string-ascii 300)) (contact (string-ascii 100)))
  (let ((audition (unwrap! (map-get? auditions audition-id) err-not-found)))
    (asserts! (get active audition) err-not-found)
    (asserts! (< (get slots-filled audition) (get slots-available audition)) err-insufficient-funds)
    (asserts! (is-none (map-get? audition-applications { audition-id: audition-id, applicant: tx-sender })) err-already-registered)
    (map-set audition-applications { audition-id: audition-id, applicant: tx-sender } {
      name: name,
      experience: experience,
      contact: contact,
      applied-at: burn-block-height
    })
    (map-set auditions audition-id (merge audition {
      slots-filled: (+ (get slots-filled audition) u1)
    }))
    (ok true)
  )
)

;; Rehearsal Management
(define-public (schedule-rehearsal (production-id uint) (date uint) (start-time uint) (end-time uint) (location (string-ascii 100)) (notes (string-ascii 200)))
  (let ((rehearsal-id (+ (var-get rehearsal-counter) u1)))
    (asserts! (is-some (map-get? productions production-id)) err-not-found)
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (< start-time end-time) err-invalid-date)
    (map-set rehearsals rehearsal-id {
      production-id: production-id,
      date: date,
      start-time: start-time,
      end-time: end-time,
      location: location,
      notes: notes
    })
    (var-set rehearsal-counter rehearsal-id)
    (ok rehearsal-id)
  )
)

;; Ticket Sales
(define-public (buy-ticket (production-id uint) (seat-number uint))
  (let (
    (production (unwrap! (map-get? productions production-id) err-not-found))
    (ticket-id (+ (var-get ticket-counter) u1))
    (price (get ticket-price production))
  )
    (asserts! (get active production) err-not-found)
    (asserts! (< (get sold-tickets production) (get total-tickets production)) err-insufficient-funds)
    (asserts! (>= (stx-get-balance tx-sender) price) err-insufficient-funds)
    (try! (stx-transfer? price tx-sender contract-owner))
    (map-set tickets ticket-id {
      production-id: production-id,
      buyer: tx-sender,
      seat-number: seat-number,
      purchase-date: burn-block-height,
      price: price
    })
    (map-set productions production-id (merge production {
      sold-tickets: (+ (get sold-tickets production) u1)
    }))
    (var-set ticket-counter ticket-id)
    (ok ticket-id)
  )
)

;; Volunteer Management
(define-public (register-volunteer (name (string-ascii 100)) (email (string-ascii 100)) (skills (string-ascii 200)) (availability (string-ascii 100)))
  (let ((volunteer-id (+ (var-get volunteer-counter) u1)))
    (map-set volunteers volunteer-id {
      name: name,
      email: email,
      skills: skills,
      availability: availability,
      registered-by: tx-sender,
      registered-at: burn-block-height,
      active: true
    })
    (var-set volunteer-counter volunteer-id)
    (ok volunteer-id)
  )
)

(define-public (assign-volunteer (volunteer-id uint) (production-id uint) (role (string-ascii 100)))
  (begin
    (asserts! (is-some (map-get? volunteers volunteer-id)) err-not-found)
    (asserts! (is-some (map-get? productions production-id)) err-not-found)
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set volunteer-assignments { volunteer-id: volunteer-id, production-id: production-id } {
      role: role,
      assigned-at: burn-block-height,
      assigned-by: tx-sender
    })
    (ok true)
  )
)

;; Read Only Functions

(define-read-only (get-production (production-id uint))
  (map-get? productions production-id)
)

(define-read-only (get-audition (audition-id uint))
  (map-get? auditions audition-id)
)

(define-read-only (get-audition-application (audition-id uint) (applicant principal))
  (map-get? audition-applications { audition-id: audition-id, applicant: applicant })
)

(define-read-only (get-rehearsal (rehearsal-id uint))
  (map-get? rehearsals rehearsal-id)
)

(define-read-only (get-ticket (ticket-id uint))
  (map-get? tickets ticket-id)
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers volunteer-id)
)

(define-read-only (get-volunteer-assignment (volunteer-id uint) (production-id uint))
  (map-get? volunteer-assignments { volunteer-id: volunteer-id, production-id: production-id })
)

(define-read-only (get-production-counter)
  (var-get production-counter)
)

(define-read-only (get-audition-counter)
  (var-get audition-counter)
)

(define-read-only (get-rehearsal-counter)
  (var-get rehearsal-counter)
)

(define-read-only (get-ticket-counter)
  (var-get ticket-counter)
)

(define-read-only (get-volunteer-counter)
  (var-get volunteer-counter)
)
