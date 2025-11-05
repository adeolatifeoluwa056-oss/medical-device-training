;; Medical Device Training Education Platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-not-verified (err u103))

;; Data Variables
(define-data-var trainee-count uint u0)
(define-data-var program-count uint u0)

;; Data Maps
(define-map training-programs
  { program-id: uint }
  {
    device-name: (string-ascii 150),
    description: (string-ascii 300),
    instructor: principal,
    active: bool
  }
)

(define-map trainees
  { trainee-id: uint }
  {
    trainee-principal: principal,
    enrolled-date: uint,
    active: bool
  }
)

(define-map product-training
  { program-id: uint, trainee-id: uint }
  {
    training-date: uint,
    module-content: (string-ascii 200),
    completed: bool
  }
)

(define-map clinical-application
  { program-id: uint, trainee-id: uint, session-id: uint }
  {
    application-scenario: (string-ascii 300),
    understanding-score: uint,
    session-date: uint
  }
)

(define-map hands-on-practice
  { program-id: uint, trainee-id: uint, practice-id: uint }
  {
    practice-type: (string-ascii 100),
    duration-minutes: uint,
    proficiency-level: uint,
    practice-date: uint,
    supervisor: principal
  }
)

(define-map competency-verification
  { program-id: uint, trainee-id: uint }
  {
    verified: bool,
    verification-date: uint,
    competency-score: uint,
    verifier: principal,
    notes: (string-ascii 300)
  }
)

;; Read-only functions
(define-read-only (get-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-trainee (trainee-id uint))
  (map-get? trainees { trainee-id: trainee-id })
)

(define-read-only (get-product-training (program-id uint) (trainee-id uint))
  (map-get? product-training { program-id: program-id, trainee-id: trainee-id })
)

(define-read-only (get-clinical-application (program-id uint) (trainee-id uint) (session-id uint))
  (map-get? clinical-application { program-id: program-id, trainee-id: trainee-id, session-id: session-id })
)

(define-read-only (get-practice-record (program-id uint) (trainee-id uint) (practice-id uint))
  (map-get? hands-on-practice { program-id: program-id, trainee-id: trainee-id, practice-id: practice-id })
)

(define-read-only (get-competency (program-id uint) (trainee-id uint))
  (map-get? competency-verification { program-id: program-id, trainee-id: trainee-id })
)

(define-read-only (get-program-count)
  (ok (var-get program-count))
)

;; Public functions
(define-public (create-training-program (device-name (string-ascii 150)) (description (string-ascii 300)))
  (let
    (
      (new-program-id (+ (var-get program-count) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set training-programs
      { program-id: new-program-id }
      {
        device-name: device-name,
        description: description,
        instructor: tx-sender,
        active: true
      }
    )
    (var-set program-count new-program-id)
    (ok new-program-id)
  )
)

(define-public (enroll-trainee (trainee-principal principal))
  (let
    (
      (new-trainee-id (+ (var-get trainee-count) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set trainees
      { trainee-id: new-trainee-id }
      {
        trainee-principal: trainee-principal,
        enrolled-date: burn-block-height,
        active: true
      }
    )
    (var-set trainee-count new-trainee-id)
    (ok new-trainee-id)
  )
)

(define-public (conduct-product-training (program-id uint) (trainee-id uint) (module-content (string-ascii 200)))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
      (trainee (unwrap! (map-get? trainees { trainee-id: trainee-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get instructor program))) err-unauthorized)
    (ok (map-set product-training
      { program-id: program-id, trainee-id: trainee-id }
      {
        training-date: burn-block-height,
        module-content: module-content,
        completed: false
      }
    ))
  )
)

(define-public (complete-product-training (program-id uint) (trainee-id uint))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
      (training (unwrap! (map-get? product-training { program-id: program-id, trainee-id: trainee-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get instructor program))) err-unauthorized)
    (ok (map-set product-training
      { program-id: program-id, trainee-id: trainee-id }
      (merge training { completed: true })
    ))
  )
)

(define-public (record-clinical-application (program-id uint) (trainee-id uint) (session-id uint) (application-scenario (string-ascii 300)) (understanding-score uint))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get instructor program))) err-unauthorized)
    (ok (map-set clinical-application
      { program-id: program-id, trainee-id: trainee-id, session-id: session-id }
      {
        application-scenario: application-scenario,
        understanding-score: understanding-score,
        session-date: burn-block-height
      }
    ))
  )
)

(define-public (log-hands-on-practice (program-id uint) (trainee-id uint) (practice-id uint) (practice-type (string-ascii 100)) (duration-minutes uint) (proficiency-level uint))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get instructor program))) err-unauthorized)
    (ok (map-set hands-on-practice
      { program-id: program-id, trainee-id: trainee-id, practice-id: practice-id }
      {
        practice-type: practice-type,
        duration-minutes: duration-minutes,
        proficiency-level: proficiency-level,
        practice-date: burn-block-height,
        supervisor: tx-sender
      }
    ))
  )
)

(define-public (verify-competency (program-id uint) (trainee-id uint) (competency-score uint) (notes (string-ascii 300)))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
      (trainee (unwrap! (map-get? trainees { trainee-id: trainee-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get instructor program))) err-unauthorized)
    (ok (map-set competency-verification
      { program-id: program-id, trainee-id: trainee-id }
      {
        verified: true,
        verification-date: burn-block-height,
        competency-score: competency-score,
        verifier: tx-sender,
        notes: notes
      }
    ))
  )
)

