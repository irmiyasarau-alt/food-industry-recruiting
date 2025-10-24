(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))

(define-map candidates
  { candidate-id: uint }
  {
    candidate-address: principal,
    recruiter: principal,
    skills: (string-ascii 150),
    experience-level: (string-ascii 30),
    status: (string-ascii 20),
    sourced-date: uint
  }
)

(define-map skill-assessments
  { candidate-id: uint, assessment-id: uint }
  {
    assessment-type: (string-ascii 50),
    score: uint,
    assessment-date: uint,
    evaluator: principal
  }
)

(define-map placements
  { placement-id: uint }
  {
    candidate-id: uint,
    employer: principal,
    position: (string-ascii 100),
    placement-date: uint,
    recruiter: principal,
    retention-status: (string-ascii 20)
  }
)

(define-map retention-support
  { placement-id: uint, support-id: uint }
  {
    support-type: (string-ascii 50),
    intervention-date: uint,
    outcome: (string-ascii 100)
  }
)

(define-data-var candidate-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var placement-counter uint u0)
(define-data-var support-counter uint u0)

(define-public (source-candidate (candidate-address principal) (skills (string-ascii 150)) (experience-level (string-ascii 30)))
  (let
    (
      (new-candidate-id (+ (var-get candidate-counter) u1))
    )
    (asserts! (> (len skills) u0) err-invalid-input)
    (asserts! (> (len experience-level) u0) err-invalid-input)
    (map-set candidates
      { candidate-id: new-candidate-id }
      {
        candidate-address: candidate-address,
        recruiter: tx-sender,
        skills: skills,
        experience-level: experience-level,
        status: "active",
        sourced-date: burn-block-height
      }
    )
    (var-set candidate-counter new-candidate-id)
    (ok new-candidate-id)
  )
)

(define-public (assess-skills (candidate-id uint) (assessment-type (string-ascii 50)) (score uint))
  (let
    (
      (candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found))
      (new-assessment-id (+ (var-get assessment-counter) u1))
    )
    (asserts! (is-eq (get recruiter candidate) tx-sender) err-unauthorized)
    (asserts! (<= score u100) err-invalid-input)
    (map-set skill-assessments
      { candidate-id: candidate-id, assessment-id: new-assessment-id }
      {
        assessment-type: assessment-type,
        score: score,
        assessment-date: burn-block-height,
        evaluator: tx-sender
      }
    )
    (var-set assessment-counter new-assessment-id)
    (ok new-assessment-id)
  )
)

(define-public (place-candidate (candidate-id uint) (employer principal) (position (string-ascii 100)))
  (let
    (
      (candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found))
      (new-placement-id (+ (var-get placement-counter) u1))
    )
    (asserts! (is-eq (get recruiter candidate) tx-sender) err-unauthorized)
    (asserts! (> (len position) u0) err-invalid-input)
    (map-set placements
      { placement-id: new-placement-id }
      {
        candidate-id: candidate-id,
        employer: employer,
        position: position,
        placement-date: burn-block-height,
        recruiter: tx-sender,
        retention-status: "active"
      }
    )
    (map-set candidates
      { candidate-id: candidate-id }
      (merge candidate { status: "placed" })
    )
    (var-set placement-counter new-placement-id)
    (ok new-placement-id)
  )
)

(define-public (provide-retention-support (placement-id uint) (support-type (string-ascii 50)) (outcome (string-ascii 100)))
  (let
    (
      (placement (unwrap! (map-get? placements { placement-id: placement-id }) err-not-found))
      (new-support-id (+ (var-get support-counter) u1))
    )
    (asserts! (is-eq (get recruiter placement) tx-sender) err-unauthorized)
    (asserts! (> (len support-type) u0) err-invalid-input)
    (map-set retention-support
      { placement-id: placement-id, support-id: new-support-id }
      {
        support-type: support-type,
        intervention-date: burn-block-height,
        outcome: outcome
      }
    )
    (var-set support-counter new-support-id)
    (ok new-support-id)
  )
)

(define-public (update-retention-status (placement-id uint) (new-status (string-ascii 20)))
  (let
    (
      (placement (unwrap! (map-get? placements { placement-id: placement-id }) err-not-found))
    )
    (asserts! (is-eq (get recruiter placement) tx-sender) err-unauthorized)
    (map-set placements
      { placement-id: placement-id }
      (merge placement { retention-status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-candidate (candidate-id uint))
  (ok (map-get? candidates { candidate-id: candidate-id }))
)

(define-read-only (get-skill-assessment (candidate-id uint) (assessment-id uint))
  (ok (map-get? skill-assessments { candidate-id: candidate-id, assessment-id: assessment-id }))
)

(define-read-only (get-placement (placement-id uint))
  (ok (map-get? placements { placement-id: placement-id }))
)

(define-read-only (get-retention-support (placement-id uint) (support-id uint))
  (ok (map-get? retention-support { placement-id: placement-id, support-id: support-id }))
)

(define-read-only (get-candidate-count)
  (ok (var-get candidate-counter))
)

