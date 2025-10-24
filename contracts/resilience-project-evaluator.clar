;; Resilience Project Evaluator
;; Evaluates and prioritizes community resilience investments based on impact potential,
;; financial viability, and community benefit with transparent scoring and decision-making.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-score (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-project-closed (err u106))

;; Project status constants
(define-constant status-proposed u1)
(define-constant status-under-review u2)
(define-constant status-approved u3)
(define-constant status-rejected u4)
(define-constant status-active u5)
(define-constant status-completed u6)

;; Data Variables
(define-data-var project-counter uint u0)
(define-data-var expert-counter uint u0)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    title: (string-ascii 100),
    proposer: principal,
    category: (string-ascii 50),
    funding-required: uint,
    impact-score: uint,
    financial-score: uint,
    community-score: uint,
    risk-score: uint,
    total-score: uint,
    status: uint,
    created-at: uint,
    votes-for: uint,
    votes-against: uint
  }
)

(define-map project-details
  { project-id: uint }
  {
    description: (string-ascii 500),
    expected-roi: uint,
    timeline: uint,
    jobs-created: uint,
    environmental-impact: uint
  }
)

(define-map community-votes
  { project-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

(define-map experts
  { expert-id: uint }
  {
    expert: principal,
    specialty: (string-ascii 50),
    active: bool
  }
)

(define-map expert-evaluations
  { project-id: uint, expert: principal }
  {
    technical-score: uint,
    feasibility-score: uint,
    sustainability-score: uint,
    recommendation: bool,
    notes: (string-ascii 200)
  }
)

(define-map risk-assessments
  { project-id: uint }
  {
    market-risk: uint,
    operational-risk: uint,
    financial-risk: uint,
    regulatory-risk: uint,
    overall-risk: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-project-details (project-id uint))
  (map-get? project-details { project-id: project-id })
)

(define-read-only (get-risk-assessment (project-id uint))
  (map-get? risk-assessments { project-id: project-id })
)

(define-read-only (get-expert-evaluation (project-id uint) (expert principal))
  (map-get? expert-evaluations { project-id: project-id, expert: expert })
)

(define-read-only (get-community-vote (project-id uint) (voter principal))
  (map-get? community-votes { project-id: project-id, voter: voter })
)

(define-read-only (get-expert (expert-id uint))
  (map-get? experts { expert-id: expert-id })
)

(define-read-only (get-project-counter)
  (ok (var-get project-counter))
)

(define-read-only (calculate-total-score (impact uint) (financial uint) (community uint) (risk uint))
  (ok (/ (+ (* impact u3) (* financial u2) (* community u3) (- u100 (* risk u2))) u10))
)

;; Public functions
(define-public (submit-project
    (title (string-ascii 100))
    (description (string-ascii 500))
    (category (string-ascii 50))
    (funding-required uint)
    (expected-roi uint)
    (timeline uint)
    (jobs-created uint)
    (environmental-impact uint)
  )
  (let
    (
      (new-project-id (+ (var-get project-counter) u1))
    )
    (map-set projects
      { project-id: new-project-id }
      {
        title: title,
        proposer: tx-sender,
        category: category,
        funding-required: funding-required,
        impact-score: u0,
        financial-score: u0,
        community-score: u0,
        risk-score: u0,
        total-score: u0,
        status: status-proposed,
        created-at: stacks-block-height,
        votes-for: u0,
        votes-against: u0
      }
    )
    (map-set project-details
      { project-id: new-project-id }
      {
        description: description,
        expected-roi: expected-roi,
        timeline: timeline,
        jobs-created: jobs-created,
        environmental-impact: environmental-impact
      }
    )
    (var-set project-counter new-project-id)
    (ok new-project-id)
  )
)

(define-public (update-project-status (project-id uint) (new-status uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    ))
  )
)

(define-public (register-expert (expert principal) (specialty (string-ascii 50)))
  (let
    (
      (new-expert-id (+ (var-get expert-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set experts
      { expert-id: new-expert-id }
      {
        expert: expert,
        specialty: specialty,
        active: true
      }
    )
    (var-set expert-counter new-expert-id)
    (ok new-expert-id)
  )
)

(define-public (submit-expert-evaluation
    (project-id uint)
    (technical-score uint)
    (feasibility-score uint)
    (sustainability-score uint)
    (recommendation bool)
    (notes (string-ascii 200))
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (<= technical-score u100) err-invalid-score)
    (asserts! (<= feasibility-score u100) err-invalid-score)
    (asserts! (<= sustainability-score u100) err-invalid-score)
    (map-set expert-evaluations
      { project-id: project-id, expert: tx-sender }
      {
        technical-score: technical-score,
        feasibility-score: feasibility-score,
        sustainability-score: sustainability-score,
        recommendation: recommendation,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (submit-risk-assessment
    (project-id uint)
    (market-risk uint)
    (operational-risk uint)
    (financial-risk uint)
    (regulatory-risk uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (overall-risk (/ (+ market-risk operational-risk financial-risk regulatory-risk) u4))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= market-risk u100) err-invalid-score)
    (asserts! (<= operational-risk u100) err-invalid-score)
    (asserts! (<= financial-risk u100) err-invalid-score)
    (asserts! (<= regulatory-risk u100) err-invalid-score)
    (map-set risk-assessments
      { project-id: project-id }
      {
        market-risk: market-risk,
        operational-risk: operational-risk,
        financial-risk: financial-risk,
        regulatory-risk: regulatory-risk,
        overall-risk: overall-risk
      }
    )
    (ok overall-risk)
  )
)

(define-public (submit-community-vote (project-id uint) (vote bool) (weight uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (existing-vote (map-get? community-votes { project-id: project-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (not (is-eq (get status project) status-completed)) err-project-closed)
    (map-set community-votes
      { project-id: project-id, voter: tx-sender }
      { vote: vote, weight: weight }
    )
    (if vote
      (map-set projects
        { project-id: project-id }
        (merge project { votes-for: (+ (get votes-for project) weight) })
      )
      (map-set projects
        { project-id: project-id }
        (merge project { votes-against: (+ (get votes-against project) weight) })
      )
    )
    (ok true)
  )
)

(define-public (score-project
    (project-id uint)
    (impact-score uint)
    (financial-score uint)
    (community-score uint)
    (risk-score uint)
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (calculated-score (unwrap! (calculate-total-score impact-score financial-score community-score risk-score) err-invalid-score))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= impact-score u100) err-invalid-score)
    (asserts! (<= financial-score u100) err-invalid-score)
    (asserts! (<= community-score u100) err-invalid-score)
    (asserts! (<= risk-score u100) err-invalid-score)
    (ok (map-set projects
      { project-id: project-id }
      (merge project {
        impact-score: impact-score,
        financial-score: financial-score,
        community-score: community-score,
        risk-score: risk-score,
        total-score: calculated-score,
        status: status-under-review
      })
    ))
  )
)

;; title: resilience-project-evaluator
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

