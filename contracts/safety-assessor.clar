(define-map organizations
  { org-id: uint }
  {
    org-name: (string-ascii 100),
    industry-type: (string-ascii 50),
    employee-count: uint,
    assessment-status: (string-ascii 20),
    last-assessment-date: uint
  }
)

(define-map organizational-assessments
  { assessment-id: uint }
  {
    org-id: uint,
    assessment-date: uint,
    leadership-commitment: uint,
    policy-implementation: uint,
    reporting-culture: uint,
    overall-maturity: uint
  }
)

(define-map behavior-observations
  { observation-id: uint }
  {
    org-id: uint,
    observation-date: uint,
    safe-behaviors-count: uint,
    risky-behaviors-count: uint,
    behavior-score: uint
  }
)

(define-map leadership-engagement
  { engagement-id: uint }
  {
    org-id: uint,
    engagement-date: uint,
    visible-leadership: uint,
    hazard-awareness: uint,
    safety-priority-rank: uint
  }
)

(define-map improvement-plans
  { plan-id: uint }
  {
    org-id: uint,
    plan-date: uint,
    priority-areas: (string-ascii 200),
    target-improvements: (string-ascii 200),
    implementation-timeline: uint,
    status: (string-ascii 20)
  }
)

(define-data-var org-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var observation-counter uint u0)
(define-data-var engagement-counter uint u0)
(define-data-var plan-counter uint u0)

(define-public (register-organization (name (string-ascii 100)) (industry (string-ascii 50)) (employees uint))
  (let ((org-id (+ (var-get org-counter) u1)))
    (map-insert organizations
      { org-id: org-id }
      {
        org-name: name,
        industry-type: industry,
        employee-count: employees,
        assessment-status: "pending",
        last-assessment-date: u0
      }
    )
    (var-set org-counter org-id)
    (ok org-id)
  )
)

(define-public (perform-organizational-assessment (org-id uint) (leadership uint) (policy uint) (reporting uint))
  (let ((assessment-id (+ (var-get assessment-counter) u1)))
    (if (and (<= leadership u100) (<= policy u100) (<= reporting u100))
      (match (map-get? organizations { org-id: org-id })
        org (begin
          (let ((maturity (/ (+ leadership (+ policy reporting)) u3)))
            (map-insert organizational-assessments
              { assessment-id: assessment-id }
              {
                org-id: org-id,
                assessment-date: u0,
                leadership-commitment: leadership,
                policy-implementation: policy,
                reporting-culture: reporting,
                overall-maturity: maturity
              }
            )
            (map-set organizations
              { org-id: org-id }
              (merge org { assessment-status: "assessed", last-assessment-date: u0 })
            )
            (var-set assessment-counter assessment-id)
            (ok assessment-id)
          )
        )
        (err ERR_ORG_NOT_FOUND)
      )
      (err ERR_INVALID_SCORE)
    )
  )
)

(define-public (record-behavior-observation (org-id uint) (safe-count uint) (risky-count uint))
  (let ((observation-id (+ (var-get observation-counter) u1)))
    (match (map-get? organizations { org-id: org-id })
      org (begin
        (let ((total (+ safe-count risky-count)))
          (if (> total u0)
            (let ((score (/ (* safe-count u100) total)))
              (map-insert behavior-observations
                { observation-id: observation-id }
                {
                  org-id: org-id,
                  observation-date: u0,
                  safe-behaviors-count: safe-count,
                  risky-behaviors-count: risky-count,
                  behavior-score: score
                }
              )
              (var-set observation-counter observation-id)
              (ok observation-id)
            )
            (err ERR_INVALID_OBSERVATION)
          )
        )
      )
      (err ERR_ORG_NOT_FOUND)
    )
  )
)

(define-public (assess-leadership-engagement (org-id uint) (visible-leadership uint) (hazard-aware uint) (priority-rank uint))
  (let ((engagement-id (+ (var-get engagement-counter) u1)))
    (if (and (<= visible-leadership u100) (<= hazard-aware u100) (<= priority-rank u10))
      (match (map-get? organizations { org-id: org-id })
        org (begin
          (map-insert leadership-engagement
            { engagement-id: engagement-id }
            {
              org-id: org-id,
              engagement-date: u0,
              visible-leadership: visible-leadership,
              hazard-awareness: hazard-aware,
              safety-priority-rank: priority-rank
            }
          )
          (var-set engagement-counter engagement-id)
          (ok engagement-id)
        )
        (err ERR_ORG_NOT_FOUND)
      )
      (err ERR_INVALID_LEADERSHIP_SCORE)
    )
  )
)

(define-public (create-improvement-plan (org-id uint) (priorities (string-ascii 200)) (improvements (string-ascii 200)) (timeline uint))
  (let ((plan-id (+ (var-get plan-counter) u1)))
    (match (map-get? organizations { org-id: org-id })
      org (begin
        (map-insert improvement-plans
          { plan-id: plan-id }
          {
            org-id: org-id,
            plan-date: u0,
            priority-areas: priorities,
            target-improvements: improvements,
            implementation-timeline: timeline,
            status: "draft"
          }
        )
        (var-set plan-counter plan-id)
        (ok plan-id)
      )
      (err ERR_ORG_NOT_FOUND)
    )
  )
)

(define-public (approve-improvement-plan (plan-id uint))
  (match (map-get? improvement-plans { plan-id: plan-id })
    plan (begin
      (map-set improvement-plans
        { plan-id: plan-id }
        (merge plan { status: "approved" })
      )
      (ok true)
    )
    (err ERR_PLAN_NOT_FOUND)
  )
)

(define-read-only (get-organization (org-id uint))
  (map-get? organizations { org-id: org-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? organizational-assessments { assessment-id: assessment-id })
)

(define-read-only (get-observation (observation-id uint))
  (map-get? behavior-observations { observation-id: observation-id })
)

(define-read-only (get-engagement (engagement-id uint))
  (map-get? leadership-engagement { engagement-id: engagement-id })
)

(define-read-only (get-plan (plan-id uint))
  (map-get? improvement-plans { plan-id: plan-id })
)

(define-constant ERR_ORG_NOT_FOUND (err u1))
(define-constant ERR_PLAN_NOT_FOUND (err u2))
(define-constant ERR_INVALID_SCORE (err u3))
(define-constant ERR_INVALID_OBSERVATION (err u4))
(define-constant ERR_INVALID_LEADERSHIP_SCORE (err u5))
