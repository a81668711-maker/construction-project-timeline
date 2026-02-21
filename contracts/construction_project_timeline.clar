;; title: construction_project_timeline
;; version: 1.0.0
;; summary: Smart contract for Construction Project Timeline

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-PROJECT-NOT-ACTIVE (err u402))
(define-constant ERR-MILESTONE-NOT-FOUND (err u405))
(define-constant ERR-INVALID-DATE (err u403))

(define-data-var total-projects uint u0)
(define-data-var contract-admin principal contract-owner)

(define-map projects
  { project-id: uint }
  {
    project-name: (string-ascii 100),
    description: (string-ascii 500),
    client: principal,
    project-manager: principal,
    start-block: uint,
    estimated-end-block: uint,
    actual-end-block: (optional uint),
    budget: uint,
    spent: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    description: (string-ascii 300),
    scheduled-block: uint,
    completion-block: (optional uint),
    status: (string-ascii 20),
    deliverables: (string-ascii 200)
  }
)

(define-map milestone-counter
  { project-id: uint }
  { count: uint }
)

(define-map project-members
  { project-id: uint, member: principal }
  { role: (string-ascii 50) }
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-total-projects)
  (var-get total-projects)
)

(define-read-only (get-project-status (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (ok (get status (unwrap-panic project)))
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-milestone-count (project-id uint))
  (let ((counter (map-get? milestone-counter { project-id: project-id })))
    (if (is-some counter)
      (ok (get count (unwrap-panic counter)))
      (ok u0)
    )
  )
)

(define-read-only (get-project-progress (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (let ((proj (unwrap-panic project)))
        (ok {
          budget: (get budget proj),
          spent: (get spent proj),
          status: (get status proj),
          progress-percentage: (if (> (get budget proj) u0)
            (/ (* (get spent proj) u100) (get budget proj))
            u0
          )
        })
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (create-project
  (project-name (string-ascii 100))
  (description (string-ascii 500))
  (client principal)
  (project-manager principal)
  (estimated-duration uint)
  (budget uint)
)
  (let ((project-id (var-get total-projects)))
    (if (and
      (> (len project-name) u0)
      (> budget u0)
      (> estimated-duration u0)
    )
      (begin
        (map-set projects
          { project-id: project-id }
          {
            project-name: project-name,
            description: description,
            client: client,
            project-manager: project-manager,
            start-block: burn-block-height,
            estimated-end-block: (+ burn-block-height estimated-duration),
            actual-end-block: none,
            budget: budget,
            spent: u0,
            status: "active",
            created-at: burn-block-height
          }
        )
        (map-set milestone-counter { project-id: project-id } { count: u0 })
        (var-set total-projects (+ project-id u1))
        (ok project-id)
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (add-milestone
  (project-id uint)
  (milestone-name (string-ascii 100))
  (description (string-ascii 300))
  (scheduled-blocks-from-now uint)
  (deliverables (string-ascii 200))
)
  (let (
    (project (map-get? projects { project-id: project-id }))
    (counter (map-get? milestone-counter { project-id: project-id }))
  )
    (if (is-some project)
      (if (is-some counter)
        (let ((milestone-id (get count (unwrap-panic counter))))
          (if (or
            (is-eq tx-sender (get project-manager (unwrap-panic project)))
            (is-eq tx-sender (var-get contract-admin))
          )
            (begin
              (map-set milestones
                { project-id: project-id, milestone-id: milestone-id }
                {
                  milestone-name: milestone-name,
                  description: description,
                  scheduled-block: (+ burn-block-height scheduled-blocks-from-now),
                  completion-block: none,
                  status: "pending",
                  deliverables: deliverables
                }
              )
              (map-set milestone-counter
                { project-id: project-id }
                { count: (+ milestone-id u1) }
              )
              (ok milestone-id)
            )
            ERR-UNAUTHORIZED
          )
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (complete-milestone
  (project-id uint)
  (milestone-id uint)
)
  (let (
    (project (map-get? projects { project-id: project-id }))
    (milestone (map-get? milestones { project-id: project-id, milestone-id: milestone-id }))
  )
    (if (is-some project)
      (if (is-some milestone)
        (if (or
          (is-eq tx-sender (get project-manager (unwrap-panic project)))
          (is-eq tx-sender (var-get contract-admin))
        )
          (begin
            (map-set milestones
              { project-id: project-id, milestone-id: milestone-id }
              (merge (unwrap-panic milestone) {
                status: "completed",
                completion-block: (some burn-block-height)
              })
            )
            (ok true)
          )
          ERR-UNAUTHORIZED
        )
        ERR-MILESTONE-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-project-spending
  (project-id uint)
  (amount uint)
)
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (if (is-eq tx-sender (var-get contract-admin))
        (let ((proj (unwrap-panic project)))
          (if (<= (+ (get spent proj) amount) (get budget proj))
            (begin
              (map-set projects
                { project-id: project-id }
                (merge proj { spent: (+ (get spent proj) amount) })
              )
              (ok true)
            )
            ERR-INVALID-INPUT
          )
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (complete-project (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (let ((proj (unwrap-panic project)))
        (if (or
          (is-eq tx-sender (get project-manager proj))
          (is-eq tx-sender (var-get contract-admin))
        )
          (begin
            (map-set projects
              { project-id: project-id }
              (merge proj {
                status: "completed",
                actual-end-block: (some burn-block-height)
              })
            )
            (ok true)
          )
          ERR-UNAUTHORIZED
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (add-project-member
  (project-id uint)
  (member principal)
  (role (string-ascii 50))
)
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (if (or
        (is-eq tx-sender (get project-manager (unwrap-panic project)))
        (is-eq tx-sender (var-get contract-admin))
      )
        (begin
          (map-set project-members
            { project-id: project-id, member: member }
            { role: role }
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-project-member (project-id uint) (member principal))
  (map-get? project-members { project-id: project-id, member: member })
)

(define-public (update-contract-admin (new-admin principal))
  (if (is-eq tx-sender (var-get contract-admin))
    (begin
      (var-set contract-admin new-admin)
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)
