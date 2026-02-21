;; title: film_production_budget_tracking
;; version: 1.0.0
;; summary: Smart contract for Film Production Budget Tracking

;; Error constants
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-BUDGET-EXCEEDED (err u103))
(define-constant ERR-PROJECT-NOT-FOUND (err u104))
(define-constant ERR-INVALID-STATUS (err u105))

;; Data structures
(define-map projects
  { project-id: uint }
  {
    title: (string-ascii 256),
    director: principal,
    total-budget: uint,
    spent-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map budget-line-items
  { project-id: uint, item-id: uint }
  {
    category: (string-ascii 100),
    description: (string-ascii 256),
    allocated-amount: uint,
    spent-amount: uint,
    status: (string-ascii 20)
  }
)

(define-map expenses
  { project-id: uint, expense-id: uint }
  {
    line-item-id: uint,
    amount: uint,
    vendor: (string-ascii 256),
    recorded-at: uint,
    approved: bool
  }
)

(define-map project-members
  { project-id: uint, member: principal }
  { role: (string-ascii 50), permissions: uint }
)

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var next-expense-id uint u1)

;; Private helper: check if sender is authorized director
(define-private (is-authorized-director (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (is-eq tx-sender (get director (unwrap-panic project)))
      false
    )
  )
)

;; Private helper: get total allocated amount for a project
(define-private (get-project-allocated-amount (project-id uint))
  u0
)

;; Create a new film production project
(define-public (create-project (title (string-ascii 256)) (total-budget uint))
  (let ((project-id (var-get next-project-id)))
    (if (> total-budget u0)
      (begin
        (map-set projects
          { project-id: project-id }
          {
            title: title,
            director: tx-sender,
            total-budget: total-budget,
            spent-amount: u0,
            status: "active",
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set project-members
          { project-id: project-id, member: tx-sender }
          { role: "director", permissions: u7 }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
      ERR-INVALID-AMOUNT
    )
  )
)

;; Add a budget line item to a project
(define-public (add-budget-line-item (project-id uint) (category (string-ascii 100)) (description (string-ascii 256)) (allocated-amount uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (if (is-authorized-director project-id)
        (let ((current-allocated (get-project-allocated-amount project-id)))
          (if (<= (+ current-allocated allocated-amount) (get total-budget (unwrap! project ERR-PROJECT-NOT-FOUND)))
            (let ((item-id (var-get next-expense-id)))
              (map-set budget-line-items
                { project-id: project-id, item-id: item-id }
                {
                  category: category,
                  description: description,
                  allocated-amount: allocated-amount,
                  spent-amount: u0,
                  status: "pending"
                }
              )
              (var-set next-expense-id (+ item-id u1))
              (ok item-id)
            )
            ERR-BUDGET-EXCEEDED
          )
        )
        ERR-UNAUTHORIZED
      )
      ERR-PROJECT-NOT-FOUND
    )
  )
)

;; Record an expense against a line item
(define-public (record-expense (project-id uint) (line-item-id uint) (amount uint) (vendor (string-ascii 256)))
  (let (
    (project (map-get? projects { project-id: project-id }))
    (line-item (map-get? budget-line-items { project-id: project-id, item-id: line-item-id }))
  )
    (if (and (is-some project) (is-some line-item))
      (if (is-authorized-director project-id)
        (let (
          (current-project (unwrap! project ERR-PROJECT-NOT-FOUND))
          (current-line (unwrap! line-item ERR-NOT-FOUND))
          (new-line-spent (+ (get spent-amount current-line) amount))
          (new-project-spent (+ (get spent-amount current-project) amount))
        )
          (if (and (<= new-line-spent (get allocated-amount current-line)) (<= new-project-spent (get total-budget current-project)))
            (begin
              (map-set budget-line-items
                { project-id: project-id, item-id: line-item-id }
                (merge current-line { spent-amount: new-line-spent })
              )
              (map-set projects
                { project-id: project-id }
                (merge current-project { spent-amount: new-project-spent, updated-at: burn-block-height })
              )
              (let ((expense-id (var-get next-expense-id)))
                (map-set expenses
                  { project-id: project-id, expense-id: expense-id }
                  {
                    line-item-id: line-item-id,
                    amount: amount,
                    vendor: vendor,
                    recorded-at: burn-block-height,
                    approved: false
                  }
                )
                (var-set next-expense-id (+ expense-id u1))
                (ok expense-id)
              )
            )
            ERR-BUDGET-EXCEEDED
          )
        )
        ERR-UNAUTHORIZED
      )
      ERR-PROJECT-NOT-FOUND
    )
  )
)

;; Approve an expense
(define-public (approve-expense (project-id uint) (expense-id uint))
  (let ((expense (map-get? expenses { project-id: project-id, expense-id: expense-id })))
    (if (is-some expense)
      (if (is-authorized-director project-id)
        (begin
          (map-set expenses
            { project-id: project-id, expense-id: expense-id }
            (merge (unwrap! expense ERR-NOT-FOUND) { approved: true })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

;; Add a team member to the project
(define-public (add-project-member (project-id uint) (member principal) (role (string-ascii 50)))
  (if (is-authorized-director project-id)
    (begin
      (map-set project-members
        { project-id: project-id, member: member }
        { role: role, permissions: u3 }
      )
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

;; Query project details
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

;; Query budget line item
(define-read-only (get-line-item (project-id uint) (item-id uint))
  (map-get? budget-line-items { project-id: project-id, item-id: item-id })
)

;; Query remaining budget for a project
(define-read-only (get-remaining-budget (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (let ((p (unwrap-panic project)))
        (ok (- (get total-budget p) (get spent-amount p)))
      )
      ERR-PROJECT-NOT-FOUND
    )
  )
)

;; Query expense details
(define-read-only (get-expense (project-id uint) (expense-id uint))
  (map-get? expenses { project-id: project-id, expense-id: expense-id })
)

;; Query project member details
(define-read-only (get-project-member (project-id uint) (member principal))
  (map-get? project-members { project-id: project-id, member: member })
)
