;; title: greenhouse_gas_offset_registry
;; version: 1.0.0
;; summary: Smart contract for Greenhouse Gas Offset Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

;; Data structures
(define-map offset-projects
  { project-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    tons-offset: uint,
    verification-status: (string-ascii 20),
    created-at: uint,
    last-updated: uint
  }
)

(define-map offset-credits
  { credit-id: uint }
  {
    project-id: uint,
    holder: principal,
    tons: uint,
    retired: bool,
    issued-at: uint
  }
)

(define-map user-balances
  { user: principal }
  { total-credits: uint }
)

;; State variables
(define-data-var next-project-id uint u1)
(define-data-var next-credit-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Register a new offset project
(define-public (register-project (name (string-ascii 100)) (tons uint))
  (let ((project-id (var-get next-project-id)))
    (if (is-eq (len name) u0)
      (err ERR-INVALID-AMOUNT)
      (begin
        (map-set offset-projects
          { project-id: project-id }
          {
            owner: tx-sender,
            name: name,
            tons-offset: tons,
            verification-status: "pending",
            created-at: burn-block-height,
            last-updated: burn-block-height
          }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
    )
  )
)

;; Issue offset credits for a verified project
(define-public (issue-credits (project-id uint) (holder principal) (tons uint))
  (let ((project (map-get? offset-projects { project-id: project-id })))
    (if (is-none project)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (if (is-eq tons u0)
          (err ERR-INVALID-AMOUNT)
          (let ((credit-id (var-get next-credit-id)))
            (map-set offset-credits
              { credit-id: credit-id }
              {
                project-id: project-id,
                holder: holder,
                tons: tons,
                retired: false,
                issued-at: burn-block-height
              }
            )
            (map-set user-balances
              { user: holder }
              { total-credits: (+ (get-user-balance holder) tons) }
            )
            (var-set next-credit-id (+ credit-id u1))
            (ok credit-id)
          )
        )
      )
    )
  )
)

;; Retire offset credits
(define-public (retire-credits (credit-id uint))
  (let ((credit (map-get? offset-credits { credit-id: credit-id })))
    (if (is-none credit)
      (err ERR-NOT-FOUND)
      (let ((credit-data (unwrap! credit (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get holder credit-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set offset-credits
              { credit-id: credit-id }
              (merge credit-data { retired: true })
            )
            (map-set user-balances
              { user: tx-sender }
              { total-credits: (- (get-user-balance tx-sender) (get tons credit-data)) }
            )
            (ok true)
          )
        )
      )
    )
  )
)

;; Update project verification status
(define-public (update-verification-status (project-id uint) (status (string-ascii 20)))
  (let ((project (map-get? offset-projects { project-id: project-id })))
    (if (is-none project)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set offset-projects
            { project-id: project-id }
            (merge (unwrap! project (err ERR-NOT-FOUND)) { verification-status: status, last-updated: burn-block-height })
          )
          (ok true)
        )
      )
    )
  )
)

;; Query project details
(define-read-only (get-project (project-id uint))
  (map-get? offset-projects { project-id: project-id })
)

;; Query credit details
(define-read-only (get-credit (credit-id uint))
  (map-get? offset-credits { credit-id: credit-id })
)

;; Query user balance
(define-read-only (get-user-balance (user principal))
  (default-to u0 (get total-credits (map-get? user-balances { user: user })))
)
