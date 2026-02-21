;; title: quarry_blasting_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Quarry Blasting Permit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PERMIT u400)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-DUPLICATE u409)

(define-data-var permit-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map permits
  { permit-id: uint }
  {
    quarry-name: (string-ascii 100),
    operator: principal,
    blast-site: (string-ascii 100),
    max-blast-weight: uint,
    expiration-block: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map permit-approvals
  { permit-id: uint }
  {
    approved-by: principal,
    approval-date: uint,
    is-approved: bool
  }
)

(define-map operator-permits
  { operator: principal }
  { permit-ids: (list 100 uint) }
)

(define-public (request-blasting-permit (quarry-name (string-ascii 100)) (blast-site (string-ascii 100)) (max-weight uint) (duration-blocks uint))
  (let ((new-permit-id (+ (var-get permit-counter) u1)))
    (if (> max-weight u0)
      (begin
        (map-set permits
          { permit-id: new-permit-id }
          {
            quarry-name: quarry-name,
            operator: tx-sender,
            blast-site: blast-site,
            max-blast-weight: max-weight,
            expiration-block: (+ burn-block-height duration-blocks),
            status: "pending",
            created-at: burn-block-height
          }
        )
        (var-set permit-counter new-permit-id)
        (ok new-permit-id)
      )
      (err ERR-INVALID-PERMIT)
    )
  )
)

(define-public (approve-permit (permit-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? permits { permit-id: permit-id })
      permit-data
        (begin
          (map-set permit-approvals
            { permit-id: permit-id }
            {
              approved-by: tx-sender,
              approval-date: burn-block-height,
              is-approved: true
            }
          )
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { status: "approved" })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (revoke-permit (permit-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? permits { permit-id: permit-id })
      permit-data
        (begin
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { status: "revoked" })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (report-blast (permit-id uint) (blast-weight uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (if (is-eq (get operator permit-data) tx-sender)
        (if (<= blast-weight (get max-blast-weight permit-data))
          (if (< burn-block-height (get expiration-block permit-data))
            (ok true)
            (err ERR-EXPIRED)
          )
          (err ERR-INVALID-PERMIT)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-permit-approval (permit-id uint))
  (map-get? permit-approvals { permit-id: permit-id })
)

(define-read-only (is-permit-valid (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (and
        (is-eq (get status permit-data) "approved")
        (< burn-block-height (get expiration-block permit-data))
      )
    false
  )
)
