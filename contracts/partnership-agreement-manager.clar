
;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))

;; Data Variables
(define-data-var entity-counter uint u0)
(define-data-var agreement-counter uint u0)
(define-data-var allocation-counter uint u0)
(define-data-var admin principal tx-sender)

;; Data Maps
(define-map Entities
  {entity-id: uint}
  {
    owner: principal,
    name: (string-ascii 128),
    entity-type: (string-ascii 64),
    formed-at: uint
  }
)

(define-map PartnershipAgreements
  {agreement-id: uint}
  {
    entity-a: uint,
    entity-b: uint,
    capital-commitment-a: uint,
    capital-commitment-b: uint,
    profit-split-a: uint,
    profit-split-b: uint,
    created-at: uint
  }
)

(define-map CapitalAllocations
  {allocation-id: uint}
  {
    agreement-id: uint,
    capital-call: uint,
    contribution-a: uint,
    contribution-b: uint,
    allocation-date: uint
  }
)

(define-map TaxPlans
  {plan-id: uint}
  {
    agreement-id: uint,
    depreciation-method: (string-ascii 64),
    loss-allocation: (string-ascii 64),
    compliance-notes: (string-ascii 256)
  }
)

;; Public Functions

(define-public (form-entity (name (string-ascii 128)) (etype (string-ascii 64)))
  (let
    (
      (eid (var-get entity-counter))
    )
    (map-set Entities {entity-id: eid}
      {
        owner: tx-sender,
        name: name,
        entity-type: etype,
        formed-at: u0
      })
    (var-set entity-counter (+ eid u1))
    (ok eid)
  )
)

(define-public (create-agreement (entity-a uint) (entity-b uint) (commit-a uint) (commit-b uint) (split-a uint) (split-b uint))
  (let
    (
      (aid (var-get agreement-counter))
      (ea (map-get? Entities {entity-id: entity-a}))
      (eb (map-get? Entities {entity-id: entity-b}))
    )
    (asserts! (is-some ea) ERR-NOT-FOUND)
    (asserts! (is-some eb) ERR-NOT-FOUND)
    (asserts! (is-eq (+ split-a split-b) u100) ERR-INVALID)
    (map-set PartnershipAgreements {agreement-id: aid}
      {
        entity-a: entity-a,
        entity-b: entity-b,
        capital-commitment-a: commit-a,
        capital-commitment-b: commit-b,
        profit-split-a: split-a,
        profit-split-b: split-b,
        created-at: u0
      })
    (var-set agreement-counter (+ aid u1))
    (ok aid)
  )
)

(define-public (record-capital-allocation (agreement-id uint) (capital-call uint) (contrib-a uint) (contrib-b uint))
  (let
    (
      (alloc-id (var-get allocation-counter))
      (agreement (map-get? PartnershipAgreements {agreement-id: agreement-id}))
    )
    (asserts! (is-some agreement) ERR-NOT-FOUND)
    (asserts! (is-eq (+ contrib-a contrib-b) capital-call) ERR-INVALID)
    (map-set CapitalAllocations {allocation-id: alloc-id}
      {
        agreement-id: agreement-id,
        capital-call: capital-call,
        contribution-a: contrib-a,
        contribution-b: contrib-b,
        allocation-date: u0
      })
    (var-set allocation-counter (+ alloc-id u1))
    (ok alloc-id)
  )
)

(define-public (set-tax-plan (agreement-id uint) (depr (string-ascii 64)) (loss (string-ascii 64)) (notes (string-ascii 256)))
  (map-set TaxPlans {plan-id: agreement-id}
    {
      agreement-id: agreement-id,
      depreciation-method: depr,
      loss-allocation: loss,
      compliance-notes: notes
    })
  (ok true)
)

;; Read-Only Functions

(define-read-only (get-entity (entity-id uint))
  (map-get? Entities {entity-id: entity-id})
)

(define-read-only (get-agreement (agreement-id uint))
  (map-get? PartnershipAgreements {agreement-id: agreement-id})
)

(define-read-only (get-allocation (allocation-id uint))
  (map-get? CapitalAllocations {allocation-id: allocation-id})
)

(define-read-only (get-tax-plan (plan-id uint))
  (map-get? TaxPlans {plan-id: plan-id})
)

