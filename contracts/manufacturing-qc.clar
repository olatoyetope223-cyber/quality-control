;; Manufacturing Quality Control Contract
;; Project: Small Manufacturer Quality Control
;; Features:
;; - Batch tracking with status
;; - Defect recording, corrective actions, resolution
;; - Supplier registry with rating and active flag
;; - Role-based access: admin and operators

;; Error codes
(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-BATCH-EXISTS u101) ;; reserved
(define-constant ERR-BATCH-NOT-FOUND u102)
(define-constant ERR-DEFECT-NOT-FOUND u103)
(define-constant ERR-SUPPLIER-EXISTS u104)
(define-constant ERR-SUPPLIER-NOT-FOUND u105)
(define-constant ERR-INVALID-INPUT u106)
(define-constant ERR-NOT-INITIALIZED u107)
(define-constant ERR-ALREADY-INITIALIZED u108)

;; Access control
(define-data-var admin (optional principal) none)
(define-map operators principal bool)

;; Core data
(define-map batches uint
  {
    id: uint,
    product: (string-ascii 64),
    supplier: principal,
    quantity: uint,
    produced-at: uint,
    status: (string-ascii 32)
  }
)

(define-map defects {batch-id: uint, defect-id: uint}
  {
    batch-id: uint,
    defect-id: uint,
    description: (string-ascii 120),
    severity: uint, ;; 1-5
    recorded-by: principal,
    created-at: uint,
    corrective-action: (optional (string-ascii 160)),
    resolved: bool
  }
)

(define-map suppliers principal
  {
    name: (string-ascii 64),
    contact: (string-ascii 64),
    rating: uint, ;; 0-100
    active: bool
  }
)

(define-data-var next-batch-id uint u1)
(define-data-var next-defect-id uint u1)

;; Initialization: must be called once by intended admin
(define-public (initialize (new-admin principal))
  (begin
    (asserts! (is-none (var-get admin)) (err ERR-ALREADY-INITIALIZED))
    (var-set admin (some new-admin))
    (ok true)
  )
)

;; Read-only helpers
(define-read-only (get-admin)
  (ok (var-get admin))
)

(define-read-only (is-operator (who principal))
  (default-to false (map-get? operators who))
)

;; Internal guards
(define-private (only-admin)
  (begin
    (match (var-get admin)
      admin-p (begin (asserts! (is-eq tx-sender admin-p) (err ERR-UNAUTHORIZED)) (ok true))
      (err ERR-NOT-INITIALIZED)
    )
  )
)

(define-private (only-operator-or-admin)
  (begin
    (match (var-get admin)
      admin-p (begin (asserts! (or (is-eq tx-sender admin-p) (is-operator tx-sender)) (err ERR-UNAUTHORIZED)) (ok true))
      (err ERR-NOT-INITIALIZED)
    )
  )
)

;; Admin functions
(define-public (set-admin (new-admin principal))
  (begin
    (try! (only-admin))
    (var-set admin (some new-admin))
    (ok true)
  )
)

(define-public (add-operator (who principal))
  (begin
    (try! (only-admin))
    (map-set operators who true)
    (ok true)
  )
)

(define-public (remove-operator (who principal))
  (begin
    (try! (only-admin))
    (map-delete operators who)
    (ok true)
  )
)

;; Supplier management
(define-public (register-supplier (who principal) (name (string-ascii 64)) (contact (string-ascii 64)))
  (begin
    (try! (only-admin))
    (asserts! (is-none (map-get? suppliers who)) (err ERR-SUPPLIER-EXISTS))
    (map-set suppliers who {name: name, contact: contact, rating: u0, active: true})
    (ok true)
  )
)

(define-public (deactivate-supplier (who principal))
  (begin
    (try! (only-admin))
    (match (map-get? suppliers who)
      supplier-data
        (begin
          (map-set suppliers who {name: (get name supplier-data), contact: (get contact supplier-data), rating: (get rating supplier-data), active: false})
          (ok true)
        )
      (err ERR-SUPPLIER-NOT-FOUND)
    )
  )
)

(define-public (update-supplier-rating (who principal) (delta int))
  (begin
    (try! (only-admin))
    (match (map-get? suppliers who)
      supplier-data
        (let
          (
            (curr (to-int (get rating supplier-data)))
            (new (+ curr delta))
            (bounded (if (< new 0) 0 (if (> new 100) 100 new)))
          )
          (map-set suppliers who {name: (get name supplier-data), contact: (get contact supplier-data), rating: (to-uint bounded), active: (get active supplier-data)})
          (ok (to-uint bounded))
        )
      (err ERR-SUPPLIER-NOT-FOUND)
    )
  )
)

;; Batch operations
(define-public (create-batch (product (string-ascii 64)) (supplier principal) (quantity uint) (produced-at uint))
  (begin
    (try! (only-operator-or-admin))
    (asserts! (> quantity u0) (err ERR-INVALID-INPUT))
    (match (map-get? suppliers supplier)
      s (if (get active s)
              (let
                (
                  (id (var-get next-batch-id))
                )
                (map-set batches id {id: id, product: product, supplier: supplier, quantity: quantity, produced-at: produced-at, status: "created"})
                (var-set next-batch-id (+ id u1))
                (ok id)
              )
              (err ERR-SUPPLIER-NOT-FOUND)
        )
      (err ERR-SUPPLIER-NOT-FOUND)
    )
  )
)

(define-public (update-batch-status (id uint) (status (string-ascii 32)))
  (begin
    (try! (only-operator-or-admin))
    (match (map-get? batches id)
      batch-data
        (begin
          (map-set batches id {id: id, product: (get product batch-data), supplier: (get supplier batch-data), quantity: (get quantity batch-data), produced-at: (get produced-at batch-data), status: status})
          (ok true)
        )
      (err ERR-BATCH-NOT-FOUND)
    )
  )
)

;; Defect operations
(define-public (record-defect (batch-id uint) (description (string-ascii 120)) (severity uint))
  (begin
    (try! (only-operator-or-admin))
    (asserts! (and (>= severity u1) (<= severity u5)) (err ERR-INVALID-INPUT))
    (match (map-get? batches batch-id)
      b
        (let
          (
            (did (var-get next-defect-id))
          )
          (map-set defects {batch-id: batch-id, defect-id: did}
            {batch-id: batch-id, defect-id: did, description: description, severity: severity, recorded-by: tx-sender, created-at: stacks-block-height, corrective-action: none, resolved: false})
          (var-set next-defect-id (+ did u1))
          (ok did)
        )
      (err ERR-BATCH-NOT-FOUND)
    )
  )
)

(define-public (apply-corrective-action (batch-id uint) (defect-id uint) (action (string-ascii 160)))
  (begin
    (try! (only-operator-or-admin))
    (match (map-get? defects {batch-id: batch-id, defect-id: defect-id})
      d
        (begin
          (map-set defects {batch-id: batch-id, defect-id: defect-id}
            {batch-id: (get batch-id d), defect-id: (get defect-id d), description: (get description d), severity: (get severity d), recorded-by: (get recorded-by d), created-at: (get created-at d), corrective-action: (some action), resolved: (get resolved d)})
          (ok true)
        )
      (err ERR-DEFECT-NOT-FOUND)
    )
  )
)

(define-public (resolve-defect (batch-id uint) (defect-id uint))
  (begin
    (try! (only-operator-or-admin))
    (match (map-get? defects {batch-id: batch-id, defect-id: defect-id})
      d
        (begin
          (map-set defects {batch-id: batch-id, defect-id: defect-id}
            {batch-id: (get batch-id d), defect-id: (get defect-id d), description: (get description d), severity: (get severity d), recorded-by: (get recorded-by d), created-at: (get created-at d), corrective-action: (get corrective-action d), resolved: true})
          (ok true)
        )
      (err ERR-DEFECT-NOT-FOUND)
    )
  )
)

;; Read-only views
(define-read-only (get-batch (id uint))
  (match (map-get? batches id)
    b (ok b)
    (err ERR-BATCH-NOT-FOUND)
  )
)

(define-read-only (get-defect (batch-id uint) (defect-id uint))
  (match (map-get? defects {batch-id: batch-id, defect-id: defect-id})
    d (ok d)
    (err ERR-DEFECT-NOT-FOUND)
  )
)

(define-read-only (get-supplier (who principal))
  (match (map-get? suppliers who)
    s (ok s)
    (err ERR-SUPPLIER-NOT-FOUND)
  )
)
