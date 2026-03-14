;; title: building_material_supplier_registry
;; version: 1.0.0
;; summary: Smart contract for Building Material Supplier Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-supplier-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 100),
    contact: (string-ascii 100),
    materials: (string-ascii 500),
    certified: bool,
    registration-height: uint,
    active: bool
  }
)

(define-map supplier-by-name
  { name: (string-ascii 100) }
  { supplier-id: uint }
)

(define-map certifications
  { supplier-id: uint }
  {
    iso-certified: bool,
    quality-rating: uint,
    verified-height: uint
  }
)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-supplier-id-by-name (name (string-ascii 100)))
  (map-get? supplier-by-name { name: name })
)

(define-read-only (get-certification (supplier-id uint))
  (map-get? certifications { supplier-id: supplier-id })
)

(define-public (register-supplier
  (name (string-ascii 100))
  (contact (string-ascii 100))
  (materials (string-ascii 500))
)
  (let ((supplier-id (var-get next-supplier-id)))
    (asserts! (> (len name) u0) (err ERR-INVALID-INPUT))
    (asserts! (is-none (map-get? supplier-by-name { name: name })) (err ERR-ALREADY-EXISTS))
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        name: name,
        contact: contact,
        materials: materials,
        certified: false,
        registration-height: burn-block-height,
        active: true
      }
    )
    (map-set supplier-by-name { name: name } { supplier-id: supplier-id })
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

(define-public (certify-supplier (supplier-id uint) (iso-certified bool) (quality-rating uint))
  (let ((supplier (map-get? suppliers { supplier-id: supplier-id })))
    (asserts! (is-some supplier) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (<= quality-rating u100) (err ERR-INVALID-INPUT))
    (map-set certifications
      { supplier-id: supplier-id }
      {
        iso-certified: iso-certified,
        quality-rating: quality-rating,
        verified-height: burn-block-height
      }
    )
    (match supplier
      supplier-data (map-set suppliers
        { supplier-id: supplier-id }
        (merge supplier-data { certified: true })
      )
      false
    )
    (ok true)
  )
)

(define-public (deactivate-supplier (supplier-id uint))
  (let ((supplier (map-get? suppliers { supplier-id: supplier-id })))
    (asserts! (is-some supplier) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (match supplier
      supplier-data (map-set suppliers
        { supplier-id: supplier-id }
        (merge supplier-data { active: false })
      )
      false
    )
    (ok true)
  )
)

(define-public (update-supplier-contact (supplier-id uint) (new-contact (string-ascii 100)))
  (let ((supplier (map-get? suppliers { supplier-id: supplier-id })))
    (asserts! (is-some supplier) (err ERR-NOT-FOUND))
    (match supplier
      supplier-data (map-set suppliers
        { supplier-id: supplier-id }
        (merge supplier-data { contact: new-contact })
      )
      false
    )
    (ok true)
  )
)
