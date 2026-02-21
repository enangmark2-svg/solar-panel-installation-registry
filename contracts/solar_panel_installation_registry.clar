;; title: solar_panel_installation_registry
;; version: 1.0.0
;; summary: Smart contract for Solar Panel Installation Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSTALLATION-NOT-PENDING (err u422))

(define-data-var next-installation-id uint u1)
(define-data-var total-installations uint u0)
(define-data-var registry-active bool true)

(define-map installations
  { installation-id: uint }
  {
    property-owner: principal,
    installer-address: principal,
    panel-count: uint,
    capacity-watts: uint,
    installation-date: uint,
    status: (string-ascii 20),
    location-hash: (buff 32),
    certification-hash: (buff 32),
    created-at: uint
  }
)

(define-map installer-registry
  { installer-id: principal }
  {
    business-name: (string-ascii 100),
    license-number: (string-ascii 50),
    total-installations: uint,
    active: bool,
    registered-at: uint
  }
)

(define-map installation-approvals
  { installation-id: uint }
  {
    approved-by: principal,
    approval-date: uint,
    inspector-notes: (string-ascii 500)
  }
)

(define-map installer-reputation
  { installer-id: principal }
  {
    total-completed: uint,
    total-rated: uint,
    average-rating: uint,
    last-updated: uint
  }
)

(define-public (register-installer (business-name (string-ascii 100)) (license-number (string-ascii 50)))
  (let ((installer tx-sender))
    (if (is-none (map-get? installer-registry { installer-id: installer }))
      (begin
        (map-set installer-registry
          { installer-id: installer }
          {
            business-name: business-name,
            license-number: license-number,
            total-installations: u0,
            active: true,
            registered-at: burn-block-height
          }
        )
        (ok { installer: installer, registered-at: burn-block-height })
      )
      ERR-ALREADY-EXISTS
    )
  )
)

(define-public (create-installation
  (property-owner principal)
  (panel-count uint)
  (capacity-watts uint)
  (location-hash (buff 32))
  (certification-hash (buff 32))
)
  (let (
    (installer tx-sender)
    (installation-id (var-get next-installation-id))
  )
    (if (is-some (map-get? installer-registry { installer-id: installer }))
      (begin
        (map-set installations
          { installation-id: installation-id }
          {
            property-owner: property-owner,
            installer-address: installer,
            panel-count: panel-count,
            capacity-watts: capacity-watts,
            installation-date: burn-block-height,
            status: "pending",
            location-hash: location-hash,
            certification-hash: certification-hash,
            created-at: burn-block-height
          }
        )
        (var-set next-installation-id (+ installation-id u1))
        (var-set total-installations (+ (var-get total-installations) u1))
        (ok { installation-id: installation-id, status: "pending" })
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (approve-installation (installation-id uint) (inspector-notes (string-ascii 500)))
  (let ((inspector tx-sender))
    (if (is-eq inspector CONTRACT-OWNER)
      (let ((installation (map-get? installations { installation-id: installation-id })))
        (if (is-some installation)
          (begin
            (map-set installation-approvals
              { installation-id: installation-id }
              {
                approved-by: inspector,
                approval-date: burn-block-height,
                inspector-notes: inspector-notes
              }
            )
            (map-set installations
              { installation-id: installation-id }
              (merge (unwrap-panic installation) { status: "approved" })
            )
            (ok { installation-id: installation-id, status: "approved" })
          )
          ERR-NOT-FOUND
        )
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (complete-installation (installation-id uint))
  (let ((installation (map-get? installations { installation-id: installation-id })))
    (if (is-some installation)
      (let ((inst (unwrap-panic installation)))
        (if (and (is-eq (get status inst) "approved") (is-eq tx-sender (get installer-address inst)))
          (begin
            (map-set installations
              { installation-id: installation-id }
              (merge inst { status: "completed" })
            )
            (let ((installer-rep (default-to
              { total-completed: u0, total-rated: u0, average-rating: u0, last-updated: burn-block-height }
              (map-get? installer-reputation { installer-id: tx-sender })
            )))
              (map-set installer-reputation
                { installer-id: tx-sender }
                (merge installer-rep { total-completed: (+ (get total-completed installer-rep) u1), last-updated: burn-block-height })
              )
            )
            (ok { installation-id: installation-id, status: "completed" })
          )
          ERR-INSTALLATION-NOT-PENDING
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-installer-rating (installer-id principal) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (let ((rep (default-to
      { total-completed: u0, total-rated: u0, average-rating: u0, last-updated: burn-block-height }
      (map-get? installer-reputation { installer-id: installer-id })
    )))
      (let ((new-total (+ (get total-rated rep) u1)))
        (let ((new-avg (/ (+ (* (get average-rating rep) (get total-rated rep)) rating) new-total)))
          (begin
            (map-set installer-reputation
              { installer-id: installer-id }
              {
                total-completed: (get total-completed rep),
                total-rated: new-total,
                average-rating: new-avg,
                last-updated: burn-block-height
              }
            )
            (ok { installer-id: installer-id, new-rating: new-avg })
          )
        )
      )
    )
    ERR-INVALID-INPUT
  )
)

(define-read-only (get-installation (installation-id uint))
  (map-get? installations { installation-id: installation-id })
)

(define-read-only (get-installer-info (installer-id principal))
  (map-get? installer-registry { installer-id: installer-id })
)

(define-read-only (get-installer-reputation (installer-id principal))
  (map-get? installer-reputation { installer-id: installer-id })
)

(define-read-only (get-installation-approval (installation-id uint))
  (map-get? installation-approvals { installation-id: installation-id })
)

(define-read-only (get-total-installations)
  (ok (var-get total-installations))
)

(define-read-only (is-registry-active)
  (ok (var-get registry-active))
)
