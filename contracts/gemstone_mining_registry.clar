;; title: gemstone_mining_registry
;; version: 1.0.0
;; summary: Smart contract for Gemstone Mining Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-mine-id uint u1)
(define-data-var total-gemstones uint u0)

(define-map mining-sites
  { mine-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    gemstone-type: (string-ascii 50),
    depth-meters: uint,
    active: bool,
    created-at: uint,
    production-tons: uint
  }
)

(define-map gemstone-batches
  { batch-id: uint }
  {
    mine-id: uint,
    quantity: uint,
    purity-percent: uint,
    extraction-date: uint,
    certified: bool,
    certifier: principal
  }
)

(define-map miner-permits
  { miner: principal }
  {
    permit-level: uint,
    issued-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-public (register-mining-site (location (string-ascii 100)) (gemstone-type (string-ascii 50)) (depth uint))
  (let ((mine-id (var-get next-mine-id)))
    (if (and (> depth u0) (< depth u10000))
      (begin
        (map-set mining-sites
          { mine-id: mine-id }
          {
            owner: tx-sender,
            location: location,
            gemstone-type: gemstone-type,
            depth-meters: depth,
            active: true,
            created-at: burn-block-height,
            production-tons: u0
          }
        )
        (var-set next-mine-id (+ mine-id u1))
        (ok mine-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (record-extraction (mine-id uint) (quantity uint) (purity uint))
  (let ((batch-id (+ mine-id (var-get total-gemstones))))
    (match (map-get? mining-sites { mine-id: mine-id })
      site (if (is-eq (get owner site) tx-sender)
        (begin
          (map-set gemstone-batches
            { batch-id: batch-id }
            {
              mine-id: mine-id,
              quantity: quantity,
              purity-percent: purity,
              extraction-date: burn-block-height,
              certified: false,
              certifier: tx-sender
            }
          )
          (var-set total-gemstones (+ (var-get total-gemstones) u1))
          (ok batch-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (issue-miner-permit (miner principal) (permit-level uint) (validity-blocks uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set miner-permits
        { miner: miner }
        {
          permit-level: permit-level,
          issued-at: burn-block-height,
          expires-at: (+ burn-block-height validity-blocks),
          active: true
        }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (certify-batch (batch-id uint))
  (match (map-get? gemstone-batches { batch-id: batch-id })
    batch (if (>= (get purity-percent batch) u90)
      (ok (map-set gemstone-batches
        { batch-id: batch-id }
        (merge batch { certified: true, certifier: tx-sender })
      ))
      (err ERR-INVALID-INPUT)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-mining-site (mine-id uint))
  (match (map-get? mining-sites { mine-id: mine-id })
    site (if (is-eq (get owner site) tx-sender)
      (ok (map-set mining-sites
        { mine-id: mine-id }
        (merge site { active: false })
      ))
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-mining-site (mine-id uint))
  (map-get? mining-sites { mine-id: mine-id })
)

(define-read-only (get-batch-details (batch-id uint))
  (map-get? gemstone-batches { batch-id: batch-id })
)

(define-read-only (get-miner-permit (miner principal))
  (map-get? miner-permits { miner: miner })
)
