;; Seed Registry Contract
;; Manages seed cataloging, genetic information, and provenance tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_SEED_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_NOT_OWNER (err u403))
(define-constant ERR_INVALID_SEASON (err u405))
(define-constant ERR_SEED_UNAVAILABLE (err u406))

;; Seed status constants
(define-constant STATUS_AVAILABLE u1)
(define-constant STATUS_RESERVED u2)
(define-constant STATUS_EXCHANGED u3)
(define-constant STATUS_EXPIRED u4)

;; Season constants
(define-constant SEASON_SPRING u1)
(define-constant SEASON_SUMMER u2)
(define-constant SEASON_FALL u3)
(define-constant SEASON_WINTER u4)

;; Data Variables
(define-data-var next-seed-id uint u1)
(define-data-var next-variety-id uint u1)

;; Data Maps
(define-map seed-varieties
  { variety-id: uint }
  {
    common-name: (string-utf8 100),
    scientific-name: (string-utf8 150),
    family: (string-ascii 50),
    origin-region: (string-utf8 100),
    characteristics: (string-utf8 500),
    growing-conditions: (string-utf8 300),
    maturity-days: uint,
    plant-type: (string-ascii 30),
    is-heritage: bool,
    conservation-status: (string-ascii 20),
    created-by: principal,
    created-at: uint
  }
)

(define-map seed-entries
  { seed-id: uint }
  {
    variety-id: uint,
    owner: principal,
    quantity: uint,
    unit: (string-ascii 10),
    harvest-year: uint,
    harvest-location: (string-utf8 100),
    germination-rate: uint,
    viability-test-date: uint,
    storage-method: (string-ascii 50),
    planting-season: uint,
    harvest-season: uint,
    quality-score: uint,
    price: uint,
    status: uint,
    notes: (string-utf8 300),
    created-at: uint,
    last-updated: uint
  }
)

(define-map seed-genetics
  { variety-id: uint }
  {
    genetic-markers: (list 20 (string-ascii 50)),
    traits: (list 30 (string-ascii 40)),
    disease-resistance: (list 15 (string-ascii 40)),
    yield-characteristics: (string-utf8 200),
    adaptability: (string-utf8 200),
    breeding-notes: (string-utf8 400)
  }
)

(define-map seed-provenance
  { seed-id: uint }
  {
    parent-seeds: (list 10 uint),
    generation: uint,
    breeding-history: (string-utf8 400),
    certification-info: (string-utf8 200),
    organic-certified: bool,
    gmo-free: bool,
    verification-date: uint,
    verifier: (optional principal)
  }
)

(define-map user-seed-collection
  { owner: principal }
  {
    seed-ids: (list 200 uint),
    total-varieties: uint,
    heritage-varieties: uint,
    exchanges-completed: uint,
    reputation-score: uint
  }
)

(define-map seasonal-availability
  { variety-id: uint, season: uint }
  {
    available-seeds: (list 50 uint),
    total-quantity: uint,
    average-quality: uint,
    last-updated: uint
  }
)

;; Private Functions
(define-private (is-valid-season (season uint))
  (or (is-eq season SEASON_SPRING)
      (is-eq season SEASON_SUMMER)
      (is-eq season SEASON_FALL)
      (is-eq season SEASON_WINTER))
)

(define-private (is-valid-quality-score (score uint))
  (and (>= score u1) (<= score u10))
)

(define-private (is-valid-germination-rate (rate uint))
  (<= rate u100)
)

(define-private (add-seed-to-collection (owner principal) (seed-id uint) (is-heritage bool))
  (let 
    (
      (current-collection (default-to 
        { seed-ids: (list), total-varieties: u0, heritage-varieties: u0, exchanges-completed: u0, reputation-score: u100 }
        (map-get? user-seed-collection { owner: owner })
      ))
      (new-heritage-count (if is-heritage (+ (get heritage-varieties current-collection) u1) (get heritage-varieties current-collection)))
    )
    (map-set user-seed-collection { owner: owner }
      (merge current-collection
        {
          seed-ids: (unwrap! (as-max-len? (append (get seed-ids current-collection) seed-id) u200) (err u999)),
          total-varieties: (+ (get total-varieties current-collection) u1),
          heritage-varieties: new-heritage-count
        }
      )
    )
    (ok true)
  )
)

(define-private (update-seasonal-availability (variety-id uint) (season uint) (seed-id uint) (quantity uint) (quality uint))
  (let 
    (
      (current-availability (default-to 
        { available-seeds: (list), total-quantity: u0, average-quality: u0, last-updated: u0 }
        (map-get? seasonal-availability { variety-id: variety-id, season: season })
      ))
      (new-total (+ (get total-quantity current-availability) quantity))
      (current-avg (get average-quality current-availability))
      (current-count (len (get available-seeds current-availability)))
      (new-avg (if (is-eq current-count u0) 
                  quality 
                  (/ (+ (* current-avg current-count) quality) (+ current-count u1))))
    )
    (map-set seasonal-availability { variety-id: variety-id, season: season }
      {
        available-seeds: (unwrap! (as-max-len? (append (get available-seeds current-availability) seed-id) u50) (err u999)),
        total-quantity: new-total,
        average-quality: new-avg,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Public Functions

;; Register new seed variety
(define-public (register-seed-variety
  (common-name (string-utf8 100))
  (scientific-name (string-utf8 150))
  (family (string-ascii 50))
  (origin-region (string-utf8 100))
  (characteristics (string-utf8 500))
  (growing-conditions (string-utf8 300))
  (maturity-days uint)
  (plant-type (string-ascii 30))
  (is-heritage bool)
  (conservation-status (string-ascii 20))
)
  (let 
    (
      (variety-id (var-get next-variety-id))
    )
    (asserts! (> (len common-name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len scientific-name) u0) ERR_INVALID_INPUT)
    (asserts! (> maturity-days u0) ERR_INVALID_INPUT)
    
    (map-set seed-varieties { variety-id: variety-id }
      {
        common-name: common-name,
        scientific-name: scientific-name,
        family: family,
        origin-region: origin-region,
        characteristics: characteristics,
        growing-conditions: growing-conditions,
        maturity-days: maturity-days,
        plant-type: plant-type,
        is-heritage: is-heritage,
        conservation-status: conservation-status,
        created-by: tx-sender,
        created-at: block-height
      }
    )
    
    (var-set next-variety-id (+ variety-id u1))
    (ok variety-id)
  )
)

;; Add genetic information to variety
(define-public (add-genetic-info
  (variety-id uint)
  (genetic-markers (list 20 (string-ascii 50)))
  (traits (list 30 (string-ascii 40)))
  (disease-resistance (list 15 (string-ascii 40)))
  (yield-characteristics (string-utf8 200))
  (adaptability (string-utf8 200))
  (breeding-notes (string-utf8 400))
)
  (let 
    (
      (variety-data (unwrap! (map-get? seed-varieties { variety-id: variety-id }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get created-by variety-data)) ERR_NOT_AUTHORIZED)
    
    (map-set seed-genetics { variety-id: variety-id }
      {
        genetic-markers: genetic-markers,
        traits: traits,
        disease-resistance: disease-resistance,
        yield-characteristics: yield-characteristics,
        adaptability: adaptability,
        breeding-notes: breeding-notes
      }
    )
    (ok true)
  )
)

;; Register seed entry
(define-public (register-seed-entry
  (variety-id uint)
  (quantity uint)
  (unit (string-ascii 10))
  (harvest-year uint)
  (harvest-location (string-utf8 100))
  (germination-rate uint)
  (viability-test-date uint)
  (storage-method (string-ascii 50))
  (planting-season uint)
  (harvest-season uint)
  (quality-score uint)
  (price uint)
  (notes (string-utf8 300))
)
  (let 
    (
      (seed-id (var-get next-seed-id))
      (variety-data (unwrap! (map-get? seed-varieties { variety-id: variety-id }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (> quantity u0) ERR_INVALID_INPUT)
    (asserts! (is-valid-germination-rate germination-rate) ERR_INVALID_INPUT)
    (asserts! (is-valid-season planting-season) ERR_INVALID_SEASON)
    (asserts! (is-valid-season harvest-season) ERR_INVALID_SEASON)
    (asserts! (is-valid-quality-score quality-score) ERR_INVALID_INPUT)
    
    (map-set seed-entries { seed-id: seed-id }
      {
        variety-id: variety-id,
        owner: tx-sender,
        quantity: quantity,
        unit: unit,
        harvest-year: harvest-year,
        harvest-location: harvest-location,
        germination-rate: germination-rate,
        viability-test-date: viability-test-date,
        storage-method: storage-method,
        planting-season: planting-season,
        harvest-season: harvest-season,
        quality-score: quality-score,
        price: price,
        status: STATUS_AVAILABLE,
        notes: notes,
        created-at: block-height,
        last-updated: block-height
      }
    )
    
    ;; Add to user's collection
    (try! (add-seed-to-collection tx-sender seed-id (get is-heritage variety-data)))
    
    ;; Update seasonal availability
    (try! (update-seasonal-availability variety-id planting-season seed-id quantity quality-score))
    
    (var-set next-seed-id (+ seed-id u1))
    (ok seed-id)
  )
)

;; Add provenance information
(define-public (add-seed-provenance
  (seed-id uint)
  (parent-seeds (list 10 uint))
  (generation uint)
  (breeding-history (string-utf8 400))
  (certification-info (string-utf8 200))
  (organic-certified bool)
  (gmo-free bool)
  (verifier (optional principal))
)
  (let 
    (
      (seed-data (unwrap! (map-get? seed-entries { seed-id: seed-id }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner seed-data)) ERR_NOT_OWNER)
    
    (map-set seed-provenance { seed-id: seed-id }
      {
        parent-seeds: parent-seeds,
        generation: generation,
        breeding-history: breeding-history,
        certification-info: certification-info,
        organic-certified: organic-certified,
        gmo-free: gmo-free,
        verification-date: block-height,
        verifier: verifier
      }
    )
    (ok true)
  )
)

;; Update seed status
(define-public (update-seed-status (seed-id uint) (new-status uint))
  (let 
    (
      (seed-data (unwrap! (map-get? seed-entries { seed-id: seed-id }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner seed-data)) ERR_NOT_OWNER)
    (asserts! (or (is-eq new-status STATUS_AVAILABLE)
                  (is-eq new-status STATUS_RESERVED)
                  (is-eq new-status STATUS_EXCHANGED)
                  (is-eq new-status STATUS_EXPIRED)) ERR_INVALID_INPUT)
    
    (map-set seed-entries { seed-id: seed-id }
      (merge seed-data
        {
          status: new-status,
          last-updated: block-height
        }
      )
    )
    (ok true)
  )
)

;; Update germination test results
(define-public (update-germination-test (seed-id uint) (new-rate uint) (test-date uint))
  (let 
    (
      (seed-data (unwrap! (map-get? seed-entries { seed-id: seed-id }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner seed-data)) ERR_NOT_OWNER)
    (asserts! (is-valid-germination-rate new-rate) ERR_INVALID_INPUT)
    
    (map-set seed-entries { seed-id: seed-id }
      (merge seed-data
        {
          germination-rate: new-rate,
          viability-test-date: test-date,
          last-updated: block-height
        }
      )
    )
    (ok true)
  )
)

;; Transfer seed ownership
(define-public (transfer-seed (seed-id uint) (new-owner principal))
  (let 
    (
      (seed-data (unwrap! (map-get? seed-entries { seed-id: seed-id }) ERR_SEED_NOT_FOUND))
      (variety-data (unwrap! (map-get? seed-varieties { variety-id: (get variety-id seed-data) }) ERR_SEED_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner seed-data)) ERR_NOT_OWNER)
    (asserts! (is-eq (get status seed-data) STATUS_AVAILABLE) ERR_SEED_UNAVAILABLE)
    
    (map-set seed-entries { seed-id: seed-id }
      (merge seed-data
        {
          owner: new-owner,
          status: STATUS_EXCHANGED,
          last-updated: block-height
        }
      )
    )
    
    ;; Add to new owner's collection
    (try! (add-seed-to-collection new-owner seed-id (get is-heritage variety-data)))
    
    (ok true)
  )
)

;; Read-only Functions

;; Get seed variety info
(define-read-only (get-seed-variety (variety-id uint))
  (map-get? seed-varieties { variety-id: variety-id })
)

;; Get seed entry info
(define-read-only (get-seed-entry (seed-id uint))
  (map-get? seed-entries { seed-id: seed-id })
)

;; Get genetic information
(define-read-only (get-genetic-info (variety-id uint))
  (map-get? seed-genetics { variety-id: variety-id })
)

;; Get provenance information
(define-read-only (get-seed-provenance (seed-id uint))
  (map-get? seed-provenance { seed-id: seed-id })
)

;; Get user's seed collection
(define-read-only (get-user-collection (owner principal))
  (map-get? user-seed-collection { owner: owner })
)

;; Get seasonal availability
(define-read-only (get-seasonal-availability (variety-id uint) (season uint))
  (map-get? seasonal-availability { variety-id: variety-id, season: season })
)

;; Get next seed ID
(define-read-only (get-next-seed-id)
  (var-get next-seed-id)
)

;; Get next variety ID
(define-read-only (get-next-variety-id)
  (var-get next-variety-id)
)

;; Check if seed is available for exchange
(define-read-only (is-seed-available (seed-id uint))
  (match (map-get? seed-entries { seed-id: seed-id })
    seed-data (is-eq (get status seed-data) STATUS_AVAILABLE)
    false
  )
)

;; Get heritage varieties count
(define-read-only (get-heritage-count (owner principal))
  (match (map-get? user-seed-collection { owner: owner })
    collection (get heritage-varieties collection)
    u0
  )
)

