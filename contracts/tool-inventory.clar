;; Community Tool Library - Tool Inventory Management Contract
;; Manages tool registration, catalog, owner profiles, and maintenance tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u700))
(define-constant ERR-TOOL-NOT-FOUND (err u701))
(define-constant ERR-INVALID-PARAMETERS (err u702))
(define-constant ERR-ALREADY-EXISTS (err u703))
(define-constant ERR-OWNER-NOT-FOUND (err u704))
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Data Variables
(define-data-var next-tool-id uint u1)
(define-data-var total-tools uint u0)
(define-data-var active-tools uint u0)
(define-data-var total-owners uint u0)

;; Data Maps
(define-map tool-catalog uint {
  tool-id: uint,
  owner: principal,
  name: (string-utf8 100),
  category: (string-ascii 40), ;; "garden", "construction", "automotive", "event", "recreation"
  subcategory: (string-ascii 40), ;; "power-tools", "hand-tools", "measuring", etc.
  brand: (string-utf8 50),
  model: (string-utf8 50),
  description: (string-utf8 300),
  condition: (string-ascii 20), ;; "excellent", "good", "fair", "needs-repair"
  estimated-value: uint, ;; In USD cents
  purchase-date: (optional uint),
  photo-url: (optional (string-utf8 200)),
  manual-url: (optional (string-utf8 200)),
  safety-notes: (optional (string-utf8 200)),
  required-deposit: uint, ;; Security deposit in USD cents
  max-loan-days: uint,
  available-for-loan: bool,
  total-loans: uint,
  total-loan-days: uint,
  current-borrower: (optional principal),
  last-maintenance: (optional uint),
  next-maintenance-due: (optional uint),
  creation-date: uint,
  is-active: bool
})

(define-map tool-owners principal {
  name: (string-utf8 100),
  contact-info: (string-utf8 200),
  address: (string-utf8 300),
  tools-owned: uint,
  tools-loaned: uint,
  total-loan-days: uint,
  owner-rating: uint, ;; 1-5 scale
  reliability-score: uint, ;; 0-100 scale
  response-time-hours: uint, ;; Average response time
  community-points: uint,
  join-date: uint,
  is-verified: bool,
  is-active: bool
})

(define-map maintenance-history { tool-id: uint, maintenance-id: uint } {
  maintenance-type: (string-ascii 30), ;; "routine", "repair", "inspection", "cleaning"
  performed-by: principal,
  maintenance-date: uint,
  description: (string-utf8 300),
  cost: (optional uint),
  parts-replaced: (optional (string-utf8 200)),
  condition-before: (string-ascii 20),
  condition-after: (string-ascii 20),
  next-maintenance: (optional uint),
  photos: (optional (string-utf8 200))
})

(define-map tool-categories (string-ascii 40) {
  category-name: (string-utf8 100),
  description: (string-utf8 300),
  typical-deposit-range: { min: uint, max: uint },
  typical-loan-days: uint,
  safety-requirements: (string-utf8 400),
  maintenance-frequency: uint ;; Days between maintenance
})

;; Private Functions
(define-private (calculate-owner-score (owner principal))
  (match (map-get? tool-owners owner)
    owner-profile
    (let (
      (reliability (get reliability-score owner-profile))
      (rating (* (get owner-rating owner-profile) u20)) ;; Convert 1-5 to 0-100 scale
      (response-score (if (<= (get response-time-hours owner-profile) u2) u100 u50))
    )
      (/ (+ reliability rating response-score) u3)
    )
    u0
  )
)

;; Public Functions

;; Register as a tool owner
(define-public (register-owner (name (string-utf8 100))
                              (contact-info (string-utf8 200))
                              (address (string-utf8 300)))
  (let (
    (owner tx-sender)
  )
    (asserts! (is-none (map-get? tool-owners owner)) ERR-ALREADY-EXISTS)
    
    (map-set tool-owners owner {
      name: name,
      contact-info: contact-info,
      address: address,
      tools-owned: u0,
      tools-loaned: u0,
      total-loan-days: u0,
      owner-rating: u3, ;; Start with neutral rating
      reliability-score: u75, ;; Start with good score
      response-time-hours: u24, ;; 24-hour default
      community-points: u0,
      join-date: stacks-block-height,
      is-verified: false,
      is-active: true
    })
    
    (var-set total-owners (+ (var-get total-owners) u1))
    (ok true)
  )
)

;; Add a tool to the catalog
(define-public (add-tool (name (string-utf8 100))
                        (category (string-ascii 40))
                        (subcategory (string-ascii 40))
                        (brand (string-utf8 50))
                        (model (string-utf8 50))
                        (description (string-utf8 300))
                        (condition (string-ascii 20))
                        (estimated-value uint)
                        (purchase-date (optional uint))
                        (required-deposit uint)
                        (max-loan-days uint))
  (let (
    (tool-id (var-get next-tool-id))
    (owner tx-sender)
  )
    (asserts! (is-some (map-get? tool-owners owner)) ERR-OWNER-NOT-FOUND)
    (asserts! (> max-loan-days u0) ERR-INVALID-PARAMETERS)
    (asserts! (> estimated-value u0) ERR-INVALID-PARAMETERS)
    
    (map-set tool-catalog tool-id {
      tool-id: tool-id,
      owner: owner,
      name: name,
      category: category,
      subcategory: subcategory,
      brand: brand,
      model: model,
      description: description,
      condition: condition,
      estimated-value: estimated-value,
      purchase-date: purchase-date,
      photo-url: none,
      manual-url: none,
      safety-notes: none,
      required-deposit: required-deposit,
      max-loan-days: max-loan-days,
      available-for-loan: true,
      total-loans: u0,
      total-loan-days: u0,
      current-borrower: none,
      last-maintenance: none,
      next-maintenance-due: none,
      creation-date: stacks-block-height,
      is-active: true
    })
    
    ;; Update owner's tool count
    (match (map-get? tool-owners owner)
      owner-profile
      (map-set tool-owners owner (merge owner-profile {
        tools-owned: (+ (get tools-owned owner-profile) u1)
      }))
      true
    )
    
    ;; Update global counters
    (var-set next-tool-id (+ tool-id u1))
    (var-set total-tools (+ (var-get total-tools) u1))
    (var-set active-tools (+ (var-get active-tools) u1))
    
    (ok tool-id)
  )
)

;; Record maintenance activity
(define-public (record-maintenance (tool-id uint)
                                  (maintenance-type (string-ascii 30))
                                  (description (string-utf8 300))
                                  (cost (optional uint))
                                  (condition-before (string-ascii 20))
                                  (condition-after (string-ascii 20)))
  (let (
    (maintainer tx-sender)
    (tool (unwrap! (map-get? tool-catalog tool-id) ERR-TOOL-NOT-FOUND))
    (maintenance-id (+ (get total-loans tool) u1000)) ;; Unique maintenance ID
  )
    (asserts! (is-eq maintainer (get owner tool)) ERR-NOT-AUTHORIZED)
    
    ;; Record maintenance
    (map-set maintenance-history { tool-id: tool-id, maintenance-id: maintenance-id } {
      maintenance-type: maintenance-type,
      performed-by: maintainer,
      maintenance-date: stacks-block-height,
      description: description,
      cost: cost,
      parts-replaced: none,
      condition-before: condition-before,
      condition-after: condition-after,
      next-maintenance: (some (+ stacks-block-height u4320)), ;; ~30 days
      photos: none
    })
    
    ;; Update tool condition and maintenance dates
    (map-set tool-catalog tool-id (merge tool {
      condition: condition-after,
      last-maintenance: (some stacks-block-height),
      next-maintenance-due: (some (+ stacks-block-height u4320))
    }))
    
    (ok maintenance-id)
  )
)

;; Update tool availability
(define-public (set-tool-availability (tool-id uint) (available bool))
  (let (
    (tool (unwrap! (map-get? tool-catalog tool-id) ERR-TOOL-NOT-FOUND))
    (owner tx-sender)
  )
    (asserts! (is-eq owner (get owner tool)) ERR-NOT-AUTHORIZED)
    
    (map-set tool-catalog tool-id (merge tool {
      available-for-loan: available
    }))
    
    (ok true)
  )
)

;; Add tool category definition
(define-public (add-category (category (string-ascii 40))
                            (category-name (string-utf8 100))
                            (description (string-utf8 300))
                            (deposit-range { min: uint, max: uint })
                            (typical-loan-days uint)
                            (safety-requirements (string-utf8 400))
                            (maintenance-frequency uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set tool-categories category {
      category-name: category-name,
      description: description,
      typical-deposit-range: deposit-range,
      typical-loan-days: typical-loan-days,
      safety-requirements: safety-requirements,
      maintenance-frequency: maintenance-frequency
    })
    
    (ok true)
  )
)

;; Rate a tool owner
(define-public (rate-owner (owner principal) (rating uint))
  (let (
    (rater tx-sender)
    (owner-profile (unwrap! (map-get? tool-owners owner) ERR-OWNER-NOT-FOUND))
  )
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    
    ;; Update owner rating (simple average - in practice would be more sophisticated)
    (map-set tool-owners owner (merge owner-profile {
      owner-rating: rating,
      reliability-score: (calculate-owner-score owner)
    }))
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-tool (tool-id uint))
  (map-get? tool-catalog tool-id)
)

(define-read-only (get-owner-profile (owner principal))
  (map-get? tool-owners owner)
)

(define-read-only (get-maintenance-record (tool-id uint) (maintenance-id uint))
  (map-get? maintenance-history { tool-id: tool-id, maintenance-id: maintenance-id })
)

(define-read-only (get-category-info (category (string-ascii 40)))
  (map-get? tool-categories category)
)

(define-read-only (get-library-stats)
  {
    total-tools: (var-get total-tools),
    active-tools: (var-get active-tools),
    total-owners: (var-get total-owners),
    next-tool-id: (var-get next-tool-id)
  }
)
