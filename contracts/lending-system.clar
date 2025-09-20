;; Community Tool Library - Lending & Borrowing System Contract
;; Manages borrowing requests, lending workflows, usage tracking, and community credits

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u800))
(define-constant ERR-LOAN-NOT-FOUND (err u801))
(define-constant ERR-TOOL-NOT-AVAILABLE (err u802))
(define-constant ERR-INVALID-PARAMETERS (err u803))
(define-constant ERR-LOAN-ACTIVE (err u804))
(define-constant ERR-ALREADY-BORROWED (err u805))
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Data Variables
(define-data-var next-loan-id uint u1)
(define-data-var total-loans uint u0)
(define-data-var active-loans uint u0)
(define-data-var completed-loans uint u0)

;; Data Maps
(define-map loan-requests uint {
  loan-id: uint,
  tool-id: uint,
  borrower: principal,
  owner: principal,
  request-date: uint,
  requested-start: uint,
  requested-duration: uint, ;; days
  pickup-location: (string-utf8 200),
  return-location: (string-utf8 200),
  purpose: (string-utf8 300),
  experience-level: (string-ascii 20), ;; "beginner", "intermediate", "expert"
  status: (string-ascii 20), ;; "pending", "approved", "rejected", "active", "completed", "overdue"
  owner-response: (optional (string-utf8 200)),
  security-deposit: uint,
  approved-date: (optional uint),
  actual-start: (optional uint),
  actual-end: (optional uint),
  actual-duration: (optional uint)
})

(define-map borrower-profiles principal {
  name: (string-utf8 100),
  contact-info: (string-utf8 200),
  address: (string-utf8 300),
  total-borrowed: uint,
  total-borrow-days: uint,
  current-loans: uint,
  completed-loans: uint,
  overdue-count: uint,
  borrower-rating: uint, ;; 1-5 scale
  reliability-score: uint, ;; 0-100 scale
  community-credits: uint,
  security-deposit-held: uint,
  join-date: uint,
  is-verified: bool,
  is-active: bool
})

(define-map loan-activity uint {
  loan-id: uint,
  pickup-confirmed: bool,
  pickup-date: (optional uint),
  pickup-condition: (optional (string-ascii 20)),
  pickup-photos: (optional (string-utf8 200)),
  return-confirmed: bool,
  return-date: (optional uint),
  return-condition: (optional (string-ascii 20)),
  return-photos: (optional (string-utf8 200)),
  damage-reported: bool,
  damage-description: (optional (string-utf8 300)),
  damage-cost: (optional uint),
  owner-satisfaction: (optional uint),
  borrower-satisfaction: (optional uint),
  would-lend-again: (optional bool)
})

(define-map community-credits principal {
  total-earned: uint,
  total-spent: uint,
  current-balance: uint,
  earning-history: (list 20 uint), ;; Recent earnings
  spending-history: (list 20 uint), ;; Recent spending
  bonus-multiplier: uint ;; 100 = 1.0x, 150 = 1.5x
})

;; Private Functions
(define-private (calculate-borrower-score (borrower principal))
  (match (map-get? borrower-profiles borrower)
    profile
    (let (
      (reliability (get reliability-score profile))
      (rating (* (get borrower-rating profile) u20))
      (overdue-penalty (* (get overdue-count profile) u10))
    )
      (if (>= reliability overdue-penalty)
        (/ (+ reliability rating) u2)
        u25 ;; Minimum score for borrowers with issues
      )
    )
    u0
  )
)

(define-private (award-credits (user principal) (base-credits uint))
  (match (map-get? community-credits user)
    credits
    (let (
      (multiplier (get bonus-multiplier credits))
      (earned-credits (/ (* base-credits multiplier) u100))
    )
      (map-set community-credits user (merge credits {
        total-earned: (+ (get total-earned credits) earned-credits),
        current-balance: (+ (get current-balance credits) earned-credits)
      }))
    )
    ;; Initialize if first time
    (map-set community-credits user {
      total-earned: base-credits,
      total-spent: u0,
      current-balance: base-credits,
      earning-history: (list base-credits),
      spending-history: (list),
      bonus-multiplier: u100
    })
  )
)

;; Public Functions

;; Register as a borrower
(define-public (register-borrower (name (string-utf8 100))
                                 (contact-info (string-utf8 200))
                                 (address (string-utf8 300)))
  (let (
    (borrower tx-sender)
  )
    (asserts! (is-none (map-get? borrower-profiles borrower)) ERR-ALREADY-BORROWED)
    
    (map-set borrower-profiles borrower {
      name: name,
      contact-info: contact-info,
      address: address,
      total-borrowed: u0,
      total-borrow-days: u0,
      current-loans: u0,
      completed-loans: u0,
      overdue-count: u0,
      borrower-rating: u3,
      reliability-score: u75,
      community-credits: u0,
      security-deposit-held: u0,
      join-date: stacks-block-height,
      is-verified: false,
      is-active: true
    })
    
    ;; Award welcome credits
    (award-credits borrower u50)
    
    (ok true)
  )
)

;; Request to borrow a tool
(define-public (request-loan (tool-id uint)
                            (requested-start uint)
                            (requested-duration uint)
                            (pickup-location (string-utf8 200))
                            (return-location (string-utf8 200))
                            (purpose (string-utf8 300))
                            (experience-level (string-ascii 20)))
  (let (
    (loan-id (var-get next-loan-id))
    (borrower tx-sender)
  )
    (asserts! (> requested-duration u0) ERR-INVALID-PARAMETERS)
    (asserts! (<= requested-duration u30) ERR-INVALID-PARAMETERS) ;; Max 30 days
    (asserts! (is-some (map-get? borrower-profiles borrower)) ERR-NOT-AUTHORIZED)
    
    ;; Note: In a real implementation, we'd verify tool availability from tool-inventory contract
    ;; For now, we'll use placeholder owner
    (map-set loan-requests loan-id {
      loan-id: loan-id,
      tool-id: tool-id,
      borrower: borrower,
      owner: CONTRACT-OWNER, ;; Placeholder - would get from tool-inventory
      request-date: stacks-block-height,
      requested-start: requested-start,
      requested-duration: requested-duration,
      pickup-location: pickup-location,
      return-location: return-location,
      purpose: purpose,
      experience-level: experience-level,
      status: "pending",
      owner-response: none,
      security-deposit: u0, ;; Would calculate based on tool value
      approved-date: none,
      actual-start: none,
      actual-end: none,
      actual-duration: none
    })
    
    ;; Initialize loan activity tracking
    (map-set loan-activity loan-id {
      loan-id: loan-id,
      pickup-confirmed: false,
      pickup-date: none,
      pickup-condition: none,
      pickup-photos: none,
      return-confirmed: false,
      return-date: none,
      return-condition: none,
      return-photos: none,
      damage-reported: false,
      damage-description: none,
      damage-cost: none,
      owner-satisfaction: none,
      borrower-satisfaction: none,
      would-lend-again: none
    })
    
    ;; Update counters
    (var-set next-loan-id (+ loan-id u1))
    (var-set total-loans (+ (var-get total-loans) u1))
    
    (ok loan-id)
  )
)

;; Approve or reject a loan request (by tool owner)
(define-public (respond-to-request (loan-id uint) (approved bool) (response-message (string-utf8 200)))
  (let (
    (responder tx-sender)
    (request (unwrap! (map-get? loan-requests loan-id) ERR-LOAN-NOT-FOUND))
  )
    (asserts! (is-eq responder (get owner request)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "pending") ERR-INVALID-PARAMETERS)
    
    (map-set loan-requests loan-id (merge request {
      status: (if approved "approved" "rejected"),
      owner-response: (some response-message),
      approved-date: (if approved (some stacks-block-height) none)
    }))
    
    (if approved
      (begin
        (var-set active-loans (+ (var-get active-loans) u1))
        (ok true)
      )
      (ok true)
    )
  )
)

;; Confirm tool pickup
(define-public (confirm-pickup (loan-id uint) (condition (string-ascii 20)))
  (let (
    (confirmer tx-sender)
    (request (unwrap! (map-get? loan-requests loan-id) ERR-LOAN-NOT-FOUND))
    (activity (unwrap! (map-get? loan-activity loan-id) ERR-LOAN-NOT-FOUND))
  )
    (asserts! (or (is-eq confirmer (get borrower request))
                  (is-eq confirmer (get owner request))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "approved") ERR-INVALID-PARAMETERS)
    
    ;; Update loan status
    (map-set loan-requests loan-id (merge request {
      status: "active",
      actual-start: (some stacks-block-height)
    }))
    
    ;; Update activity tracking
    (map-set loan-activity loan-id (merge activity {
      pickup-confirmed: true,
      pickup-date: (some stacks-block-height),
      pickup-condition: (some condition)
    }))
    
    (ok true)
  )
)

;; Confirm tool return
(define-public (confirm-return (loan-id uint) (condition (string-ascii 20)) (damage-reported bool))
  (let (
    (confirmer tx-sender)
    (request (unwrap! (map-get? loan-requests loan-id) ERR-LOAN-NOT-FOUND))
    (activity (unwrap! (map-get? loan-activity loan-id) ERR-LOAN-NOT-FOUND))
  )
    (asserts! (or (is-eq confirmer (get borrower request))
                  (is-eq confirmer (get owner request))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "active") ERR-INVALID-PARAMETERS)
    
    ;; Update loan status
    (map-set loan-requests loan-id (merge request {
      status: "completed",
      actual-end: (some stacks-block-height),
      actual-duration: (some (match (get actual-start request)
                               some-start (- stacks-block-height some-start)
                               u0))
    }))
    
    ;; Update activity tracking
    (map-set loan-activity loan-id (merge activity {
      return-confirmed: true,
      return-date: (some stacks-block-height),
      return-condition: (some condition),
      damage-reported: damage-reported
    }))
    
    ;; Update counters
    (var-set active-loans (- (var-get active-loans) u1))
    (var-set completed-loans (+ (var-get completed-loans) u1))
    
    ;; Award credits for successful return
    (if (not damage-reported)
      (begin
        (award-credits (get borrower request) u10) ;; Bonus for good care
        (ok true)
      )
      (ok true)
    )
  )
)

;; Rate the loan experience
(define-public (rate-loan-experience (loan-id uint) (rating uint) (is-owner-rating bool))
  (let (
    (rater tx-sender)
    (request (unwrap! (map-get? loan-requests loan-id) ERR-LOAN-NOT-FOUND))
    (activity (unwrap! (map-get? loan-activity loan-id) ERR-LOAN-NOT-FOUND))
  )
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (is-eq (get status request) "completed") ERR-INVALID-PARAMETERS)
    (asserts! (or (and is-owner-rating (is-eq rater (get owner request)))
                  (and (not is-owner-rating) (is-eq rater (get borrower request)))) ERR-NOT-AUTHORIZED)
    
    ;; Update activity with rating
    (if is-owner-rating
      (map-set loan-activity loan-id (merge activity {
        owner-satisfaction: (some rating)
      }))
      (map-set loan-activity loan-id (merge activity {
        borrower-satisfaction: (some rating)
      }))
    )
    
    ;; Award extra credits for high ratings
    (if (and (>= rating u4) is-owner-rating)
      (begin
        (award-credits (get borrower request) u5)
        (ok true)
      )
      (ok true)
    )
  )
)

;; Read-only functions
(define-read-only (get-loan-request (loan-id uint))
  (map-get? loan-requests loan-id)
)

(define-read-only (get-borrower-profile (borrower principal))
  (map-get? borrower-profiles borrower)
)

(define-read-only (get-loan-activity (loan-id uint))
  (map-get? loan-activity loan-id)
)

(define-read-only (get-community-credits (user principal))
  (map-get? community-credits user)
)

(define-read-only (get-lending-stats)
  {
    total-loans: (var-get total-loans),
    active-loans: (var-get active-loans),
    completed-loans: (var-get completed-loans),
    completion-rate: (if (> (var-get total-loans) u0)
                      (/ (* (var-get completed-loans) u100) (var-get total-loans))
                      u0)
  }
)
