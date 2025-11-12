;; Group Buy Smart Contract
;; Allows users to pool funds together to purchase items at a discounted rate

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_CAMPAIGN_NOT_FOUND (err u102))
(define-constant ERR_CAMPAIGN_ENDED (err u103))
(define-constant ERR_CAMPAIGN_ACTIVE (err u104))
(define-constant ERR_GOAL_NOT_REACHED (err u105))
(define-constant ERR_ALREADY_CLAIMED (err u106))
(define-constant ERR_NO_CONTRIBUTION (err u107))
(define-constant ERR_GOAL_REACHED (err u108))
(define-constant ERR_INVALID_PARAMS (err u109))
(define-constant ERR_INVALID_STRING (err u110))

;; Data Variables
(define-data-var campaign-nonce uint u0)

;; Data Maps
(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    goal-amount: uint,
    current-amount: uint,
    price-per-unit: uint,
    min-participants: uint,
    current-participants: uint,
    deadline: uint,
    is-active: bool,
    goal-reached: bool,
    funds-claimed: bool
  }
)

(define-map contributions
  { campaign-id: uint, contributor: principal }
  { amount: uint, units: uint, claimed: bool }
)

(define-map participant-list
  { campaign-id: uint, participant: principal }
  { is-participant: bool }
)

;; Read-only functions
(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-contribution (campaign-id uint) (contributor principal))
  (map-get? contributions { campaign-id: campaign-id, contributor: contributor })
)

(define-read-only (get-campaign-nonce)
  (ok (var-get campaign-nonce))
)

(define-read-only (is-participant (campaign-id uint) (participant principal))
  (default-to false 
    (get is-participant 
      (map-get? participant-list { campaign-id: campaign-id, participant: participant })
    )
  )
)

(define-read-only (calculate-units (amount uint) (price-per-unit uint))
  (ok (/ amount price-per-unit))
)

;; Private functions
(define-private (is-campaign-expired (deadline uint))
  (>= stacks-block-height deadline)
)

(define-private (is-valid-string (str (string-ascii 100)))
  (> (len str) u0)
)

(define-private (is-valid-description (str (string-ascii 500)))
  (> (len str) u0)
)

;; Public functions
(define-public (create-campaign 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (goal-amount uint)
    (price-per-unit uint)
    (min-participants uint)
    (duration uint)
  )
  (let
    (
      (campaign-id (+ (var-get campaign-nonce) u1))
      (deadline (+ stacks-block-height duration))
    )
    ;; Validate string inputs
    (asserts! (is-valid-string title) ERR_INVALID_STRING)
    (asserts! (is-valid-description description) ERR_INVALID_STRING)
    
    ;; Validate numeric inputs
    (asserts! (> goal-amount u0) ERR_INVALID_PARAMS)
    (asserts! (> price-per-unit u0) ERR_INVALID_PARAMS)
    (asserts! (> min-participants u0) ERR_INVALID_PARAMS)
    (asserts! (> duration u0) ERR_INVALID_PARAMS)
    
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        goal-amount: goal-amount,
        current-amount: u0,
        price-per-unit: price-per-unit,
        min-participants: min-participants,
        current-participants: u0,
        deadline: deadline,
        is-active: true,
        goal-reached: false,
        funds-claimed: false
      }
    )
    
    (var-set campaign-nonce campaign-id)
    (ok campaign-id)
  )
)

(define-public (contribute (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (existing-contribution (get-contribution campaign-id tx-sender))
      (previous-amount (default-to u0 (get amount existing-contribution)))
      (units (/ amount (get price-per-unit campaign)))
      (new-total (+ (get current-amount campaign) amount))
      (is-new-participant (is-none existing-contribution))
      (new-participant-count 
        (if is-new-participant 
          (+ (get current-participants campaign) u1)
          (get current-participants campaign)
        )
      )
    )
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (not (is-campaign-expired (get deadline campaign))) ERR_CAMPAIGN_ENDED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= amount (get price-per-unit campaign)) ERR_INVALID_AMOUNT)
    (asserts! (not (get goal-reached campaign)) ERR_GOAL_REACHED)
    
    ;; Transfer STX from contributor to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update contribution
    (map-set contributions
      { campaign-id: campaign-id, contributor: tx-sender }
      { 
        amount: (+ previous-amount amount), 
        units: (+ (default-to u0 (get units existing-contribution)) units),
        claimed: false 
      }
    )
    
    ;; Mark as participant if new
    (if is-new-participant
      (map-set participant-list
        { campaign-id: campaign-id, participant: tx-sender }
        { is-participant: true }
      )
      true
    )
    
    ;; Update campaign
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign {
        current-amount: new-total,
        current-participants: new-participant-count,
        goal-reached: (>= new-total (get goal-amount campaign))
      })
    )
    
    (ok true)
  )
)

(define-public (finalize-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) ERR_CAMPAIGN_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_UNAUTHORIZED)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! 
      (or 
        (is-campaign-expired (get deadline campaign))
        (get goal-reached campaign)
      ) 
      ERR_CAMPAIGN_ACTIVE
    )
    
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (claim-funds (campaign-id uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (amount (get current-amount campaign))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_UNAUTHORIZED)
    (asserts! (not (get is-active campaign)) ERR_CAMPAIGN_ACTIVE)
    (asserts! (get goal-reached campaign) ERR_GOAL_NOT_REACHED)
    (asserts! 
      (>= (get current-participants campaign) (get min-participants campaign)) 
      ERR_GOAL_NOT_REACHED
    )
    (asserts! (not (get funds-claimed campaign)) ERR_ALREADY_CLAIMED)
    
    ;; Transfer funds to creator
    (try! (as-contract (stx-transfer? amount tx-sender (get creator campaign))))
    
    ;; Mark funds as claimed
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { funds-claimed: true })
    )
    
    (ok amount)
  )
)

(define-public (refund (campaign-id uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (contribution (unwrap! (get-contribution campaign-id tx-sender) ERR_NO_CONTRIBUTION))
      (refund-amount (get amount contribution))
    )
    (asserts! (not (get is-active campaign)) ERR_CAMPAIGN_ACTIVE)
    (asserts! 
      (or
        (not (get goal-reached campaign))
        (< (get current-participants campaign) (get min-participants campaign))
      )
      ERR_GOAL_REACHED
    )
    (asserts! (not (get claimed contribution)) ERR_ALREADY_CLAIMED)
    (asserts! (> refund-amount u0) ERR_NO_CONTRIBUTION)
    
    ;; Transfer refund to contributor (tx-sender is the contributor)
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    ;; Mark contribution as claimed (refunded)
    (map-set contributions
      { campaign-id: campaign-id, contributor: tx-sender }
      (merge contribution { claimed: true })
    )
    
    (ok refund-amount)
  )
)

(define-public (cancel-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) ERR_CAMPAIGN_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_UNAUTHORIZED)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (not (get goal-reached campaign)) ERR_GOAL_REACHED)
    
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { is-active: false })
    )
    
    (ok true)
  )
)