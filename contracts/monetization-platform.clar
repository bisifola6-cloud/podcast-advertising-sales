;; Podcast Advertising Monetization Platform

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))

(define-data-var podcast-counter uint u0)
(define-data-var campaign-counter uint u0)

(define-map podcasts
  { podcast-id: uint }
  {
    creator: principal,
    podcast-name: (string-ascii 100),
    category: (string-ascii 50),
    monthly-listeners: uint,
    average-cpm: uint,
    available-slots: uint
  }
)

(define-map advertisers
  { advertiser: principal }
  {
    company-name: (string-ascii 100),
    budget: uint,
    active-campaigns: uint
  }
)

(define-map campaigns
  { campaign-id: uint }
  {
    podcast-id: uint,
    advertiser: principal,
    campaign-name: (string-ascii 100),
    budget-allocated: uint,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20)
  }
)

(define-map performance-tracking
  { campaign-id: uint }
  {
    impressions: uint,
    clicks: uint,
    conversions: uint,
    revenue-earned: uint,
    last-updated: uint
  }
)

(define-map payment-processing
  { campaign-id: uint }
  {
    amount-due: uint,
    amount-paid: uint,
    payment-status: (string-ascii 20),
    payment-date: uint
  }
)

(define-public (register-podcast
  (podcast-name (string-ascii 100))
  (category (string-ascii 50))
  (monthly-listeners uint)
  (average-cpm uint)
  (available-slots uint))
  (let
    (
      (podcast-id (+ (var-get podcast-counter) u1))
    )
    (map-set podcasts
      { podcast-id: podcast-id }
      {
        creator: tx-sender,
        podcast-name: podcast-name,
        category: category,
        monthly-listeners: monthly-listeners,
        average-cpm: average-cpm,
        available-slots: available-slots
      }
    )
    
    (var-set podcast-counter podcast-id)
    (ok podcast-id)
  )
)

(define-public (register-advertiser
  (company-name (string-ascii 100))
  (budget uint))
  (begin
    (map-set advertisers
      { advertiser: tx-sender }
      {
        company-name: company-name,
        budget: budget,
        active-campaigns: u0
      }
    )
    (ok true)
  )
)

(define-public (create-campaign
  (podcast-id uint)
  (campaign-name (string-ascii 100))
  (budget-allocated uint)
  (start-date uint)
  (end-date uint))
  (let
    (
      (campaign-id (+ (var-get campaign-counter) u1))
      (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
      (advertiser-data (unwrap! (map-get? advertisers { advertiser: tx-sender }) err-not-found))
    )
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        podcast-id: podcast-id,
        advertiser: tx-sender,
        campaign-name: campaign-name,
        budget-allocated: budget-allocated,
        start-date: start-date,
        end-date: end-date,
        status: "active"
      }
    )
    
    (map-set performance-tracking
      { campaign-id: campaign-id }
      {
        impressions: u0,
        clicks: u0,
        conversions: u0,
        revenue-earned: u0,
        last-updated: burn-block-height
      }
    )
    
    (map-set payment-processing
      { campaign-id: campaign-id }
      {
        amount-due: budget-allocated,
        amount-paid: u0,
        payment-status: "pending",
        payment-date: u0
      }
    )
    
    (map-set advertisers
      { advertiser: tx-sender }
      (merge advertiser-data { active-campaigns: (+ (get active-campaigns advertiser-data) u1) })
    )
    
    (var-set campaign-counter campaign-id)
    (ok campaign-id)
  )
)

(define-public (update-campaign-performance
  (campaign-id uint)
  (impressions uint)
  (clicks uint)
  (conversions uint)
  (revenue uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (podcast (unwrap! (map-get? podcasts { podcast-id: (get podcast-id campaign) }) err-not-found))
      (current-performance (unwrap! (map-get? performance-tracking { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get creator podcast))) err-unauthorized)
    
    (ok (map-set performance-tracking
      { campaign-id: campaign-id }
      {
        impressions: (+ (get impressions current-performance) impressions),
        clicks: (+ (get clicks current-performance) clicks),
        conversions: (+ (get conversions current-performance) conversions),
        revenue-earned: (+ (get revenue-earned current-performance) revenue),
        last-updated: burn-block-height
      }
    ))
  )
)

(define-public (process-payment (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (payment-info (unwrap! (map-get? payment-processing { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get advertiser campaign))) err-unauthorized)
    
    (ok (map-set payment-processing
      { campaign-id: campaign-id }
      (merge payment-info {
        amount-paid: (+ (get amount-paid payment-info) amount),
        payment-status: (if (>= (+ (get amount-paid payment-info) amount) (get amount-due payment-info)) "completed" "partial"),
        payment-date: burn-block-height
      })
    ))
  )
)

(define-public (update-campaign-status (campaign-id uint) (new-status (string-ascii 20)))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (podcast (unwrap! (map-get? podcasts { podcast-id: (get podcast-id campaign) }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get creator podcast)) (is-eq tx-sender (get advertiser campaign))) err-unauthorized)
    
    (ok (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { status: new-status })
    ))
  )
)

(define-read-only (get-podcast (podcast-id uint))
  (ok (map-get? podcasts { podcast-id: podcast-id }))
)

(define-read-only (get-advertiser (advertiser principal))
  (ok (map-get? advertisers { advertiser: advertiser }))
)

(define-read-only (get-campaign (campaign-id uint))
  (ok (map-get? campaigns { campaign-id: campaign-id }))
)

(define-read-only (get-campaign-performance (campaign-id uint))
  (ok (map-get? performance-tracking { campaign-id: campaign-id }))
)

(define-read-only (get-payment-info (campaign-id uint))
  (ok (map-get? payment-processing { campaign-id: campaign-id }))
)

(define-read-only (get-podcast-count)
  (ok (var-get podcast-counter))
)

