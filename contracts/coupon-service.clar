;; =============================================================================
;; Digital Coupon System
;; =============================================================================
;; A comprehensive discount code management platform for businesses
;; Features: coupon creation, redemption, usage limits, expiration handling
;; =============================================================================

;; =============================================================================
;; CONSTANTS
;; =============================================================================

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_COUPON_NOT_FOUND (err u101))
(define-constant ERR_COUPON_EXPIRED (err u102))
(define-constant ERR_COUPON_EXHAUSTED (err u103))
(define-constant ERR_COUPON_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_PARAMETERS (err u105))
(define-constant ERR_ALREADY_REDEEMED (err u106))

;; Coupon types
(define-constant COUPON_TYPE_PERCENTAGE u1)
(define-constant COUPON_TYPE_FIXED_AMOUNT u2)
(define-constant COUPON_TYPE_FREE_SHIPPING u3)

;; Maximum values for validation
(define-constant MAX_DISCOUNT_PERCENTAGE u100)
(define-constant MAX_USAGE_LIMIT u1000000)
(define-constant MIN_EXPIRY_BLOCKS u144) ;; ~1 day minimum

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; Main coupon data structure
(define-map coupons
  { coupon-code: (string-ascii 50) }
  {
    business-owner: principal,
    coupon-type: uint,
    discount-value: uint, ;; percentage (1-100) or fixed amount in microSTX
    usage-limit: uint,
    used-count: uint,
    expiry-block: uint,
    is-active: bool,
    created-at: uint,
    minimum-purchase: (optional uint) ;; minimum purchase amount for coupon to be valid
  }
)

;; Track individual redemptions to prevent double-spending
(define-map redemptions
  { coupon-code: (string-ascii 50), user: principal }
  { redeemed-at: uint, order-amount: uint }
)

;; Business metadata for analytics
(define-map business-stats
  { business: principal }
  {
    total-coupons-created: uint,
    total-redemptions: uint,
    total-discount-given: uint
  }
)

;; =============================================================================
;; DATA ACCESS FUNCTIONS
;; =============================================================================

;; Get coupon details
(define-read-only (get-coupon (coupon-code (string-ascii 50)))
  (map-get? coupons { coupon-code: coupon-code })
)

;; Check if user has already redeemed a specific coupon
(define-read-only (has-user-redeemed (coupon-code (string-ascii 50)) (user principal))
  (is-some (map-get? redemptions { coupon-code: coupon-code, user: user }))
)

;; Get business statistics
(define-read-only (get-business-stats (business principal))
  (default-to
    { total-coupons-created: u0, total-redemptions: u0, total-discount-given: u0 }
    (map-get? business-stats { business: business })
  )
)

;; Check if coupon is valid for redemption
(define-read-only (is-coupon-valid (coupon-code (string-ascii 50)) (user principal))
  (match (get-coupon coupon-code)
    coupon-data
    (let (
      (current-block stacks-block-height)
      (is-expired (>= current-block (get expiry-block coupon-data)))
      (is-exhausted (>= (get used-count coupon-data) (get usage-limit coupon-data)))
      (already-redeemed (has-user-redeemed coupon-code user))
    )
    {
      is-valid: (and
        (get is-active coupon-data)
        (not is-expired)
        (not is-exhausted)
        (not already-redeemed)
      ),
      is-expired: is-expired,
      is-exhausted: is-exhausted,
      already-redeemed: already-redeemed,
      remaining-uses: (- (get usage-limit coupon-data) (get used-count coupon-data))
    })
    { is-valid: false, is-expired: false, is-exhausted: false, already-redeemed: false, remaining-uses: u0 }
  )
)

;; Calculate discount amount
(define-read-only (calculate-discount
  (coupon-code (string-ascii 50))
  (order-amount uint)
)
  (match (get-coupon coupon-code)
    coupon-data
    (let (
      (coupon-type (get coupon-type coupon-data))
      (discount-value (get discount-value coupon-data))
      (min-purchase (get minimum-purchase coupon-data))
    )
    (if (and
          (is-some min-purchase)
          (< order-amount (unwrap-panic min-purchase))
        )
      (some u0) ;; Order doesn't meet minimum purchase requirement
      (if (is-eq coupon-type COUPON_TYPE_PERCENTAGE)
        (some (/ (* order-amount discount-value) u100))
        (if (is-eq coupon-type COUPON_TYPE_FIXED_AMOUNT)
          (some (if (< discount-value order-amount) discount-value order-amount)) ;; Don't discount more than order amount
          (if (is-eq coupon-type COUPON_TYPE_FREE_SHIPPING)
            (some discount-value) ;; Fixed shipping discount
            none
          )
        )
      )
    ))
    none
  )
)

;; =============================================================================
;; ADMINISTRATIVE FUNCTIONS
;; =============================================================================

;; Create a new coupon (business owner only)
(define-public (create-coupon
  (coupon-code (string-ascii 50))
  (coupon-type uint)
  (discount-value uint)
  (usage-limit uint)
  (expiry-block uint)
  (minimum-purchase (optional uint))
)
  (let (
    (current-block stacks-block-height)
    (business-owner tx-sender)
  )
    ;; Validation checks
    (asserts! (is-none (get-coupon coupon-code)) ERR_COUPON_ALREADY_EXISTS)
    (asserts! (> (len coupon-code) u0) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= coupon-type u1) (<= coupon-type u3)) ERR_INVALID_PARAMETERS)
    (asserts! (> discount-value u0) ERR_INVALID_PARAMETERS)
    (asserts! (> usage-limit u0) ERR_INVALID_PARAMETERS)
    (asserts! (<= usage-limit MAX_USAGE_LIMIT) ERR_INVALID_PARAMETERS)
    (asserts! (>= expiry-block (+ current-block MIN_EXPIRY_BLOCKS)) ERR_INVALID_PARAMETERS)

    ;; Type-specific validation
    (if (is-eq coupon-type COUPON_TYPE_PERCENTAGE)
      (asserts! (<= discount-value MAX_DISCOUNT_PERCENTAGE) ERR_INVALID_PARAMETERS)
      true
    )

    ;; Create the coupon
    (map-set coupons
      { coupon-code: coupon-code }
      {
        business-owner: business-owner,
        coupon-type: coupon-type,
        discount-value: discount-value,
        usage-limit: usage-limit,
        used-count: u0,
        expiry-block: expiry-block,
        is-active: true,
        created-at: current-block,
        minimum-purchase: minimum-purchase
      }
    )

    ;; Update business statistics
    (let (
      (current-stats (get-business-stats business-owner))
      (new-total (+ (get total-coupons-created current-stats) u1))
    )
      (map-set business-stats
        { business: business-owner }
        (merge current-stats { total-coupons-created: new-total })
      )
    )

    (ok coupon-code)
  )
)

;; Deactivate a coupon (business owner only)
(define-public (deactivate-coupon (coupon-code (string-ascii 50)))
  (match (get-coupon coupon-code)
    coupon-data
    (begin
      (asserts! (is-eq tx-sender (get business-owner coupon-data)) ERR_UNAUTHORIZED)
      (map-set coupons
        { coupon-code: coupon-code }
        (merge coupon-data { is-active: false })
      )
      (ok true)
    )
    ERR_COUPON_NOT_FOUND
  )
)

;; Reactivate a coupon (business owner only)
(define-public (reactivate-coupon (coupon-code (string-ascii 50)))
  (match (get-coupon coupon-code)
    coupon-data
    (begin
      (asserts! (is-eq tx-sender (get business-owner coupon-data)) ERR_UNAUTHORIZED)
      (asserts! (< stacks-block-height (get expiry-block coupon-data)) ERR_COUPON_EXPIRED)
      (map-set coupons
        { coupon-code: coupon-code }
        (merge coupon-data { is-active: true })
      )
      (ok true)
    )
    ERR_COUPON_NOT_FOUND
  )
)

;; =============================================================================
;; REDEMPTION FUNCTIONS
;; =============================================================================

;; Redeem a coupon
(define-public (redeem-coupon
  (coupon-code (string-ascii 50))
  (order-amount uint)
)
  (let (
    (user tx-sender)
    (current-block stacks-block-height)
  )
    (match (get-coupon coupon-code)
      coupon-data
      (let (
        (validity-check (is-coupon-valid coupon-code user))
        (discount-amount (unwrap! (calculate-discount coupon-code order-amount) ERR_INVALID_PARAMETERS))
      )
        ;; Validation checks
        (asserts! (get is-valid validity-check)
          (if (get is-expired validity-check) ERR_COUPON_EXPIRED
            (if (get is-exhausted validity-check) ERR_COUPON_EXHAUSTED
              (if (get already-redeemed validity-check) ERR_ALREADY_REDEEMED
                ERR_INVALID_PARAMETERS
              )
            )
          )
        )
        (asserts! (> order-amount u0) ERR_INVALID_PARAMETERS)
        (asserts! (> discount-amount u0) ERR_INVALID_PARAMETERS)

        ;; Record the redemption
        (map-set redemptions
          { coupon-code: coupon-code, user: user }
          { redeemed-at: current-block, order-amount: order-amount }
        )

        ;; Update coupon usage count
        (map-set coupons
          { coupon-code: coupon-code }
          (merge coupon-data { used-count: (+ (get used-count coupon-data) u1) })
        )

        ;; Update business statistics
        (let (
          (business-owner (get business-owner coupon-data))
          (current-stats (get-business-stats business-owner))
        )
          (map-set business-stats
            { business: business-owner }
            {
              total-coupons-created: (get total-coupons-created current-stats),
              total-redemptions: (+ (get total-redemptions current-stats) u1),
              total-discount-given: (+ (get total-discount-given current-stats) discount-amount)
            }
          )
        )

        (ok {
          discount-amount: discount-amount,
          final-amount: (- order-amount discount-amount),
          coupon-type: (get coupon-type coupon-data),
          remaining-uses: (- (get usage-limit coupon-data) (+ (get used-count coupon-data) u1))
        })
      )
      ERR_COUPON_NOT_FOUND
    )
  )
)

;; =============================================================================
;; UTILITY FUNCTIONS
;; =============================================================================

;; Get all redemptions for a specific coupon (business owner only)
(define-read-only (get-coupon-redemption (coupon-code (string-ascii 50)) (user principal))
  (map-get? redemptions { coupon-code: coupon-code, user: user })
)

;; Check coupon status without redeeming
(define-read-only (preview-coupon-discount
  (coupon-code (string-ascii 50))
  (order-amount uint)
  (user principal)
)
  (let (
    (validity-check (is-coupon-valid coupon-code user))
  )
    (if (get is-valid validity-check)
      (match (calculate-discount coupon-code order-amount)
        discount-amount
        (ok {
          is-valid: true,
          discount-amount: discount-amount,
          final-amount: (- order-amount discount-amount),
          remaining-uses: (get remaining-uses validity-check)
        })
        (ok { is-valid: false, discount-amount: u0, final-amount: order-amount, remaining-uses: u0 })
      )
      (ok {
        is-valid: false,
        discount-amount: u0,
        final-amount: order-amount,
        remaining-uses: (get remaining-uses validity-check)
      })
    )
  )
)
