;; DECENTRALIZED COMMERCE COLLECTIVE SMART CONTRACT
;; A governance-driven marketplace where members collaboratively manage 
;; an online store through democratic decision-making, shared treasury,
;; and transparent commerce operations

;; ERROR CONSTANTS
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERROR-MEMBERSHIP-REQUIRED (err u101))
(define-constant ERROR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERROR-ITEM-NOT-FOUND (err u103))
(define-constant ERROR-PURCHASE-ORDER-NOT-FOUND (err u104))
(define-constant ERROR-GOVERNANCE-PROPOSAL-NOT-FOUND (err u105))
(define-constant ERROR-DUPLICATE-VOTE-ATTEMPT (err u106))
(define-constant ERROR-VOTING-PERIOD-EXPIRED (err u107))
(define-constant ERROR-PROPOSAL-INACTIVE (err u108))
(define-constant ERROR-INVALID-AMOUNT (err u109))
(define-constant ERROR-INVENTORY-INSUFFICIENT (err u110))
(define-constant ERROR-ALREADY-MEMBER (err u111))
(define-constant ERROR-ITEM-UNAVAILABLE (err u112))
(define-constant ERROR-TREASURY-TRANSFER-FAILED (err u113))
(define-constant ERROR-INVALID-RECIPIENT (err u114))
(define-constant ERROR-MISSING-WITHDRAWAL-AMOUNT (err u115))
(define-constant ERROR-PROPOSAL-EXECUTION-FAILED (err u116))
(define-constant ERROR-INVALID-STRING (err u117))
(define-constant ERROR-INVALID-PRICE (err u118))

;; CONFIGURATION CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant membership-cost-in-microstx u1000000) ;; 1 STX
(define-constant governance-voting-period-in-blocks u144) ;; ~24 hours
(define-constant minimum-consensus-threshold-percentage u51) ;; 51% required
(define-constant initial-member-voting-power-tokens u100)
(define-constant marketplace-commission-rate-divisor u50) ;; 2% commission (1/50th)

;; STATE VARIABLES
(define-data-var next-item-id-counter uint u1)
(define-data-var next-order-id-counter uint u1)
(define-data-var next-proposal-id-counter uint u1)
(define-data-var membership-fee-amount uint membership-cost-in-microstx)
(define-data-var proposal-voting-duration uint governance-voting-period-in-blocks)
(define-data-var quorum-threshold-percentage uint minimum-consensus-threshold-percentage)
(define-data-var treasury-balance-total uint u0)

;; DATA STRUCTURES - MEMBERSHIP
(define-map member-registry-map principal bool)
(define-map member-voting-power-map principal uint)

;; DATA STRUCTURES - MARKETPLACE INVENTORY
(define-map inventory-items-map
  uint
  {
    product-name: (string-ascii 50),
    product-description: (string-ascii 200),
    price-per-unit: uint,
    quantity-in-stock: uint,
    seller-principal: principal,
    is-active-listing: bool
  }
)

;; DATA STRUCTURES - PURCHASE ORDERS
(define-map purchase-orders-map
  uint
  {
    buyer-principal: principal,
    item-id-purchased: uint,
    quantity-ordered: uint,
    total-amount-paid: uint,
    order-status: (string-ascii 20),
    block-height-created: uint
  }
)

;; DATA STRUCTURES - GOVERNANCE PROPOSALS
(define-map governance-proposals-map
  uint
  {
    proposer-principal: principal,
    title-of-proposal: (string-ascii 100),
    description-of-proposal: (string-ascii 500),
    proposal-action-type: (string-ascii 20),
    recipient-principal: (optional principal),
    withdrawal-amount: (optional uint),
    new-product-details: (optional {product-name: (string-ascii 50), price-per-unit: uint, quantity-in-stock: uint}),
    votes-in-favor: uint,
    votes-against: uint,
    voting-period-start-block: uint,
    voting-period-end-block: uint,
    has-been-executed: bool,
    is-proposal-active: bool
  }
)

;; DATA STRUCTURES - VOTE TRACKING
(define-map proposal-vote-records-map {proposal-identifier: uint, voter-principal: principal} bool)

;; INPUT VALIDATION FUNCTIONS
(define-private (is-valid-non-empty-string (text-input (string-ascii 500)))
  (> (len text-input) u0)
)

(define-private (is-valid-positive-amount (amount-value uint))
  (> amount-value u0)
)

(define-private (is-valid-item-identifier (item-identifier uint))
  (and (> item-identifier u0) (< item-identifier (var-get next-item-id-counter)))
)

(define-private (is-valid-order-identifier (order-identifier uint))
  (and (> order-identifier u0) (< order-identifier (var-get next-order-id-counter)))
)

(define-private (is-valid-proposal-identifier (proposal-identifier uint))
  (and (> proposal-identifier u0) (< proposal-identifier (var-get next-proposal-id-counter)))
)

(define-private (is-valid-action-type (action-type-string (string-ascii 20)))
  (or (is-eq action-type-string "treasury-withdrawal")
      (is-eq action-type-string "membership-fee")
      (is-eq action-type-string "add-item")
      (is-eq action-type-string "general"))
)

(define-private (is-valid-optional-recipient (optional-recipient (optional principal)))
  (match optional-recipient
    recipient-address (not (is-eq recipient-address tx-sender))
    true
  )
)

(define-private (is-valid-optional-amount (optional-amount (optional uint)))
  (match optional-amount
    amount-value (is-valid-positive-amount amount-value)
    true
  )
)

(define-private (is-valid-optional-product-data (optional-product-data (optional {product-name: (string-ascii 50), price-per-unit: uint, quantity-in-stock: uint})))
  (match optional-product-data
    product-details (and 
           (is-valid-non-empty-string (get product-name product-details))
           (is-valid-positive-amount (get price-per-unit product-details))
           (is-valid-positive-amount (get quantity-in-stock product-details)))
    true
  )
)

;; UTILITY FUNCTIONS - MEMBERSHIP
(define-private (is-member (user-principal principal))
  (default-to false (map-get? member-registry-map user-principal))
)

(define-private (get-member-voting-tokens (user-principal principal))
  (default-to u0 (map-get? member-voting-power-map user-principal))
)

(define-private (calculate-voting-power (user-principal principal))
  (get-member-voting-tokens user-principal)
)

;; UTILITY FUNCTIONS - TREASURY
(define-private (add-funds-to-treasury (deposit-amount uint))
  (var-set treasury-balance-total 
    (+ (var-get treasury-balance-total) deposit-amount))
)

(define-private (deduct-funds-from-treasury (withdrawal-amount uint))
  (let ((current-balance (var-get treasury-balance-total)))
    (if (>= current-balance withdrawal-amount)
      (begin
        (var-set treasury-balance-total 
          (- current-balance withdrawal-amount))
        (ok true)
      )
      ERROR-INSUFFICIENT-FUNDS
    )
  )
)

;; UTILITY FUNCTIONS - INVENTORY
(define-private (check-item-availability (item-identifier uint) (quantity-requested uint))
  (match (map-get? inventory-items-map item-identifier)
    product-details (and 
                (get is-active-listing product-details)
                (>= (get quantity-in-stock product-details) quantity-requested)
                (> quantity-requested u0))
    false
  )
)

(define-private (calculate-commission-fee (total-sale-price uint))
  (/ total-sale-price marketplace-commission-rate-divisor)
)

;; PUBLIC FUNCTIONS - MEMBERSHIP MANAGEMENT
(define-public (join-collective)
  (let ((entry-fee (var-get membership-fee-amount)))
    (if (is-member tx-sender)
      ERROR-ALREADY-MEMBER
      (match (stx-transfer? entry-fee tx-sender (as-contract tx-sender))
        transfer-successful (begin
          (map-set member-registry-map tx-sender true)
          (map-set member-voting-power-map tx-sender initial-member-voting-power-tokens)
          (add-funds-to-treasury entry-fee)
          (ok true)
        )
        transfer-error ERROR-INSUFFICIENT-FUNDS
      )
    )
  )
)

(define-public (leave-collective)
  (if (is-member tx-sender)
    (begin
      (map-delete member-registry-map tx-sender)
      (map-delete member-voting-power-map tx-sender)
      (ok true)
    )
    ERROR-MEMBERSHIP-REQUIRED
  )
)

;; PUBLIC FUNCTIONS - INVENTORY MANAGEMENT
(define-public (add-product-listing 
  (product-name (string-ascii 50)) 
  (product-description (string-ascii 200)) 
  (price-per-unit uint) 
  (quantity-in-stock uint))
  (begin
    ;; Validate all inputs
    (asserts! (is-valid-non-empty-string product-name) ERROR-INVALID-STRING)
    (asserts! (is-valid-non-empty-string product-description) ERROR-INVALID-STRING)
    (asserts! (is-valid-positive-amount price-per-unit) ERROR-INVALID-PRICE)
    (asserts! (is-valid-positive-amount quantity-in-stock) ERROR-INVALID-AMOUNT)
    (asserts! (is-member tx-sender) ERROR-MEMBERSHIP-REQUIRED)
    
    (let ((new-item-identifier (var-get next-item-id-counter)))
      (map-set inventory-items-map new-item-identifier
        {
          product-name: product-name,
          product-description: product-description,
          price-per-unit: price-per-unit,
          quantity-in-stock: quantity-in-stock,
          seller-principal: tx-sender,
          is-active-listing: true
        }
      )
      (var-set next-item-id-counter (+ new-item-identifier u1))
      (ok new-item-identifier)
    )
  )
)

(define-public (update-product-stock (item-identifier uint) (new-quantity uint))
  (begin
    (asserts! (is-valid-item-identifier item-identifier) ERROR-ITEM-NOT-FOUND)
    
    (match (map-get? inventory-items-map item-identifier)
      product-details (if (is-eq (get seller-principal product-details) tx-sender)
                  (begin
                    (map-set inventory-items-map item-identifier 
                      (merge product-details {quantity-in-stock: new-quantity}))
                    (ok true)
                  )
                  ERROR-UNAUTHORIZED-ACCESS)
      ERROR-ITEM-NOT-FOUND
    )
  )
)

(define-public (deactivate-product-listing (item-identifier uint))
  (begin
    (asserts! (is-valid-item-identifier item-identifier) ERROR-ITEM-NOT-FOUND)
    
    (match (map-get? inventory-items-map item-identifier)
      product-details (if (is-eq (get seller-principal product-details) tx-sender)
                  (begin
                    (map-set inventory-items-map item-identifier 
                      (merge product-details {is-active-listing: false}))
                    (ok true)
                  )
                  ERROR-UNAUTHORIZED-ACCESS)
      ERROR-ITEM-NOT-FOUND
    )
  )
)

;; PUBLIC FUNCTIONS - ORDER PROCESSING
(define-public (place-order (item-identifier uint) (quantity-to-order uint))
  (begin
    (asserts! (is-valid-item-identifier item-identifier) ERROR-ITEM-NOT-FOUND)
    (asserts! (is-valid-positive-amount quantity-to-order) ERROR-INVALID-AMOUNT)
    
    (match (map-get? inventory-items-map item-identifier)
      product-details (if (check-item-availability item-identifier quantity-to-order)
                  (let ((new-order-identifier (var-get next-order-id-counter))
                        (total-payment-amount (+ (* (get price-per-unit product-details) quantity-to-order))))
                    (match (stx-transfer? total-payment-amount tx-sender (get seller-principal product-details))
                      payment-successful (begin
                        ;; Create purchase order record
                        (map-set purchase-orders-map new-order-identifier
                          {
                            buyer-principal: tx-sender,
                            item-id-purchased: item-identifier,
                            quantity-ordered: quantity-to-order,
                            total-amount-paid: total-payment-amount,
                            order-status: "pending",
                            block-height-created: stacks-block-height
                          }
                        )
                        ;; Reduce inventory stock
                        (map-set inventory-items-map item-identifier 
                          (merge product-details {quantity-in-stock: 
                            (- (get quantity-in-stock product-details) quantity-to-order)}))
                        (var-set next-order-id-counter (+ new-order-identifier u1))
                        ;; Collect marketplace commission
                        (let ((commission-amount (calculate-commission-fee total-payment-amount)))
                          (add-funds-to-treasury commission-amount)
                        )
                        (ok new-order-identifier)
                      )
                      payment-error ERROR-INSUFFICIENT-FUNDS
                    )
                  )
                  (if (not (get is-active-listing product-details))
                    ERROR-ITEM-UNAVAILABLE
                    ERROR-INVENTORY-INSUFFICIENT))
      ERROR-ITEM-NOT-FOUND
    )
  )
)

(define-public (update-order-status (order-identifier uint) (new-status-value (string-ascii 20)))
  (begin
    (asserts! (is-valid-order-identifier order-identifier) ERROR-PURCHASE-ORDER-NOT-FOUND)
    (asserts! (is-valid-non-empty-string new-status-value) ERROR-INVALID-STRING)
    
    (match (map-get? purchase-orders-map order-identifier)
      order-details (match (map-get? inventory-items-map (get item-id-purchased order-details))
                   product-details (if (is-eq (get seller-principal product-details) tx-sender)
                               (begin
                                 (map-set purchase-orders-map order-identifier 
                                   (merge order-details {order-status: new-status-value}))
                                 (ok true)
                               )
                               ERROR-UNAUTHORIZED-ACCESS)
                   ERROR-ITEM-NOT-FOUND)
      ERROR-PURCHASE-ORDER-NOT-FOUND
    )
  )
)

;; PUBLIC FUNCTIONS - GOVERNANCE SYSTEM
(define-public (create-proposal 
  (title-of-proposal (string-ascii 100)) 
  (description-of-proposal (string-ascii 500)) 
  (proposal-action-type (string-ascii 20))
  (recipient-principal (optional principal))
  (withdrawal-amount (optional uint))
  (new-product-details (optional {product-name: (string-ascii 50), price-per-unit: uint, quantity-in-stock: uint})))
  (begin
    ;; Validate all inputs
    (asserts! (is-member tx-sender) ERROR-MEMBERSHIP-REQUIRED)
    (asserts! (is-valid-non-empty-string title-of-proposal) ERROR-INVALID-STRING)
    (asserts! (is-valid-non-empty-string description-of-proposal) ERROR-INVALID-STRING)
    (asserts! (is-valid-action-type proposal-action-type) ERROR-INVALID-STRING)
    (asserts! (is-valid-optional-recipient recipient-principal) ERROR-INVALID-RECIPIENT)
    (asserts! (is-valid-optional-amount withdrawal-amount) ERROR-INVALID-AMOUNT)
    (asserts! (is-valid-optional-product-data new-product-details) ERROR-INVALID-STRING)
    
    (let ((new-proposal-identifier (var-get next-proposal-id-counter))
          (voting-end-block-height (+ stacks-block-height (var-get proposal-voting-duration))))
      (map-set governance-proposals-map new-proposal-identifier
        {
          proposer-principal: tx-sender,
          title-of-proposal: title-of-proposal,
          description-of-proposal: description-of-proposal,
          proposal-action-type: proposal-action-type,
          recipient-principal: recipient-principal,
          withdrawal-amount: withdrawal-amount,
          new-product-details: new-product-details,
          votes-in-favor: u0,
          votes-against: u0,
          voting-period-start-block: stacks-block-height,
          voting-period-end-block: voting-end-block-height,
          has-been-executed: false,
          is-proposal-active: true
        }
      )
      (var-set next-proposal-id-counter (+ new-proposal-identifier u1))
      (ok new-proposal-identifier)
    )
  )
)

(define-public (vote-on-proposal (proposal-identifier uint) (vote-in-favor bool))
  (begin
    (asserts! (is-member tx-sender) ERROR-MEMBERSHIP-REQUIRED)
    (asserts! (is-valid-proposal-identifier proposal-identifier) ERROR-GOVERNANCE-PROPOSAL-NOT-FOUND)
    
    (match (map-get? governance-proposals-map proposal-identifier)
      proposal-details (if (and (get is-proposal-active proposal-details) 
                           (<= stacks-block-height (get voting-period-end-block proposal-details)))
                      (if (is-none (map-get? proposal-vote-records-map 
                                           {proposal-identifier: proposal-identifier, voter-principal: tx-sender}))
                        (let ((voter-power (calculate-voting-power tx-sender)))
                          (map-set proposal-vote-records-map 
                            {proposal-identifier: proposal-identifier, voter-principal: tx-sender} vote-in-favor)
                          (if vote-in-favor
                            (map-set governance-proposals-map proposal-identifier 
                              (merge proposal-details {votes-in-favor: 
                                (+ (get votes-in-favor proposal-details) voter-power)}))
                            (map-set governance-proposals-map proposal-identifier 
                              (merge proposal-details {votes-against: 
                                (+ (get votes-against proposal-details) voter-power)}))
                          )
                          (ok true)
                        )
                        ERROR-DUPLICATE-VOTE-ATTEMPT)
                      (if (> stacks-block-height (get voting-period-end-block proposal-details))
                        ERROR-VOTING-PERIOD-EXPIRED
                        ERROR-PROPOSAL-INACTIVE))
      ERROR-GOVERNANCE-PROPOSAL-NOT-FOUND
    )
  )
)

(define-public (execute-proposal (proposal-identifier uint))
  (begin
    (asserts! (is-valid-proposal-identifier proposal-identifier) ERROR-GOVERNANCE-PROPOSAL-NOT-FOUND)
    
    (match (map-get? governance-proposals-map proposal-identifier)
      proposal-details (if (and (not (get has-been-executed proposal-details))
                           (> stacks-block-height (get voting-period-end-block proposal-details))
                           (> (get votes-in-favor proposal-details) 
                              (get votes-against proposal-details)))
                      (begin
                        (map-set governance-proposals-map proposal-identifier 
                          (merge proposal-details {has-been-executed: true}))
                        ;; Execute treasury withdrawal if applicable
                        (if (is-eq (get proposal-action-type proposal-details) "treasury-withdrawal")
                          (match (get withdrawal-amount proposal-details)
                            amount-to-withdraw 
                            (match (get recipient-principal proposal-details)
                              recipient-address (match (deduct-funds-from-treasury amount-to-withdraw)
                                                 withdrawal-successful 
                                                 (match (as-contract (stx-transfer? amount-to-withdraw tx-sender recipient-address))
                                                   transfer-successful (ok true)
                                                   transfer-failure ERROR-TREASURY-TRANSFER-FAILED)
                                                 withdrawal-failure (err withdrawal-failure))
                              ERROR-INVALID-RECIPIENT)
                            ERROR-MISSING-WITHDRAWAL-AMOUNT)
                          (ok true)
                        )
                      )
                      ERROR-PROPOSAL-EXECUTION-FAILED)
      ERROR-GOVERNANCE-PROPOSAL-NOT-FOUND
    )
  )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-product-details (item-identifier uint))
  (map-get? inventory-items-map item-identifier)
)

(define-read-only (get-order-details (order-identifier uint))
  (map-get? purchase-orders-map order-identifier)
)

(define-read-only (get-proposal-details (proposal-identifier uint))
  (map-get? governance-proposals-map proposal-identifier)
)

(define-read-only (check-membership (user-principal principal))
  (is-member user-principal)
)

(define-read-only (get-treasury-balance)
  (var-get treasury-balance-total)
)

(define-read-only (get-membership-fee)
  (var-get membership-fee-amount)
)

(define-read-only (get-voting-power (user-principal principal))
  (calculate-voting-power user-principal)
)

(define-read-only (get-next-item-id)
  (var-get next-item-id-counter)
)

(define-read-only (get-next-order-id)
  (var-get next-order-id-counter)
)

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id-counter)
)

(define-read-only (get-voting-period-duration)
  (var-get proposal-voting-duration)
)

(define-read-only (get-quorum-threshold)
  (var-get quorum-threshold-percentage)
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (set-membership-fee (new-fee-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (is-valid-positive-amount new-fee-amount) ERROR-INVALID-AMOUNT)
    
    (var-set membership-fee-amount new-fee-amount)
    (ok true)
  )
)

(define-public (set-voting-period (new-duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (is-valid-positive-amount new-duration-blocks) ERROR-INVALID-AMOUNT)
    
    (var-set proposal-voting-duration new-duration-blocks)
    (ok true)
  )
)

(define-public (emergency-pause)
  (if (is-eq tx-sender contract-administrator)
    (ok true)
    ERROR-UNAUTHORIZED-ACCESS
  )
)

;; CONTRACT INITIALIZATION
;; Initialize contract administrator as founding member
(map-set member-registry-map contract-administrator true)
(map-set member-voting-power-map contract-administrator initial-member-voting-power-tokens)