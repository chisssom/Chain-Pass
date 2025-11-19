;; EventMaster - Decentralized Event Ticketing Platform
;; A comprehensive blockchain-based ticketing system that enables event organizers 
;; to create, manage, and sell tickets while providing secure ticket ownership,
;; transfers, and validation for attendees on the Stacks blockchain.

;; CONSTANTS AND ERROR DEFINITIONS

;; Contract ownership
(define-constant CONTRACT-ADMINISTRATOR tx-sender)

;; Error constants with descriptive names
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-PERMISSION-DENIED (err u102))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-EVENT-INACTIVE (err u105))
(define-constant ERR-TICKETS-SOLD-OUT (err u106))
(define-constant ERR-TICKET-ALREADY-USED (err u107))
(define-constant ERR-INVALID-INPUT-DATA (err u108))
(define-constant ERR-PAYMENT-TRANSFER-FAILED (err u109))
(define-constant ERR-MAXIMUM-CAPACITY-EXCEEDED (err u110))
(define-constant ERR-EVENT-DATE-PASSED (err u111))
(define-constant ERR-ADMIN-ONLY-OPERATION (err u112))

;; Business logic constants
(define-constant MAXIMUM-TICKETS-PER-USER u10)
(define-constant MAXIMUM-EVENTS-PER-ORGANIZER u100)
(define-constant MAXIMUM-USER-TICKET-LISTS u50)
(define-constant DEFAULT-PLATFORM-FEE-BASIS-POINTS u250) ;; 2.5%
(define-constant MAXIMUM-PLATFORM-FEE-BASIS-POINTS u1000) ;; 10%
(define-constant BASIS-POINTS-DIVISOR u10000)
(define-constant MAXIMUM-TICKET-SUPPLY-LIMIT u10000)

;; STATE VARIABLES

(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var current-platform-fee-basis-points uint DEFAULT-PLATFORM-FEE-BASIS-POINTS)

;; DATA STRUCTURES
;; Event information storage
(define-map events-by-id
  { event-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    organizer: principal,
    ticket-price-in-micro-stx: uint,
    total-ticket-capacity: uint,
    tickets-sold-count: uint,
    event-timestamp-in-blocks: uint,
    is-active: bool,
    venue-location: (string-ascii 200),
    created-at-block-height: uint
  }
)

;; Ticket ownership and metadata
(define-map tickets-by-id
  { ticket-id: uint }
  {
    event-id: uint,
    current-owner: principal,
    purchased-at-block-height: uint,
    is-redeemed: bool,
    purchase-price-in-micro-stx: uint,
    original-purchaser: principal
  }
)

;; User ticket collections per event
(define-map user-tickets-per-event
  { user-address: principal, event-id: uint }
  { ticket-ids-owned: (list 50 uint) }
)

;; Organizer event collections
(define-map organizer-events-portfolio
  { organizer-address: principal }
  { event-ids-created: (list 100 uint) }
)

;; Event ticket availability tracking
(define-map event-availability-cache
  { event-id: uint }
  { 
    sales-are-active: bool,
    tickets-remaining: uint,
    last-update-block: uint
  }
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-event-by-id (event-id uint))
  (map-get? events-by-id { event-id: event-id })
)

(define-read-only (get-ticket-by-id (ticket-id uint))
  (map-get? tickets-by-id { ticket-id: ticket-id })
)

(define-read-only (get-user-tickets-for-event (user-address principal) (event-id uint))
  (default-to 
    { ticket-ids-owned: (list) }
    (map-get? user-tickets-per-event { user-address: user-address, event-id: event-id })
  )
)

(define-read-only (get-organizer-events (organizer-address principal))
  (default-to 
    { event-ids-created: (list) }
    (map-get? organizer-events-portfolio { organizer-address: organizer-address })
  )
)

(define-read-only (get-platform-fee-in-basis-points)
  (var-get current-platform-fee-basis-points)
)

(define-read-only (calculate-platform-fee (ticket-price-in-micro-stx uint))
  (/ (* ticket-price-in-micro-stx (var-get current-platform-fee-basis-points)) BASIS-POINTS-DIVISOR)
)

(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

(define-read-only (is-event-available-for-purchase (event-id uint))
  (match (get-event-by-id event-id)
    event-details 
    (and 
      (get is-active event-details)
      (< (get tickets-sold-count event-details) (get total-ticket-capacity event-details))
      (> (get event-timestamp-in-blocks event-details) stacks-block-height)
    )
    false
  )
)

(define-read-only (get-remaining-tickets-for-event (event-id uint))
  (match (get-event-by-id event-id)
    event-details 
    (some (- (get total-ticket-capacity event-details) (get tickets-sold-count event-details)))
    none
  )
)

(define-read-only (is-ticket-owned-by-user (ticket-id uint) (user-address principal))
  (match (get-ticket-by-id ticket-id)
    ticket-details
    (is-eq (get current-owner ticket-details) user-address)
    false
  )
)

(define-read-only (get-contract-admin)
  CONTRACT-ADMINISTRATOR
)

;; PRIVATE UTILITY FUNCTIONS
(define-private (add-ticket-to-user-portfolio (user-address principal) (event-id uint) (ticket-id uint))
  (let ((current-tickets (get ticket-ids-owned (get-user-tickets-for-event user-address event-id))))
    (match (as-max-len? (append current-tickets ticket-id) u50)
      updated-ticket-list
      (begin
        (map-set user-tickets-per-event
          { user-address: user-address, event-id: event-id }
          { ticket-ids-owned: updated-ticket-list }
        )
        (ok true)
      )
      ERR-MAXIMUM-CAPACITY-EXCEEDED
    )
  )
)

(define-private (add-event-to-organizer-records (organizer-address principal) (event-id uint))
  (let ((current-events (get event-ids-created (get-organizer-events organizer-address))))
    (match (as-max-len? (append current-events event-id) u100)
      updated-event-list
      (begin
        (map-set organizer-events-portfolio
          { organizer-address: organizer-address }
          { event-ids-created: updated-event-list }
        )
        (ok true)
      )
      ERR-MAXIMUM-CAPACITY-EXCEEDED
    )
  )
)

(define-private (increment-tickets-sold-counter (event-id uint))
  (match (get-event-by-id event-id)
    event-details
    (map-set events-by-id
      { event-id: event-id }
      (merge event-details { tickets-sold-count: (+ (get tickets-sold-count event-details) u1) })
    )
    false
  )
)

(define-private (refresh-event-availability-status (event-id uint))
  (match (get-event-by-id event-id)
    event-details
    (map-set event-availability-cache
      { event-id: event-id }
      {
        sales-are-active: (get is-active event-details),
        tickets-remaining: (- (get total-ticket-capacity event-details) (get tickets-sold-count event-details)),
        last-update-block: stacks-block-height
      }
    )
    false
  )
)

(define-private (validate-event-creation-inputs 
  (event-title (string-ascii 100))
  (ticket-capacity uint)
  (event-timestamp uint)
)
  (and 
    (> (len event-title) u0)
    (> ticket-capacity u0)
    (> event-timestamp stacks-block-height)
    (<= ticket-capacity MAXIMUM-TICKET-SUPPLY-LIMIT)
  )
)

(define-private (is-string-valid (input-text (string-ascii 500)))
  (> (len input-text) u0)
)

(define-private (is-venue-valid (venue-text (string-ascii 200)))
  (> (len venue-text) u0)
)

(define-private (is-price-valid (price-amount uint))
  (>= price-amount u0)
)

(define-private (is-event-id-valid (event-id uint))
  (> event-id u0)
)

(define-private (execute-ticket-payment-distribution (ticket-price-in-micro-stx uint) (organizer-address principal))
  (let (
    (platform-fee-amount (calculate-platform-fee ticket-price-in-micro-stx))
    (organizer-revenue-amount (- ticket-price-in-micro-stx platform-fee-amount))
  )
    (and
      (if (> organizer-revenue-amount u0)
        (is-ok (stx-transfer? organizer-revenue-amount tx-sender organizer-address))
        true
      )
      (if (> platform-fee-amount u0)
        (is-ok (stx-transfer? platform-fee-amount tx-sender CONTRACT-ADMINISTRATOR))
        true
      )
    )
  )
)

;; EVENT MANAGEMENT FUNCTIONS
(define-public (create-event 
  (event-title (string-ascii 100))
  (event-description (string-ascii 500))
  (ticket-price-in-micro-stx uint)
  (total-ticket-capacity uint)
  (event-timestamp-in-blocks uint)
  (venue-location (string-ascii 200))
)
  (let ((new-event-id (var-get next-event-id)))
    (asserts! (validate-event-creation-inputs event-title total-ticket-capacity event-timestamp-in-blocks) ERR-INVALID-INPUT-DATA)
    (asserts! (is-string-valid event-description) ERR-INVALID-INPUT-DATA)
    (asserts! (is-price-valid ticket-price-in-micro-stx) ERR-INVALID-INPUT-DATA)
    (asserts! (is-venue-valid venue-location) ERR-INVALID-INPUT-DATA)
    
    (map-set events-by-id
      { event-id: new-event-id }
      {
        title: event-title,
        description: event-description,
        organizer: tx-sender,
        ticket-price-in-micro-stx: ticket-price-in-micro-stx,
        total-ticket-capacity: total-ticket-capacity,
        tickets-sold-count: u0,
        event-timestamp-in-blocks: event-timestamp-in-blocks,
        is-active: true,
        venue-location: venue-location,
        created-at-block-height: stacks-block-height
      }
    )
    
    (unwrap! (add-event-to-organizer-records tx-sender new-event-id) ERR-MAXIMUM-CAPACITY-EXCEEDED)
    (refresh-event-availability-status new-event-id)
    (var-set next-event-id (+ new-event-id u1))
    (ok new-event-id)
  )
)

(define-public (update-event-details 
  (event-id uint)
  (updated-title (string-ascii 100))
  (updated-description (string-ascii 500))
  (updated-venue-location (string-ascii 200))
)
  (let ((event-details (unwrap! (get-event-by-id event-id) ERR-RESOURCE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer event-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> (len updated-title) u0) ERR-INVALID-INPUT-DATA)
    (asserts! (is-string-valid updated-description) ERR-INVALID-INPUT-DATA)
    (asserts! (is-venue-valid updated-venue-location) ERR-INVALID-INPUT-DATA)
    
    (map-set events-by-id
      { event-id: event-id }
      (merge event-details { 
        title: updated-title,
        description: updated-description,
        venue-location: updated-venue-location
      })
    )
    
    (ok true)
  )
)

(define-public (toggle-event-active-status (event-id uint))
  (let ((event-details (unwrap! (get-event-by-id event-id) ERR-RESOURCE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer event-details)) ERR-UNAUTHORIZED-ACCESS)
    
    (map-set events-by-id
      { event-id: event-id }
      (merge event-details { is-active: (not (get is-active event-details)) })
    )
    
    (refresh-event-availability-status event-id)
    (ok (not (get is-active event-details)))
  )
)

;; TICKET PURCHASING AND MANAGEMENT FUNCTIONS
(define-public (purchase-ticket (event-id uint))
  (let (
    (event-details (unwrap! (get-event-by-id event-id) ERR-RESOURCE-NOT-FOUND))
    (new-ticket-id (var-get next-ticket-id))
    (ticket-price (get ticket-price-in-micro-stx event-details))
  )
    (asserts! (get is-active event-details) ERR-EVENT-INACTIVE)
    (asserts! (< (get tickets-sold-count event-details) (get total-ticket-capacity event-details)) ERR-TICKETS-SOLD-OUT)
    (asserts! (> (get event-timestamp-in-blocks event-details) stacks-block-height) ERR-EVENT-DATE-PASSED)
    
    ;; Process payment
    (asserts! (execute-ticket-payment-distribution ticket-price (get organizer event-details)) ERR-PAYMENT-TRANSFER-FAILED)
    
    ;; Create ticket record
    (map-set tickets-by-id
      { ticket-id: new-ticket-id }
      {
        event-id: event-id,
        current-owner: tx-sender,
        purchased-at-block-height: stacks-block-height,
        is-redeemed: false,
        purchase-price-in-micro-stx: ticket-price,
        original-purchaser: tx-sender
      }
    )
    
    ;; Update records
    (increment-tickets-sold-counter event-id)
    (unwrap! (add-ticket-to-user-portfolio tx-sender event-id new-ticket-id) ERR-MAXIMUM-CAPACITY-EXCEEDED)
    (refresh-event-availability-status event-id)
    (var-set next-ticket-id (+ new-ticket-id u1))
    
    (ok new-ticket-id)
  )
)

(define-public (transfer-ticket (ticket-id uint) (recipient-address principal))
  (let ((ticket-details (unwrap! (get-ticket-by-id ticket-id) ERR-RESOURCE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get current-owner ticket-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get is-redeemed ticket-details)) ERR-TICKET-ALREADY-USED)
    (asserts! (not (is-eq tx-sender recipient-address)) ERR-INVALID-INPUT-DATA)
    
    ;; Update ticket ownership
    (map-set tickets-by-id
      { ticket-id: ticket-id }
      (merge ticket-details { current-owner: recipient-address })
    )
    
    ;; Add ticket to new owner's collection
    (unwrap! (add-ticket-to-user-portfolio recipient-address (get event-id ticket-details) ticket-id) ERR-MAXIMUM-CAPACITY-EXCEEDED)
    
    (ok true)
  )
)

(define-public (redeem-ticket-for-entry (ticket-id uint))
  (let ((ticket-details (unwrap! (get-ticket-by-id ticket-id) ERR-RESOURCE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get current-owner ticket-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get is-redeemed ticket-details)) ERR-TICKET-ALREADY-USED)
    
    ;; Mark ticket as used
    (map-set tickets-by-id
      { ticket-id: ticket-id }
      (merge ticket-details { is-redeemed: true })
    )
    
    (ok true)
  )
)

;; BATCH OPERATIONS
(define-public (purchase-multiple-tickets (event-id uint) (quantity-to-purchase uint))
  (begin
    (asserts! (and (> quantity-to-purchase u0) (<= quantity-to-purchase MAXIMUM-TICKETS-PER-USER)) ERR-INVALID-INPUT-DATA)
    (let ((event-details (unwrap! (get-event-by-id event-id) ERR-RESOURCE-NOT-FOUND)))
      (asserts! (get is-active event-details) ERR-EVENT-INACTIVE)
      (asserts! (<= (+ (get tickets-sold-count event-details) quantity-to-purchase) (get total-ticket-capacity event-details)) ERR-TICKETS-SOLD-OUT)
      
      (let ((batch-result (fold process-single-ticket-purchase 
                      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) 
                      { 
                        event-id: event-id, 
                        tickets-remaining-to-buy: quantity-to-purchase, 
                        purchased-ticket-ids: (list),
                        operation-successful: true
                      })))
        (if (get operation-successful batch-result)
          (ok (get purchased-ticket-ids batch-result))
          ERR-PAYMENT-TRANSFER-FAILED
        )
      )
    )
  )
)

(define-private (process-single-ticket-purchase 
  (iteration-counter uint) 
  (batch-state { event-id: uint, tickets-remaining-to-buy: uint, purchased-ticket-ids: (list 10 uint), operation-successful: bool })
)
  (if (or (is-eq (get tickets-remaining-to-buy batch-state) u0) (not (get operation-successful batch-state)))
    batch-state
    (match (purchase-ticket (get event-id batch-state))
      new-ticket-id 
      { 
        event-id: (get event-id batch-state),
        tickets-remaining-to-buy: (- (get tickets-remaining-to-buy batch-state) u1),
        purchased-ticket-ids: (unwrap-panic (as-max-len? (append (get purchased-ticket-ids batch-state) new-ticket-id) u10)),
        operation-successful: true
      }
      error-response 
      (merge batch-state { operation-successful: false })
    )
  )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (set-platform-fee (new-fee-in-basis-points uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-ADMIN-ONLY-OPERATION)
    (asserts! (<= new-fee-in-basis-points MAXIMUM-PLATFORM-FEE-BASIS-POINTS) ERR-INVALID-INPUT-DATA)
    (var-set current-platform-fee-basis-points new-fee-in-basis-points)
    (ok true)
  )
)

(define-public (emergency-disable-event (event-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-ADMIN-ONLY-OPERATION)
    (asserts! (is-event-id-valid event-id) ERR-INVALID-INPUT-DATA)
    (let ((event-details (unwrap! (get-event-by-id event-id) ERR-RESOURCE-NOT-FOUND)))
      (map-set events-by-id
        { event-id: event-id }
        (merge event-details { is-active: false })
      )
      (refresh-event-availability-status event-id)
      (ok true)
    )
  )
)

;; ORGANIZER VERIFICATION FUNCTIONS
(define-public (verify-event-organizer (event-id uint) (organizer-address principal))
  (match (get-event-by-id event-id)
    event-details
    (ok (is-eq (get organizer event-details) organizer-address))
    ERR-RESOURCE-NOT-FOUND
  )
)