;; Event Ticketing System Contract
;; A comprehensive ticket management system with anti-scalping measures and attendance verification

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-EVENT-NOT-FOUND (err u1002))
(define-constant ERR-TICKET-NOT-FOUND (err u1003))
(define-constant ERR-INVALID-PARAMETERS (err u1004))
(define-constant ERR-EVENT-ALREADY-STARTED (err u1005))
(define-constant ERR-EVENT-ENDED (err u1006))
(define-constant ERR-SOLD-OUT (err u1007))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u1008))
(define-constant ERR-TICKET-ALREADY-USED (err u1009))
(define-constant ERR-TRANSFER-RESTRICTED (err u1010))
(define-constant ERR-PRICE-TOO-HIGH (err u1011))
(define-constant ERR-TOO-MANY-TICKETS (err u1012))
(define-constant ERR-NOT-TICKET-OWNER (err u1013))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Maximum tickets per wallet (anti-scalping measure)
(define-constant MAX-TICKETS-PER-WALLET u10)

;; Maximum resale price multiplier (200% of original price)
(define-constant MAX-RESALE-MULTIPLIER u200)

;; Event data structure
(define-map events
  { event-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    organizer: principal,
    venue: (string-ascii 100),
    start-block: uint,
    end-block: uint,
    ticket-price: uint,
    max-tickets: uint,
    tickets-sold: uint,
    is-active: bool,
    transfer-restricted: bool
  }
)

;; Ticket data structure
(define-map tickets
  { ticket-id: uint }
  {
    event-id: uint,
    owner: principal,
    original-price: uint,
    purchase-block: uint,
    is-used: bool,
    is-transferable: bool
  }
)

;; User ticket count per event (for anti-scalping)
(define-map user-ticket-count
  { user: principal, event-id: uint }
  uint
)

;; Resale listings
(define-map resale-listings
  { ticket-id: uint }
  {
    seller: principal,
    price: uint,
    listed-block: uint
  }
)

;; Counter for unique IDs
(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)

;; Platform fee (in basis points, 250 = 2.5%)
(define-data-var platform-fee uint u250)

;; Get current event ID counter
(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

;; Get current ticket ID counter
(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

;; Get event details
(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

;; Get ticket details
(define-read-only (get-ticket (ticket-id uint))
  (map-get? tickets { ticket-id: ticket-id })
)

;; Get user ticket count for an event
(define-read-only (get-user-ticket-count (user principal) (event-id uint))
  (default-to u0 (map-get? user-ticket-count { user: user, event-id: event-id }))
)

;; Get resale listing
(define-read-only (get-resale-listing (ticket-id uint))
  (map-get? resale-listings { ticket-id: ticket-id })
)

;; Check if event is currently active for ticket sales
(define-read-only (is-event-active-for-sales (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (and
      (get is-active event-data)
      (< stacks-block-height (get start-block event-data))
      (< (get tickets-sold event-data) (get max-tickets event-data))
    )
    false
  )
)

;; Check if event has started
(define-read-only (has-event-started (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (>= stacks-block-height (get start-block event-data))
    false
  )
)

;; Check if event has ended
(define-read-only (has-event-ended (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (>= stacks-block-height (get end-block event-data))
    false
  )
)



;; Helper function to create multiple tickets for a specific buyer
(define-private (create-tickets-for-buyer (event-id uint) (quantity uint) (price uint) (buyer principal))
  (let
    (
      (start-ticket-id (var-get next-ticket-id))
    )
    ;; Update the counter first
    (var-set next-ticket-id (+ start-ticket-id quantity))

    ;; Create all tickets using fold
    (let
      (
        (result (fold create-ticket-fold
                      (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) ;; Support up to 10 tickets per transaction
                      {
                        event-id: event-id,
                        price: price,
                        buyer: buyer,
                        start-id: start-ticket-id,
                        quantity: quantity,
                        created: u0
                      }))
      )
      ;; Verify all tickets were created
      (if (is-eq (get created result) quantity)
        (ok true)
        (err u9999) ;; Should never happen with current logic
      )
    )
  )
)

;; Fold function to create individual tickets
(define-private (create-ticket-fold
  (index uint)
  (data {event-id: uint, price: uint, buyer: principal, start-id: uint, quantity: uint, created: uint})
)
  (if (< (get created data) (get quantity data))
    (let
      (
        (ticket-id (+ (get start-id data) (get created data)))
      )
      (map-set tickets
        { ticket-id: ticket-id }
        {
          event-id: (get event-id data),
          owner: (get buyer data),
          original-price: (get price data),
          purchase-block: stacks-block-height,
          is-used: false,
          is-transferable: true
        }
      )
      (merge data { created: (+ (get created data) u1) })
    )
    data
  )
)

;; Create a new event
(define-public (create-event
  (name (string-ascii 50))
  (description (string-ascii 200))
  (venue (string-ascii 100))
  (start-block uint)
  (end-block uint)
  (ticket-price uint)
  (max-tickets uint)
  (transfer-restricted bool)
)
  (let
    (
      (event-id (var-get next-event-id))
    )
    ;; Validate parameters
    (asserts! (> start-block stacks-block-height) ERR-INVALID-PARAMETERS)
    (asserts! (> end-block start-block) ERR-INVALID-PARAMETERS)
    (asserts! (> max-tickets u0) ERR-INVALID-PARAMETERS)
    (asserts! (> ticket-price u0) ERR-INVALID-PARAMETERS)

    ;; Create event
    (map-set events
      { event-id: event-id }
      {
        name: name,
        description: description,
        organizer: tx-sender,
        venue: venue,
        start-block: start-block,
        end-block: end-block,
        ticket-price: ticket-price,
        max-tickets: max-tickets,
        tickets-sold: u0,
        is-active: true,
        transfer-restricted: transfer-restricted
      }
    )

    ;; Increment event counter
    (var-set next-event-id (+ event-id u1))

    (print {
      event: "event-created",
      event-id: event-id,
      organizer: tx-sender,
      name: name
    })

    (ok event-id)
  )
)

;; Purchase tickets
(define-public (purchase-tickets (event-id uint) (quantity uint))
  (let
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND))
      (current-user-count (get-user-ticket-count tx-sender event-id))
      (total-cost (* (get ticket-price event-data) quantity))
      (platform-fee-amount (/ (* total-cost (var-get platform-fee)) u10000))
      (organizer-amount (- total-cost platform-fee-amount))
      (buyer tx-sender)
    )
    ;; Validate purchase
    (asserts! (is-event-active-for-sales event-id) ERR-EVENT-ALREADY-STARTED)
    (asserts! (> quantity u0) ERR-INVALID-PARAMETERS)
    (asserts! (<= quantity u10) ERR-TOO-MANY-TICKETS) ;; Max 10 tickets per transaction
    (asserts! (<= (+ current-user-count quantity) MAX-TICKETS-PER-WALLET) ERR-TOO-MANY-TICKETS)
    (asserts! (<= (+ (get tickets-sold event-data) quantity) (get max-tickets event-data)) ERR-SOLD-OUT)

    ;; Process payment
    (try! (stx-transfer? organizer-amount tx-sender (get organizer event-data)))
    (try! (stx-transfer? platform-fee-amount tx-sender CONTRACT-OWNER))

    ;; Create tickets
    (try! (create-tickets-for-buyer event-id quantity (get ticket-price event-data) buyer))

    ;; Update event sold count
    (map-set events
      { event-id: event-id }
      (merge event-data { tickets-sold: (+ (get tickets-sold event-data) quantity) })
    )

    ;; Update user ticket count
    (map-set user-ticket-count
      { user: buyer, event-id: event-id }
      (+ current-user-count quantity)
    )

    (print {
      event: "tickets-purchased",
      buyer: buyer,
      event-id: event-id,
      quantity: quantity,
      total-cost: total-cost
    })

    (ok quantity)
  )
)

;; List ticket for resale
(define-public (list-ticket-for-resale (ticket-id uint) (price uint))
  (let
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) ERR-EVENT-NOT-FOUND))
    )
    ;; Validate listing
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR-NOT-TICKET-OWNER)
    (asserts! (get is-transferable ticket-data) ERR-TRANSFER-RESTRICTED)
    (asserts! (not (get transfer-restricted event-data)) ERR-TRANSFER-RESTRICTED)
    (asserts! (not (get is-used ticket-data)) ERR-TICKET-ALREADY-USED)
    (asserts! (not (has-event-started (get event-id ticket-data))) ERR-EVENT-ALREADY-STARTED)

    ;; Anti-scalping: limit resale price
    (asserts! (<= price (* (get original-price ticket-data) (/ MAX-RESALE-MULTIPLIER u100))) ERR-PRICE-TOO-HIGH)

    ;; Create listing
    (map-set resale-listings
      { ticket-id: ticket-id }
      {
        seller: tx-sender,
        price: price,
        listed-block: stacks-block-height
      }
    )

    (print {
      event: "ticket-listed",
      ticket-id: ticket-id,
      seller: tx-sender,
      price: price
    })

    (ok true)
  )
)

;; Purchase ticket from resale
(define-public (purchase-resale-ticket (ticket-id uint))
  (let
    (
      (listing (unwrap! (map-get? resale-listings { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) ERR-EVENT-NOT-FOUND))
      (platform-fee-amount (/ (* (get price listing) (var-get platform-fee)) u10000))
      (seller-amount (- (get price listing) platform-fee-amount))
    )
    ;; Validate purchase
    (asserts! (not (has-event-started (get event-id ticket-data))) ERR-EVENT-ALREADY-STARTED)
    (asserts! (not (get is-used ticket-data)) ERR-TICKET-ALREADY-USED)

    ;; Process payment
    (try! (stx-transfer? seller-amount tx-sender (get seller listing)))
    (try! (stx-transfer? platform-fee-amount tx-sender CONTRACT-OWNER))

    ;; Transfer ticket ownership
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data { owner: tx-sender })
    )

    ;; Remove listing
    (map-delete resale-listings { ticket-id: ticket-id })

    ;; Update user ticket counts
    (let
      (
        (seller-count (get-user-ticket-count (get seller listing) (get event-id ticket-data)))
        (buyer-count (get-user-ticket-count tx-sender (get event-id ticket-data)))
      )
      (map-set user-ticket-count
        { user: (get seller listing), event-id: (get event-id ticket-data) }
        (- seller-count u1)
      )
      (map-set user-ticket-count
        { user: tx-sender, event-id: (get event-id ticket-data) }
        (+ buyer-count u1)
      )
    )

    (print {
      event: "resale-ticket-purchased",
      ticket-id: ticket-id,
      buyer: tx-sender,
      seller: (get seller listing),
      price: (get price listing)
    })

    (ok true)
  )
)

;; Cancel resale listing
(define-public (cancel-resale-listing (ticket-id uint))
  (let
    (
      (listing (unwrap! (map-get? resale-listings { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
    )
    (asserts! (is-eq (get seller listing) tx-sender) ERR-NOT-AUTHORIZED)

    (map-delete resale-listings { ticket-id: ticket-id })

    (print {
      event: "listing-cancelled",
      ticket-id: ticket-id,
      seller: tx-sender
    })

    (ok true)
  )
)

;; Verify and use ticket for attendance
(define-public (verify-attendance (ticket-id uint))
  (let
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) ERR-EVENT-NOT-FOUND))
    )
    ;; Only event organizer can verify attendance
    (asserts! (is-eq tx-sender (get organizer event-data)) ERR-NOT-AUTHORIZED)

    ;; Validate ticket
    (asserts! (not (get is-used ticket-data)) ERR-TICKET-ALREADY-USED)
    (asserts! (has-event-started (get event-id ticket-data)) ERR-EVENT-ALREADY-STARTED)
    (asserts! (not (has-event-ended (get event-id ticket-data))) ERR-EVENT-ENDED)

    ;; Mark ticket as used
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data { is-used: true, is-transferable: false })
    )

    ;; Remove any active listing
    (map-delete resale-listings { ticket-id: ticket-id })

    (print {
      event: "attendance-verified",
      ticket-id: ticket-id,
      attendee: (get owner ticket-data),
      event-id: (get event-id ticket-data)
    })

    (ok true)
  )
)

;; Transfer ticket directly (if transfers not restricted)
(define-public (transfer-ticket (ticket-id uint) (recipient principal))
  (let
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR-TICKET-NOT-FOUND))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) ERR-EVENT-NOT-FOUND))
    )
    ;; Validate transfer
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR-NOT-TICKET-OWNER)
    (asserts! (get is-transferable ticket-data) ERR-TRANSFER-RESTRICTED)
    (asserts! (not (get transfer-restricted event-data)) ERR-TRANSFER-RESTRICTED)
    (asserts! (not (get is-used ticket-data)) ERR-TICKET-ALREADY-USED)
    (asserts! (not (has-event-started (get event-id ticket-data))) ERR-EVENT-ALREADY-STARTED)

    ;; Transfer ownership
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data { owner: recipient })
    )

    ;; Update user ticket counts
    (let
      (
        (sender-count (get-user-ticket-count tx-sender (get event-id ticket-data)))
        (recipient-count (get-user-ticket-count recipient (get event-id ticket-data)))
      )
      (map-set user-ticket-count
        { user: tx-sender, event-id: (get event-id ticket-data) }
        (- sender-count u1)
      )
      (map-set user-ticket-count
        { user: recipient, event-id: (get event-id ticket-data) }
        (+ recipient-count u1)
      )
    )

    ;; Remove any active listing
    (map-delete resale-listings { ticket-id: ticket-id })

    (print {
      event: "ticket-transferred",
      ticket-id: ticket-id,
      from: tx-sender,
      to: recipient
    })

    (ok true)
  )
)

;; Update event status (organizer only)
(define-public (update-event-status (event-id uint) (is-active bool))
  (let
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get organizer event-data)) ERR-NOT-AUTHORIZED)

    (map-set events
      { event-id: event-id }
      (merge event-data { is-active: is-active })
    )

    (print {
      event: "event-status-updated",
      event-id: event-id,
      is-active: is-active
    })

    (ok true)
  )
)

;; Update platform fee (contract owner only)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee u1000) ERR-INVALID-PARAMETERS) ;; Max 10%

    (var-set platform-fee new-fee)

    (print {
      event: "platform-fee-updated",
      new-fee: new-fee
    })

    (ok true)
  )
)

;; Get platform fee
(define-read-only (get-platform-fee)
  (var-get platform-fee)
)
