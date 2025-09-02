;; Farmers Cooperative Management Contract
;; A comprehensive platform for shared resource management, equipment scheduling, 
;; cost sharing, bulk purchasing coordination, and profit distribution

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u104))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))
(define-constant ERR-PURCHASE-NOT-FOUND (err u107))
(define-constant ERR-ALREADY-PARTICIPATED (err u108))
(define-constant ERR-INVALID-DATE (err u109))
(define-constant ERR-BOOKING-NOT-FOUND (err u110))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map members
    { member: principal }
    {
        balance: uint,
        total-contributions: uint,
        join-date: uint,
        active: bool
    }
)

(define-map equipment
    { equipment-id: uint }
    {
        name: (string-ascii 50),
        daily-rate: uint,
        available: bool,
        owner: principal
    }
)

(define-map equipment-bookings
    { booking-id: uint }
    {
        equipment-id: uint,
        renter: principal,
        start-date: uint,
        end-date: uint,
        total-cost: uint,
        active: bool
    }
)

(define-map bulk-purchases
    { purchase-id: uint }
    {
        item-name: (string-ascii 50),
        total-cost: uint,
        cost-per-unit: uint,
        target-participants: uint,
        current-participants: uint,
        deadline: uint,
        active: bool,
        coordinator: principal
    }
)

(define-map purchase-participants
    { purchase-id: uint, participant: principal }
    {
        units-requested: uint,
        amount-contributed: uint
    }
)

;; Global variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-purchase-id uint u1)
(define-data-var total-cooperative-fund uint u0)

;; Read-only functions
(define-read-only (get-member-info (member principal))
    (map-get? members { member: member })
)

(define-read-only (get-equipment-info (equipment-id uint))
    (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-booking-info (booking-id uint))
    (map-get? equipment-bookings { booking-id: booking-id })
)

(define-read-only (get-purchase-info (purchase-id uint))
    (map-get? bulk-purchases { purchase-id: purchase-id })
)

(define-read-only (get-cooperative-fund)
    (var-get total-cooperative-fund)
)

(define-read-only (is-member (user principal))
    (match (map-get? members { member: user })
        member-data (get active member-data)
        false
    )
)

;; Private functions
(define-private (calculate-profit-share (member principal) (total-profit uint))
    (match (map-get? members { member: member })
        member-data 
            (let ((member-contribution (get total-contributions member-data))
                  (total-fund (var-get total-cooperative-fund)))
                (if (> total-fund u0)
                    (/ (* total-profit member-contribution) total-fund)
                    u0
                )
            )
        u0
    )
)

;; Public functions

;; Member management
(define-public (join-cooperative)
    (let ((member tx-sender))
        (if (is-some (map-get? members { member: member }))
            ERR-ALREADY-MEMBER
            (begin
                (map-set members
                    { member: member }
                    {
                        balance: u0,
                        total-contributions: u0,
                        join-date: stacks-block-height,
                        active: true
                    }
                )
                (ok "Successfully joined cooperative")
            )
        )
    )
)

(define-public (contribute-funds (amount uint))
    (let ((member tx-sender))
        (if (not (is-member member))
            ERR-NOT-MEMBER
            (if (<= amount u0)
                ERR-INVALID-AMOUNT
                (match (map-get? members { member: member })
                    member-data
                        (begin
                            (map-set members
                                { member: member }
                                (merge member-data {
                                    balance: (+ (get balance member-data) amount),
                                    total-contributions: (+ (get total-contributions member-data) amount)
                                })
                            )
                            (var-set total-cooperative-fund (+ (var-get total-cooperative-fund) amount))
                            (ok "Funds contributed successfully")
                        )
                    ERR-NOT-MEMBER
                )
            )
        )
    )
)

;; Equipment management
(define-public (register-equipment (name (string-ascii 50)) (daily-rate uint))
    (let ((equipment-id (var-get next-equipment-id))
          (member tx-sender))
        (if (not (is-member member))
            ERR-NOT-MEMBER
            (begin
                (map-set equipment
                    { equipment-id: equipment-id }
                    {
                        name: name,
                        daily-rate: daily-rate,
                        available: true,
                        owner: member
                    }
                )
                (var-set next-equipment-id (+ equipment-id u1))
                (ok equipment-id)
            )
        )
    )
)

(define-public (book-equipment (equipment-id uint) (start-date uint) (end-date uint))
    (let ((booking-id (var-get next-booking-id))
          (renter tx-sender))
        (if (not (is-member renter))
            ERR-NOT-MEMBER
            (match (map-get? equipment { equipment-id: equipment-id })
                equipment-data
                    (if (not (get available equipment-data))
                        ERR-EQUIPMENT-UNAVAILABLE
                        (if (>= start-date end-date)
                            ERR-INVALID-DATE
                            (let ((days (- end-date start-date))
                                  (total-cost (* days (get daily-rate equipment-data))))
                                (match (map-get? members { member: renter })
                                    member-data
                                        (if (< (get balance member-data) total-cost)
                                            ERR-INSUFFICIENT-BALANCE
                                            (begin
                                                ;; Update member balance
                                                (map-set members
                                                    { member: renter }
                                                    (merge member-data {
                                                        balance: (- (get balance member-data) total-cost)
                                                    })
                                                )
                                                ;; Create booking
                                                (map-set equipment-bookings
                                                    { booking-id: booking-id }
                                                    {
                                                        equipment-id: equipment-id,
                                                        renter: renter,
                                                        start-date: start-date,
                                                        end-date: end-date,
                                                        total-cost: total-cost,
                                                        active: true
                                                    }
                                                )
                                                ;; Mark equipment as unavailable
                                                (map-set equipment
                                                    { equipment-id: equipment-id }
                                                    (merge equipment-data { available: false })
                                                )
                                                (var-set next-booking-id (+ booking-id u1))
                                                (ok booking-id)
                                            )
                                        )
                                    ERR-NOT-MEMBER
                                )
                            )
                        )
                    )
                ERR-EQUIPMENT-NOT-FOUND
            )
        )
    )
)

(define-public (return-equipment (booking-id uint))
    (match (map-get? equipment-bookings { booking-id: booking-id })
        booking-data
            (if (not (is-eq tx-sender (get renter booking-data)))
                ERR-UNAUTHORIZED
                (let ((equipment-id (get equipment-id booking-data)))
                    (match (map-get? equipment { equipment-id: equipment-id })
                        equipment-data
                            (begin
                                ;; Mark equipment as available
                                (map-set equipment
                                    { equipment-id: equipment-id }
                                    (merge equipment-data { available: true })
                                )
                                ;; Mark booking as inactive
                                (map-set equipment-bookings
                                    { booking-id: booking-id }
                                    (merge booking-data { active: false })
                                )
                                (ok "Equipment returned successfully")
                            )
                        ERR-EQUIPMENT-NOT-FOUND
                    )
                )
            )
        ERR-BOOKING-NOT-FOUND
    )
)

;; Bulk purchasing
(define-public (create-bulk-purchase (item-name (string-ascii 50)) (total-cost uint) (cost-per-unit uint) (target-participants uint) (deadline uint))
    (let ((purchase-id (var-get next-purchase-id))
          (coordinator tx-sender))
        (if (not (is-member coordinator))
            ERR-NOT-MEMBER
            (begin
                (map-set bulk-purchases
                    { purchase-id: purchase-id }
                    {
                        item-name: item-name,
                        total-cost: total-cost,
                        cost-per-unit: cost-per-unit,
                        target-participants: target-participants,
                        current-participants: u0,
                        deadline: deadline,
                        active: true,
                        coordinator: coordinator
                    }
                )
                (var-set next-purchase-id (+ purchase-id u1))
                (ok purchase-id)
            )
        )
    )
)

(define-public (join-bulk-purchase (purchase-id uint) (units-requested uint))
    (let ((participant tx-sender))
        (if (not (is-member participant))
            ERR-NOT-MEMBER
            (if (is-some (map-get? purchase-participants { purchase-id: purchase-id, participant: participant }))
                ERR-ALREADY-PARTICIPATED
                (match (map-get? bulk-purchases { purchase-id: purchase-id })
                    purchase-data
                        (if (not (get active purchase-data))
                            ERR-PURCHASE-NOT-FOUND
                            (let ((amount-needed (* units-requested (get cost-per-unit purchase-data))))
                                (match (map-get? members { member: participant })
                                    member-data
                                        (if (< (get balance member-data) amount-needed)
                                            ERR-INSUFFICIENT-BALANCE
                                            (begin
                                                ;; Update member balance
                                                (map-set members
                                                    { member: participant }
                                                    (merge member-data {
                                                        balance: (- (get balance member-data) amount-needed)
                                                    })
                                                )
                                                ;; Add participant
                                                (map-set purchase-participants
                                                    { purchase-id: purchase-id, participant: participant }
                                                    {
                                                        units-requested: units-requested,
                                                        amount-contributed: amount-needed
                                                    }
                                                )
                                                ;; Update purchase participants count
                                                (map-set bulk-purchases
                                                    { purchase-id: purchase-id }
                                                    (merge purchase-data {
                                                        current-participants: (+ (get current-participants purchase-data) u1)
                                                    })
                                                )
                                                (ok "Successfully joined bulk purchase")
                                            )
                                        )
                                    ERR-NOT-MEMBER
                                )
                            )
                        )
                    ERR-PURCHASE-NOT-FOUND
                )
            )
        )
    )
)

;; Profit distribution
(define-public (distribute-profits (total-profit uint))
    (if (not (is-eq tx-sender CONTRACT-OWNER))
        ERR-UNAUTHORIZED
        (begin
            (var-set total-cooperative-fund (+ (var-get total-cooperative-fund) total-profit))
            (ok "Profits added to cooperative fund")
        )
    )
)

(define-public (claim-profit-share (total-profit uint))
    (let ((member tx-sender))
        (if (not (is-member member))
            ERR-NOT-MEMBER
            (let ((profit-share (calculate-profit-share member total-profit)))
                (match (map-get? members { member: member })
                    member-data
                        (begin
                            (map-set members
                                { member: member }
                                (merge member-data {
                                    balance: (+ (get balance member-data) profit-share)
                                })
                            )
                            (ok profit-share)
                        )
                    ERR-NOT-MEMBER
                )
            )
        )
    )
)
