
;; Basic Lawn Watering Schedule Contract
;; Manages neighborhood irrigation coordination to prevent water waste

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_TIME (err u402))
(define-constant ERR_SCHEDULE_CONFLICT (err u403))
(define-constant ERR_NOT_FOUND (err u404))

;; Data Variables
(define-data-var next-schedule-id uint u1)

;; Data Maps
(define-map schedules
    uint
    {
        owner: principal,
        start-block: uint,
        duration-blocks: uint,
        zone-id: uint,
        active: bool
    }
)

(define-map zone-schedules uint (list 10 uint))
(define-map user-schedules principal (list 10 uint))

;; Public Functions

(define-public (create-schedule (start-block uint) (duration-blocks uint) (zone-id uint))
    (let (
        (schedule-id (var-get next-schedule-id))
        (current-block stacks-block-height)
    )
        (asserts! (> start-block current-block) ERR_INVALID_TIME)
        (asserts! (> duration-blocks u0) ERR_INVALID_TIME)
        (asserts! (has-zone-conflict zone-id start-block (+ start-block duration-blocks)) ERR_SCHEDULE_CONFLICT)

        (map-set schedules schedule-id {
            owner: tx-sender,
            start-block: start-block,
            duration-blocks: duration-blocks,
            zone-id: zone-id,
            active: true
        })

        (map-set zone-schedules zone-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? zone-schedules zone-id)) schedule-id)
                u10)))

        (map-set user-schedules tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? user-schedules tx-sender)) schedule-id)
                u10)))

        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
    )
)

(define-public (cancel-schedule (schedule-id uint))
    (let ((schedule (unwrap! (map-get? schedules schedule-id) ERR_NOT_FOUND)))
        (asserts! (is-eq (get owner schedule) tx-sender) ERR_UNAUTHORIZED)
        (map-set schedules schedule-id (merge schedule { active: false }))
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-schedule (schedule-id uint))
    (map-get? schedules schedule-id)
)

(define-read-only (get-zone-schedules (zone-id uint))
    (default-to (list) (map-get? zone-schedules zone-id))
)

(define-read-only (get-user-schedules (user principal))
    (default-to (list) (map-get? user-schedules user))
)

(define-read-only (is-zone-available (zone-id uint) (start-block uint) (end-block uint))
    (has-zone-conflict zone-id start-block end-block)
)

;; Private Functions

(define-private (has-zone-conflict (zone-id uint) (start-block uint) (end-block uint))
    (let ((zone-schedule-ids (get-zone-schedules zone-id))
          (result (fold check-conflict zone-schedule-ids { conflict: none, start: start-block, end: end-block })))
        (is-none (get conflict result))
    )
)

(define-private (check-conflict (schedule-id uint) (acc { conflict: (optional uint), start: uint, end: uint }))
    (if (is-some (get conflict acc))
        acc
        (let ((schedule-opt (get-schedule schedule-id)))
            (match schedule-opt
                schedule (if (and (get active schedule)
                                (< (get start-block schedule) (get end acc))
                                (> (+ (get start-block schedule) (get duration-blocks schedule)) (get start acc)))
                           { conflict: (some schedule-id), start: (get start acc), end: (get end acc) }
                           acc)
                acc
            )
        )
    )
)
