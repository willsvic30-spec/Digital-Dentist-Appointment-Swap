
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_APPOINTMENT_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_CLAIMED (err u102))
(define-constant ERR_INVALID_SWAP (err u103))

(define-data-var next-appointment-id uint u1)

(define-map appointments
    { appointment-id: uint }
    {
        provider: principal,
        patient: principal,
        appointment-time: uint,
        appointment-type: (string-ascii 50),
        status: (string-ascii 20),
        posted-at: uint
    }
)

(define-map swap-requests
    { appointment-id: uint, requester: principal }
    {
        offered-appointment-id: uint,
        requested-at: uint,
        status: (string-ascii 20)
    }
)

(define-public (post-appointment (provider principal) (appointment-time uint) (appointment-type (string-ascii 50)))
    (let ((appointment-id (var-get next-appointment-id)))
        (map-set appointments
            { appointment-id: appointment-id }
            {
                provider: provider,
                patient: tx-sender,
                appointment-time: appointment-time,
                appointment-type: appointment-type,
                status: "available",
                posted-at: stacks-block-height
            }
        )
        (var-set next-appointment-id (+ appointment-id u1))
        (ok appointment-id)
    )
)

(define-public (request-swap (target-appointment-id uint) (offered-appointment-id uint))
    (let (
        (target-appointment (unwrap! (map-get? appointments { appointment-id: target-appointment-id }) ERR_APPOINTMENT_NOT_FOUND))
        (offered-appointment (unwrap! (map-get? appointments { appointment-id: offered-appointment-id }) ERR_APPOINTMENT_NOT_FOUND))
    )
        (asserts! (is-eq (get patient offered-appointment) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status target-appointment) "available") ERR_ALREADY_CLAIMED)
        (asserts! (is-eq (get status offered-appointment) "available") ERR_INVALID_SWAP)

        (map-set swap-requests
            { appointment-id: target-appointment-id, requester: tx-sender }
            {
                offered-appointment-id: offered-appointment-id,
                requested-at: stacks-block-height,
                status: "pending"
            }
        )
        (ok true)
    )
)

(define-public (approve-swap (appointment-id uint) (requester principal))
    (let (
        (appointment (unwrap! (map-get? appointments { appointment-id: appointment-id }) ERR_APPOINTMENT_NOT_FOUND))
        (swap-request (unwrap! (map-get? swap-requests { appointment-id: appointment-id, requester: requester }) ERR_APPOINTMENT_NOT_FOUND))
        (offered-appointment (unwrap! (map-get? appointments { appointment-id: (get offered-appointment-id swap-request) }) ERR_APPOINTMENT_NOT_FOUND))
    )
        (asserts! (is-eq (get patient appointment) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status swap-request) "pending") ERR_INVALID_SWAP)

        ;; Update appointments
        (map-set appointments
            { appointment-id: appointment-id }
            (merge appointment { patient: requester, status: "confirmed" })
        )
        (map-set appointments
            { appointment-id: (get offered-appointment-id swap-request) }
            (merge offered-appointment { patient: tx-sender, status: "confirmed" })
        )

        ;; Update swap request
        (map-set swap-requests
            { appointment-id: appointment-id, requester: requester }
            (merge swap-request { status: "completed" })
        )
        (ok true)
    )
)

(define-read-only (get-appointment (appointment-id uint))
    (map-get? appointments { appointment-id: appointment-id })
)

(define-read-only (get-swap-request (appointment-id uint) (requester principal))
    (map-get? swap-requests { appointment-id: appointment-id, requester: requester })
)

---

;; contracts/insurance-verifier.clar
(define-constant ERR_INVALID_INSURANCE (err u201))
(define-constant ERR_VERIFICATION_FAILED (err u202))

(define-map insurance-info
    { patient: principal }
    {
        provider: (string-ascii 100),
        policy-number: (string-ascii 50),
        verified: bool,
        verified-at: uint
    }
)

(define-map provider-networks
    { provider: principal, insurance: (string-ascii 100) }
    { accepted: bool }
)

(define-public (register-insurance (provider (string-ascii 100)) (policy-number (string-ascii 50)))
    (begin
        (map-set insurance-info
            { patient: tx-sender }
            {
                provider: provider,
                policy-number: policy-number,
                verified: false,
                verified-at: u0
            }
        )
        (ok true)
    )
)

(define-public (verify-insurance (patient principal))
    (let ((insurance (unwrap! (map-get? insurance-info { patient: patient }) ERR_INVALID_INSURANCE)))
        (map-set insurance-info
            { patient: patient }
            (merge insurance { verified: true, verified-at: stacks-block-height })
        )
        (ok true)
    )
)

(define-public (set-network-acceptance (insurance (string-ascii 100)) (accepted bool))
    (begin
        (map-set provider-networks
            { provider: tx-sender, insurance: insurance }
            { accepted: accepted }
        )
        (ok true)
    )
)

(define-read-only (check-insurance-compatibility (patient principal) (provider principal))
    (match (map-get? insurance-info { patient: patient })
        insurance-data
        (match (map-get? provider-networks { provider: provider, insurance: (get provider insurance-data) })
            network-data
            (and (get verified insurance-data) (get accepted network-data))
            false
        )
        false
    )
)

(define-read-only (get-insurance-info (patient principal))
    (map-get? insurance-info { patient: patient })
)
