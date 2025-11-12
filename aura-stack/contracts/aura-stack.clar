;; Aura Stack - Enterprise Supply Chain Management
;; A blockchain-based system for batch tracking, compliance, and supply chain transparency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-batch-exists (err u104))

;; Data Variables
(define-data-var batch-counter uint u0)

;; Batch status types
(define-constant status-created u1)
(define-constant status-in-transit u2)
(define-constant status-delivered u3)
(define-constant status-recalled u4)
(define-constant status-verified u5)

;; Data Maps
(define-map batches
    { batch-id: uint }
    {
        product-id: (string-ascii 64),
        manufacturer: principal,
        created-at: uint,
        status: uint,
        current-holder: principal,
        temperature: int,
        location: (string-ascii 128),
        compliance-verified: bool,
        metadata-hash: (buff 32)
    }
)

(define-map batch-history
    { batch-id: uint, event-id: uint }
    {
        timestamp: uint,
        event-type: (string-ascii 32),
        actor: principal,
        location: (string-ascii 128),
        details: (string-ascii 256)
    }
)

(define-map batch-event-counter
    { batch-id: uint }
    { counter: uint }
)

(define-map compliance-templates
    { template-id: (string-ascii 32) }
    {
        name: (string-ascii 64),
        requirements: (string-ascii 256),
        active: bool
    }
)

(define-map authorized-verifiers
    { verifier: principal }
    { authorized: bool }
)

;; Read-only functions

(define-read-only (get-batch (batch-id uint))
    (map-get? batches { batch-id: batch-id })
)

(define-read-only (get-batch-event (batch-id uint) (event-id uint))
    (map-get? batch-history { batch-id: batch-id, event-id: event-id })
)

(define-read-only (get-batch-counter)
    (var-get batch-counter)
)

(define-read-only (get-event-counter (batch-id uint))
    (default-to { counter: u0 } (map-get? batch-event-counter { batch-id: batch-id }))
)

(define-read-only (is-authorized-verifier (verifier principal))
    (default-to false (get authorized (map-get? authorized-verifiers { verifier: verifier })))
)

(define-read-only (get-compliance-template (template-id (string-ascii 32)))
    (map-get? compliance-templates { template-id: template-id })
)

;; Private functions

(define-private (add-batch-event
    (batch-id uint)
    (event-type (string-ascii 32))
    (location (string-ascii 128))
    (details (string-ascii 256)))
    (let
        (
            (current-counter (get counter (get-event-counter batch-id)))
            (new-event-id (+ current-counter u1))
        )
        (map-set batch-history
            { batch-id: batch-id, event-id: new-event-id }
            {
                timestamp: block-height,
                event-type: event-type,
                actor: tx-sender,
                location: location,
                details: details
            }
        )
        (map-set batch-event-counter
            { batch-id: batch-id }
            { counter: new-event-id }
        )
        true
    )
)

;; Public functions

(define-public (create-batch 
    (product-id (string-ascii 64))
    (location (string-ascii 128))
    (temperature int)
    (metadata-hash (buff 32)))
    (let
        (
            (new-batch-id (+ (var-get batch-counter) u1))
        )
        (map-set batches
            { batch-id: new-batch-id }
            {
                product-id: product-id,
                manufacturer: tx-sender,
                created-at: block-height,
                status: status-created,
                current-holder: tx-sender,
                temperature: temperature,
                location: location,
                compliance-verified: false,
                metadata-hash: metadata-hash
            }
        )
        (map-set batch-event-counter
            { batch-id: new-batch-id }
            { counter: u0 }
        )
        (var-set batch-counter new-batch-id)
        (add-batch-event new-batch-id "CREATED" location "Batch created and initialized")
        (ok new-batch-id)
    )
)

(define-public (transfer-batch 
    (batch-id uint)
    (new-holder principal)
    (location (string-ascii 128)))
    (let
        (
            (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get current-holder batch)) err-unauthorized)
        (map-set batches
            { batch-id: batch-id }
            (merge batch {
                current-holder: new-holder,
                location: location,
                status: status-in-transit
            })
        )
        (add-batch-event batch-id "TRANSFERRED" location "Batch transferred to new holder")
        (ok true)
    )
)

(define-public (update-batch-status
    (batch-id uint)
    (new-status uint)
    (location (string-ascii 128)))
    (let
        (
            (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get current-holder batch)) err-unauthorized)
        (asserts! (<= new-status u5) err-invalid-status)
        (map-set batches
            { batch-id: batch-id }
            (merge batch {
                status: new-status,
                location: location
            })
        )
        (add-batch-event batch-id "STATUS_UPDATE" location "Batch status updated")
        (ok true)
    )
)

(define-public (update-temperature
    (batch-id uint)
    (temperature int)
    (location (string-ascii 128)))
    (let
        (
            (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get current-holder batch)) err-unauthorized)
        (map-set batches
            { batch-id: batch-id }
            (merge batch { temperature: temperature })
        )
        (add-batch-event batch-id "TEMPERATURE_UPDATE" location "Temperature reading recorded")
        (ok true)
    )
)

(define-public (verify-compliance
    (batch-id uint)
    (location (string-ascii 128)))
    (let
        (
            (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
        )
        (asserts! (is-authorized-verifier tx-sender) err-unauthorized)
        (map-set batches
            { batch-id: batch-id }
            (merge batch {
                compliance-verified: true,
                status: status-verified
            })
        )
        (add-batch-event batch-id "COMPLIANCE_VERIFIED" location "Compliance verification completed")
        (ok true)
    )
)

(define-public (recall-batch
    (batch-id uint)
    (location (string-ascii 128))
    (reason (string-ascii 256)))
    (let
        (
            (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get manufacturer batch)) err-unauthorized)
        (map-set batches
            { batch-id: batch-id }
            (merge batch { status: status-recalled })
        )
        (add-batch-event batch-id "RECALLED" location reason)
        (ok true)
    )
)

(define-public (add-compliance-template
    (template-id (string-ascii 32))
    (name (string-ascii 64))
    (requirements (string-ascii 256)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set compliance-templates
            { template-id: template-id }
            {
                name: name,
                requirements: requirements,
                active: true
            }
        )
        (ok true)
    )
)

(define-public (authorize-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-verifiers
            { verifier: verifier }
            { authorized: true }
        )
        (ok true)
    )
)

(define-public (revoke-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-verifiers
            { verifier: verifier }
            { authorized: false }
        )
        (ok true)
    )
)