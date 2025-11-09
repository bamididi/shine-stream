;; ShineStream - Blockchain-Powered Recall Orchestration Platform
;; Smart Contract for Product Safety Management and Recall Coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

;; Recall Severity Levels
(define-constant severity-low u1)
(define-constant severity-medium u2)
(define-constant severity-high u3)
(define-constant severity-critical u4)

;; Recall Status
(define-constant status-pending u1)
(define-constant status-active u2)
(define-constant status-resolved u3)
(define-constant status-closed u4)

;; Data Variables
(define-data-var recall-counter uint u0)
(define-data-var product-counter uint u0)

;; Data Maps

;; Product Registry
(define-map products
    { product-id: uint }
    {
        manufacturer: principal,
        product-name: (string-ascii 100),
        batch-number: (string-ascii 50),
        manufacturing-date: uint,
        risk-score: uint,
        is-active: bool,
        component-hash: (string-ascii 64)
    }
)

;; Recall Records
(define-map recalls
    { recall-id: uint }
    {
        product-id: uint,
        initiator: principal,
        severity: uint,
        status: uint,
        reason: (string-ascii 256),
        initiated-at: uint,
        resolved-at: uint,
        affected-units: uint,
        compliance-reported: bool
    }
)

;; Stakeholder Registry
(define-map stakeholders
    { stakeholder: principal }
    {
        role: (string-ascii 50),
        is-authorized: bool,
        notification-count: uint
    }
)

;; Product Risk Scores (tracking real-time risk)
(define-map product-risk-tracking
    { product-id: uint }
    {
        current-risk: uint,
        last-updated: uint,
        sensor-data-hash: (string-ascii 64),
        anomaly-detected: bool
    }
)

;; Recall Notifications
(define-map recall-notifications
    { recall-id: uint, stakeholder: principal }
    {
        notified-at: uint,
        acknowledged: bool,
        action-taken: bool
    }
)

;; Inventory Quarantine Status
(define-map quarantine-status
    { product-id: uint, location: principal }
    {
        is-quarantined: bool,
        quarantined-at: uint,
        units-affected: uint
    }
)

;; Read-only functions

(define-read-only (get-product (product-id uint))
    (map-get? products { product-id: product-id })
)

(define-read-only (get-recall (recall-id uint))
    (map-get? recalls { recall-id: recall-id })
)

(define-read-only (get-stakeholder (stakeholder principal))
    (map-get? stakeholders { stakeholder: stakeholder })
)

(define-read-only (get-product-risk (product-id uint))
    (map-get? product-risk-tracking { product-id: product-id })
)

(define-read-only (get-quarantine-status (product-id uint) (location principal))
    (map-get? quarantine-status { product-id: product-id, location: location })
)

(define-read-only (get-notification-status (recall-id uint) (stakeholder principal))
    (map-get? recall-notifications { recall-id: recall-id, stakeholder: stakeholder })
)

(define-read-only (get-recall-counter)
    (ok (var-get recall-counter))
)

(define-read-only (get-product-counter)
    (ok (var-get product-counter))
)

;; Public functions

;; Register a new product
(define-public (register-product 
    (product-name (string-ascii 100))
    (batch-number (string-ascii 50))
    (manufacturing-date uint)
    (component-hash (string-ascii 64)))
    (let
        (
            (new-product-id (+ (var-get product-counter) u1))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set products
            { product-id: new-product-id }
            {
                manufacturer: tx-sender,
                product-name: product-name,
                batch-number: batch-number,
                manufacturing-date: manufacturing-date,
                risk-score: u0,
                is-active: true,
                component-hash: component-hash
            }
        )
        (map-set product-risk-tracking
            { product-id: new-product-id }
            {
                current-risk: u0,
                last-updated: block-height,
                sensor-data-hash: "",
                anomaly-detected: false
            }
        )
        (var-set product-counter new-product-id)
        (ok new-product-id)
    )
)

;; Register stakeholder
(define-public (register-stakeholder (stakeholder principal) (role (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set stakeholders
            { stakeholder: stakeholder }
            {
                role: role,
                is-authorized: true,
                notification-count: u0
            }
        )
        (ok true)
    )
)

;; Update product risk score (automated from IoT/ML data feeds)
(define-public (update-risk-score 
    (product-id uint)
    (new-risk-score uint)
    (sensor-data-hash (string-ascii 64))
    (anomaly bool))
    (let
        (
            (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set product-risk-tracking
            { product-id: product-id }
            {
                current-risk: new-risk-score,
                last-updated: block-height,
                sensor-data-hash: sensor-data-hash,
                anomaly-detected: anomaly
            }
        )
        (map-set products
            { product-id: product-id }
            (merge product { risk-score: new-risk-score })
        )
        (ok true)
    )
)

;; Initiate recall
(define-public (initiate-recall
    (product-id uint)
    (severity uint)
    (reason (string-ascii 256))
    (affected-units uint))
    (let
        (
            (new-recall-id (+ (var-get recall-counter) u1))
            (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (asserts! (and (>= severity severity-low) (<= severity severity-critical)) err-invalid-status)
        (map-set recalls
            { recall-id: new-recall-id }
            {
                product-id: product-id,
                initiator: tx-sender,
                severity: severity,
                status: status-active,
                reason: reason,
                initiated-at: block-height,
                resolved-at: u0,
                affected-units: affected-units,
                compliance-reported: false
            }
        )
        (var-set recall-counter new-recall-id)
        (ok new-recall-id)
    )
)

;; Quarantine inventory
(define-public (quarantine-inventory
    (product-id uint)
    (location principal)
    (units uint))
    (begin
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set quarantine-status
            { product-id: product-id, location: location }
            {
                is-quarantined: true,
                quarantined-at: block-height,
                units-affected: units
            }
        )
        (ok true)
    )
)

;; Release quarantined inventory
(define-public (release-quarantine
    (product-id uint)
    (location principal))
    (let
        (
            (quarantine (unwrap! (map-get? quarantine-status 
                { product-id: product-id, location: location }) err-not-found))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set quarantine-status
            { product-id: product-id, location: location }
            (merge quarantine { is-quarantined: false })
        )
        (ok true)
    )
)

;; Notify stakeholder about recall
(define-public (notify-stakeholder
    (recall-id uint)
    (stakeholder principal))
    (begin
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set recall-notifications
            { recall-id: recall-id, stakeholder: stakeholder }
            {
                notified-at: block-height,
                acknowledged: false,
                action-taken: false
            }
        )
        (ok true)
    )
)

;; Acknowledge recall notification
(define-public (acknowledge-recall (recall-id uint))
    (let
        (
            (notification (unwrap! (map-get? recall-notifications 
                { recall-id: recall-id, stakeholder: tx-sender }) err-not-found))
        )
        (map-set recall-notifications
            { recall-id: recall-id, stakeholder: tx-sender }
            (merge notification { acknowledged: true })
        )
        (ok true)
    )
)

;; Mark recall action taken
(define-public (mark-action-taken (recall-id uint))
    (let
        (
            (notification (unwrap! (map-get? recall-notifications 
                { recall-id: recall-id, stakeholder: tx-sender }) err-not-found))
        )
        (asserts! (get acknowledged notification) err-invalid-status)
        (map-set recall-notifications
            { recall-id: recall-id, stakeholder: tx-sender }
            (merge notification { action-taken: true })
        )
        (ok true)
    )
)

;; Update recall status
(define-public (update-recall-status
    (recall-id uint)
    (new-status uint))
    (let
        (
            (recall (unwrap! (map-get? recalls { recall-id: recall-id }) err-not-found))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (asserts! (and (>= new-status status-pending) (<= new-status status-closed)) err-invalid-status)
        (map-set recalls
            { recall-id: recall-id }
            (merge recall { 
                status: new-status,
                resolved-at: (if (is-eq new-status status-resolved) block-height (get resolved-at recall))
            })
        )
        (ok true)
    )
)

;; Report compliance to regulatory body
(define-public (report-compliance (recall-id uint))
    (let
        (
            (recall (unwrap! (map-get? recalls { recall-id: recall-id }) err-not-found))
        )
        (asserts! (is-authorized-stakeholder tx-sender) err-unauthorized)
        (map-set recalls
            { recall-id: recall-id }
            (merge recall { compliance-reported: true })
        )
        (ok true)
    )
)

;; Private functions

(define-private (is-authorized-stakeholder (stakeholder principal))
    (match (map-get? stakeholders { stakeholder: stakeholder })
        stakeholder-data (get is-authorized stakeholder-data)
        false
    )
)