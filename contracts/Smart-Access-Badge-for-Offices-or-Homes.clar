;; Smart Access Badge for Offices or Homes
;; Control entry using wallet-bound NFTs scanned via phone or NFC

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ACCESS_DENIED (err u104))
(define-constant ERR_BADGE_EXPIRED (err u105))
(define-constant ERR_LOCATION_LOCKED (err u106))
(define-constant ERR_TIME_RESTRICTED (err u107))

;; Data Variables
(define-data-var next-badge-id uint u1)
(define-data-var next-location-id uint u1)
(define-data-var contract-paused bool false)

;; Data Maps
(define-map badges
    uint
    {
        owner: principal,
        location-id: uint,
        access-level: uint,
        issued-at: uint,
        expires-at: uint,
        active: bool,
        metadata-uri: (string-ascii 256),
    }
)

(define-map locations
    uint
    {
        name: (string-ascii 64),
        admin: principal,
        required-access-level: uint,
        active: bool,
        time-restricted: bool,
        start-hour: uint,
        end-hour: uint,
        created-at: uint,
    }
)

(define-map access-logs
    {
        badge-id: uint,
        timestamp: uint,
    }
    {
        location-id: uint,
        success: bool,
        stacks-block-height: uint,
    }
)

(define-map user-badges
    principal
    (list 50 uint)
)
(define-map location-admins
    principal
    (list 20 uint)
)
(define-map emergency-override
    principal
    bool
)

;; NFT Definition
(define-non-fungible-token access-badge uint)

;; Read-only functions

(define-read-only (get-badge-info (badge-id uint))
    (map-get? badges badge-id)
)

(define-read-only (get-location-info (location-id uint))
    (map-get? locations location-id)
)

(define-read-only (get-user-badges (user principal))
    (default-to (list) (map-get? user-badges user))
)

(define-read-only (get-admin-locations (admin principal))
    (default-to (list) (map-get? location-admins admin))
)

(define-read-only (check-access-permission
        (badge-id uint)
        (location-id uint)
    )
    (ok (let (
            (badge-data (unwrap! (get-badge-info badge-id) ERR_NOT_FOUND))
            (location-data (unwrap! (get-location-info location-id) ERR_NOT_FOUND))
            (current-block stacks-block-height)
        )
        (and
            (get active badge-data)
            (get active location-data)
            (>= (get access-level badge-data)
                (get required-access-level location-data)
            )
            (> (get expires-at badge-data) current-block)
            (is-time-allowed location-id)
        )
    ))
)
(define-read-only (is-time-allowed (location-id uint))
    (match (get-location-info location-id)
        location-data (if (get time-restricted location-data)
            (let (
                    (current-time (mod
                        (unwrap-panic (get-stacks-block-info? time stacks-block-height))
                        u86400
                    ))
                    (current-hour (/ current-time u3600))
                    (start-hour (get start-hour location-data))
                    (end-hour (get end-hour location-data))
                )
                (if (< start-hour end-hour)
                    (and (>= current-hour start-hour) (< current-hour end-hour))
                    (or (>= current-hour start-hour) (< current-hour end-hour))
                )
            )
            true
        )
        false
    )
)

(define-read-only (get-access-log
        (badge-id uint)
        (timestamp uint)
    )
    (map-get? access-logs {
        badge-id: badge-id,
        timestamp: timestamp,
    })
)

(define-read-only (is-contract-owner (user principal))
    (is-eq user CONTRACT_OWNER)
)

(define-read-only (is-location-admin
        (user principal)
        (location-id uint)
    )
    (match (get-location-info location-id)
        location-data (is-eq user (get admin location-data))
        false
    )
)

;; Public functions
(define-public (create-location
        (name (string-ascii 64))
        (required-access-level uint)
        (time-restricted bool)
        (start-hour uint)
        (end-hour uint)
    )
    (let (
            (location-id (var-get next-location-id))
            (current-block burn-block-height)
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (> (len name) u0) ERR_INVALID_INPUT)
        (asserts! (<= required-access-level u10) ERR_INVALID_INPUT)
        (asserts!
            (if time-restricted
                (and (< start-hour u24) (< end-hour u24))
                true
            )
            ERR_INVALID_INPUT
        )
        (map-set locations location-id {
            name: name,
            admin: tx-sender,
            required-access-level: required-access-level,
            active: true,
            time-restricted: time-restricted,
            start-hour: start-hour,
            end-hour: end-hour,
            created-at: current-block,
        })
        (map-set location-admins tx-sender
            (unwrap!
                (as-max-len? (append (get-admin-locations tx-sender) location-id)
                    u20
                )
                ERR_INVALID_INPUT
            ))
        (var-set next-location-id (+ location-id u1))
        (ok location-id)
    )
)
(define-public (mint-badge
        (recipient principal)
        (location-id uint)
        (access-level uint)
        (duration-blocks uint)
        (metadata-uri (string-ascii 256))
    )
    (let (
            (badge-id (var-get next-badge-id))
            (current-block stacks-block-height)
            (expires-at (+ current-block duration-blocks))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or (is-contract-owner tx-sender) (is-location-admin tx-sender location-id))
            ERR_UNAUTHORIZED
        )
        (asserts! (is-some (get-location-info location-id)) ERR_NOT_FOUND)
        (asserts! (<= access-level u10) ERR_INVALID_INPUT)
        (asserts! (> duration-blocks u0) ERR_INVALID_INPUT)
        (try! (nft-mint? access-badge badge-id recipient))
        (map-set badges badge-id {
            owner: recipient,
            location-id: location-id,
            access-level: access-level,
            issued-at: current-block,
            expires-at: expires-at,
            active: true,
            metadata-uri: metadata-uri,
        })
        (map-set user-badges recipient
            (unwrap!
                (as-max-len? (append (get-user-badges recipient) badge-id) u50)
                ERR_INVALID_INPUT
            ))
        (var-set next-badge-id (+ badge-id u1))
        (ok badge-id)
    )
)

(define-public (request-access
        (badge-id uint)
        (location-id uint)
    )
    (let (
            (badge-data (unwrap! (get-badge-info badge-id) ERR_NOT_FOUND))
            (current-block stacks-block-height)
            (timestamp (unwrap-panic (get-stacks-block-info? time current-block)))
            (has-permission (unwrap-panic (check-access-permission badge-id location-id)))
            (is-emergency (default-to false (map-get? emergency-override tx-sender)))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (is-eq tx-sender (get owner badge-data)) ERR_UNAUTHORIZED)
        (asserts! (or has-permission is-emergency) ERR_ACCESS_DENIED)
        (map-set access-logs {
            badge-id: badge-id,
            timestamp: timestamp,
        } {
            location-id: location-id,
            success: true,
            stacks-block-height: current-block,
        })
        (ok {
            access-granted: true,
            timestamp: timestamp,
            stacks-block-height: current-block,
        })
    )
)
(define-public (revoke-badge (badge-id uint))
    (let ((badge-data (unwrap! (get-badge-info badge-id) ERR_NOT_FOUND)))
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or
                (is-contract-owner tx-sender)
                (is-location-admin tx-sender (get location-id badge-data))
                (is-eq tx-sender (get owner badge-data))
            )
            ERR_UNAUTHORIZED
        )
        (map-set badges badge-id (merge badge-data { active: false }))
        (ok true)
    )
)

(define-public (update-location-status
        (location-id uint)
        (active bool)
    )
    (let ((location-data (unwrap! (get-location-info location-id) ERR_NOT_FOUND)))
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or (is-contract-owner tx-sender) (is-location-admin tx-sender location-id))
            ERR_UNAUTHORIZED
        )
        (map-set locations location-id (merge location-data { active: active }))
        (ok true)
    )
)

(define-public (extend-badge-expiry
        (badge-id uint)
        (additional-blocks uint)
    )
    (let (
            (badge-data (unwrap! (get-badge-info badge-id) ERR_NOT_FOUND))
            (new-expiry (+ (get expires-at badge-data) additional-blocks))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or
                (is-contract-owner tx-sender)
                (is-location-admin tx-sender (get location-id badge-data))
            )
            ERR_UNAUTHORIZED
        )
        (asserts! (> additional-blocks u0) ERR_INVALID_INPUT)
        (map-set badges badge-id (merge badge-data { expires-at: new-expiry }))
        (ok new-expiry)
    )
)

(define-public (set-emergency-override
        (user principal)
        (enabled bool)
    )
    (begin
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (if enabled
            (map-set emergency-override user true)
            (map-delete emergency-override user)
        )
        (ok enabled)
    )
)

(define-public (pause-contract (paused bool))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (var-set contract-paused paused)
        (ok paused)
    )
)
