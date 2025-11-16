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
(define-constant ERR_RATE_LIMITED (err u108))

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

(define-map badge-transfers
    {
        badge-id: uint,
        transfer-id: uint,
    }
    {
        from-owner: principal,
        to-owner: principal,
        initiated-at: uint,
        completed-at: uint,
        transfer-reason: (string-ascii 128),
    }
)

(define-data-var next-transfer-id uint u1)

(define-map rate-limit-config
    uint
    {
        enabled: bool,
        max-requests: uint,
        time-window-blocks: uint,
        cooldown-blocks: uint,
    }
)

(define-map badge-access-tracking
    {
        badge-id: uint,
        location-id: uint,
    }
    {
        last-access-block: uint,
        request-count: uint,
        window-start-block: uint,
    }
)

(define-map rate-limit-violations
    {
        badge-id: uint,
        location-id: uint,
        timestamp: uint,
    }
    {
        attempted-block: uint,
        violation-type: (string-ascii 32),
    }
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

(define-read-only (get-badge-transfer-history
        (badge-id uint)
        (transfer-id uint)
    )
    (map-get? badge-transfers {
        badge-id: badge-id,
        transfer-id: transfer-id,
    })
)

(define-read-only (can-transfer-badge
        (badge-id uint)
        (from-user principal)
    )
    (match (get-badge-info badge-id)
        badge-data (and
            (is-eq (get owner badge-data) from-user)
            (get active badge-data)
            (> (get expires-at badge-data) stacks-block-height)
        )
        false
    )
)

(define-read-only (get-rate-limit-config (location-id uint))
    (default-to {
        enabled: false,
        max-requests: u10,
        time-window-blocks: u144,
        cooldown-blocks: u6,
    }
        (map-get? rate-limit-config location-id)
    )
)

(define-read-only (get-badge-access-tracking
        (badge-id uint)
        (location-id uint)
    )
    (map-get? badge-access-tracking {
        badge-id: badge-id,
        location-id: location-id,
    })
)

(define-read-only (check-rate-limit
        (badge-id uint)
        (location-id uint)
        (current-block uint)
    )
    (let (
            (config (get-rate-limit-config location-id))
            (tracking (get-badge-access-tracking badge-id location-id))
        )
        (if (not (get enabled config))
            (ok true)
            (match tracking
                tracking-data (let (
                        (blocks-since-last (- current-block (get last-access-block tracking-data)))
                        (blocks-since-window (- current-block (get window-start-block tracking-data)))
                        (cooldown-passed (>= blocks-since-last (get cooldown-blocks config)))
                        (window-expired (>= blocks-since-window (get time-window-blocks config)))
                    )
                    (if (not cooldown-passed)
                        (err "cooldown")
                        (if window-expired
                            (ok true)
                            (if (< (get request-count tracking-data)
                                    (get max-requests config)
                                )
                                (ok true)
                                (err "max-requests")
                            )
                        )
                    )
                )
                (ok true)
            )
        )
    )
)

(define-private (is-valid-badge-for-location
        (badge-id uint)
        (location-id uint)
    )
    (match (get-badge-info badge-id)
        badge-data (and
            (get active badge-data)
            (is-eq (get location-id badge-data) location-id)
            (> (get expires-at badge-data) stacks-block-height)
        )
        false
    )
)

(define-private (check-single-badge
        (badge-id uint)
        (state {
            location-id: uint,
            found: bool,
        })
    )
    (if (get found state)
        state
        (if (is-valid-badge-for-location badge-id (get location-id state))
            (merge state { found: true })
            state
        )
    )
)

(define-private (check-badges-for-location
        (badge-list (list 50 uint))
        (location-id uint)
    )
    (get found
        (fold check-single-badge badge-list {
            location-id: location-id,
            found: false,
        })
    )
)

(define-read-only (has-valid-badge-for-location
        (user principal)
        (location-id uint)
    )
    (let ((user-badge-list (get-user-badges user)))
        (check-badges-for-location user-badge-list location-id)
    )
)

(define-private (build-badge-summary (badge-id uint))
    (match (get-badge-info badge-id)
        badge-data
        {
            badge-id: badge-id,
            location-id: (get location-id badge-data),
            access-level: (get access-level badge-data),
            active: (get active badge-data),
            expires-at: (get expires-at badge-data),
        }
        {
            badge-id: badge-id,
            location-id: u0,
            access-level: u0,
            active: false,
            expires-at: u0,
        }
    )
)

(define-read-only (get-user-access-summary (user principal))
    {
        user: user,
        badges: (map build-badge-summary (get-user-badges user)),
    }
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
            (rate-limit-check (check-rate-limit badge-id location-id current-block))
            (config (get-rate-limit-config location-id))
            (tracking (get-badge-access-tracking badge-id location-id))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (is-eq tx-sender (get owner badge-data)) ERR_UNAUTHORIZED)
        (asserts! (or has-permission is-emergency) ERR_ACCESS_DENIED)
        (if (is-ok rate-limit-check)
            true
            (begin
                (map-set rate-limit-violations {
                    badge-id: badge-id,
                    location-id: location-id,
                    timestamp: timestamp,
                } {
                    attempted-block: current-block,
                    violation-type: (unwrap-err! rate-limit-check ERR_RATE_LIMITED),
                })
                (asserts! false ERR_RATE_LIMITED)
            )
        )
        (match tracking
            tracking-data (let (
                    (blocks-since-window (- current-block (get window-start-block tracking-data)))
                    (window-expired (>= blocks-since-window (get time-window-blocks config)))
                    (new-count (if window-expired
                        u1
                        (+ (get request-count tracking-data) u1)
                    ))
                    (new-window-start (if window-expired
                        current-block
                        (get window-start-block tracking-data)
                    ))
                )
                (map-set badge-access-tracking {
                    badge-id: badge-id,
                    location-id: location-id,
                } {
                    last-access-block: current-block,
                    request-count: new-count,
                    window-start-block: new-window-start,
                })
            )
            (map-set badge-access-tracking {
                badge-id: badge-id,
                location-id: location-id,
            } {
                last-access-block: current-block,
                request-count: u1,
                window-start-block: current-block,
            })
        )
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

(define-private (update-user-badge-ownership
        (old-owner principal)
        (new-owner principal)
        (badge-id uint)
    )
    (let ((new-owner-badges (get-user-badges new-owner)))
        (map-set user-badges new-owner
            (unwrap! (as-max-len? (append new-owner-badges badge-id) u50)
                ERR_INVALID_INPUT
            ))
        (ok true)
    )
)

(define-public (transfer-badge
        (badge-id uint)
        (to-user principal)
        (transfer-reason (string-ascii 128))
    )
    (let (
            (badge-data (unwrap! (get-badge-info badge-id) ERR_NOT_FOUND))
            (transfer-id (var-get next-transfer-id))
            (current-block stacks-block-height)
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (can-transfer-badge badge-id tx-sender) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq tx-sender to-user)) ERR_INVALID_INPUT)
        (asserts! (> (len transfer-reason) u0) ERR_INVALID_INPUT)
        (try! (nft-transfer? access-badge badge-id tx-sender to-user))
        (map-set badges badge-id (merge badge-data { owner: to-user }))
        (try! (update-user-badge-ownership tx-sender to-user badge-id))
        (map-set badge-transfers {
            badge-id: badge-id,
            transfer-id: transfer-id,
        } {
            from-owner: tx-sender,
            to-owner: to-user,
            initiated-at: current-block,
            completed-at: current-block,
            transfer-reason: transfer-reason,
        })
        (var-set next-transfer-id (+ transfer-id u1))
        (ok {
            badge-id: badge-id,
            transfer-id: transfer-id,
            from-owner: tx-sender,
            to-owner: to-user,
            completed-at: current-block,
        })
    )
)

(define-public (configure-rate-limit
        (location-id uint)
        (enabled bool)
        (max-requests uint)
        (time-window-blocks uint)
        (cooldown-blocks uint)
    )
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or (is-contract-owner tx-sender) (is-location-admin tx-sender location-id))
            ERR_UNAUTHORIZED
        )
        (asserts! (is-some (get-location-info location-id)) ERR_NOT_FOUND)
        (asserts! (> max-requests u0) ERR_INVALID_INPUT)
        (asserts! (> time-window-blocks u0) ERR_INVALID_INPUT)
        (asserts! (> cooldown-blocks u0) ERR_INVALID_INPUT)
        (map-set rate-limit-config location-id {
            enabled: enabled,
            max-requests: max-requests,
            time-window-blocks: time-window-blocks,
            cooldown-blocks: cooldown-blocks,
        })
        (ok true)
    )
)

(define-map multisig-configs
    uint
    {
        required-signatures: uint,
        signers: (list 10 principal),
        active: bool,
    }
)

(define-map pending-badge-requests
    uint
    {
        recipient: principal,
        location-id: uint,
        access-level: uint,
        duration-blocks: uint,
        metadata-uri: (string-ascii 256),
        signatures: (list 10 principal),
        created-at: uint,
        expires-at: uint,
    }
)

(define-data-var next-request-id uint u1)

(define-read-only (get-multisig-config (location-id uint))
    (map-get? multisig-configs location-id)
)

(define-read-only (get-pending-request (request-id uint))
    (map-get? pending-badge-requests request-id)
)

(define-public (setup-multisig
        (location-id uint)
        (required-signatures uint)
        (signers (list 10 principal))
    )
    (begin
        (asserts! (is-location-admin tx-sender location-id) ERR_UNAUTHORIZED)
        (asserts! (> required-signatures u0) ERR_INVALID_INPUT)
        (asserts! (<= required-signatures (len signers)) ERR_INVALID_INPUT)
        (asserts! (> (len signers) u0) ERR_INVALID_INPUT)
        (map-set multisig-configs location-id {
            required-signatures: required-signatures,
            signers: signers,
            active: true,
        })
        (ok true)
    )
)

(define-public (create-badge-request
        (recipient principal)
        (location-id uint)
        (access-level uint)
        (duration-blocks uint)
        (metadata-uri (string-ascii 256))
    )
    (let (
            (request-id (var-get next-request-id))
            (current-block stacks-block-height)
            (multisig-config (get-multisig-config location-id))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (is-location-admin tx-sender location-id) ERR_UNAUTHORIZED)
        (asserts! (is-some multisig-config) ERR_NOT_FOUND)
        (asserts! (<= access-level u10) ERR_INVALID_INPUT)
        (asserts! (> duration-blocks u0) ERR_INVALID_INPUT)
        (map-set pending-badge-requests request-id {
            recipient: recipient,
            location-id: location-id,
            access-level: access-level,
            duration-blocks: duration-blocks,
            metadata-uri: metadata-uri,
            signatures: (list),
            created-at: current-block,
            expires-at: (+ current-block u1440),
        })
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
    )
)

(define-public (sign-badge-request (request-id uint))
    (let (
            (request-data (unwrap! (get-pending-request request-id) ERR_NOT_FOUND))
            (multisig-config (unwrap! (get-multisig-config (get location-id request-data))
                ERR_NOT_FOUND
            ))
            (current-signatures (get signatures request-data))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (> (get expires-at request-data) stacks-block-height)
            ERR_BADGE_EXPIRED
        )
        (asserts! (is-some (index-of (get signers multisig-config) tx-sender))
            ERR_UNAUTHORIZED
        )
        (asserts! (is-none (index-of current-signatures tx-sender))
            ERR_ALREADY_EXISTS
        )
        (let ((new-signatures (unwrap! (as-max-len? (append current-signatures tx-sender) u10)
                ERR_INVALID_INPUT
            )))
            (map-set pending-badge-requests request-id
                (merge request-data { signatures: new-signatures })
            )
            (if (>= (len new-signatures)
                    (get required-signatures multisig-config)
                )
                (execute-badge-mint request-id)
                (ok false)
            )
        )
    )
)

(define-private (execute-badge-mint (request-id uint))
    (let (
            (request-data (unwrap! (get-pending-request request-id) ERR_NOT_FOUND))
            (badge-id (var-get next-badge-id))
            (current-block stacks-block-height)
            (expires-at (+ current-block (get duration-blocks request-data)))
        )
        (try! (nft-mint? access-badge badge-id (get recipient request-data)))
        (map-set badges badge-id {
            owner: (get recipient request-data),
            location-id: (get location-id request-data),
            access-level: (get access-level request-data),
            issued-at: current-block,
            expires-at: expires-at,
            active: true,
            metadata-uri: (get metadata-uri request-data),
        })
        (map-set user-badges (get recipient request-data)
            (unwrap!
                (as-max-len?
                    (append (get-user-badges (get recipient request-data))
                        badge-id
                    )
                    u50
                )
                ERR_INVALID_INPUT
            ))
        (var-set next-badge-id (+ badge-id u1))
        (map-delete pending-badge-requests request-id)
        (ok true)
    )
)

(define-map visitor-badges
    uint
    {
        visitor: principal,
        sponsor: principal,
        location-id: uint,
        access-level: uint,
        issued-at: uint,
        expires-at: uint,
        active: bool,
        purpose: (string-ascii 128),
    }
)

(define-map sponsor-limits
    principal
    {
        max-concurrent-visitors: uint,
        current-active-visitors: uint,
        total-sponsored: uint,
    }
)

(define-map visitor-access-logs
    {
        visitor-badge-id: uint,
        timestamp: uint,
    }
    {
        location-id: uint,
        sponsor: principal,
        success: bool,
        stacks-block-height: uint,
    }
)

(define-data-var next-visitor-badge-id uint u1)

(define-read-only (get-visitor-badge-info (visitor-badge-id uint))
    (map-get? visitor-badges visitor-badge-id)
)

(define-read-only (get-sponsor-limits (sponsor principal))
    (default-to {
        max-concurrent-visitors: u5,
        current-active-visitors: u0,
        total-sponsored: u0,
    }
        (map-get? sponsor-limits sponsor)
    )
)

(define-read-only (can-sponsor-visitor (sponsor principal))
    (let ((limits (get-sponsor-limits sponsor)))
        (< (get current-active-visitors limits)
            (get max-concurrent-visitors limits)
        )
    )
)

(define-public (set-sponsor-limits
        (sponsor principal)
        (max-concurrent uint)
    )
    (let ((current-limits (get-sponsor-limits sponsor)))
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> max-concurrent u0) ERR_INVALID_INPUT)
        (asserts! (<= max-concurrent u20) ERR_INVALID_INPUT)
        (map-set sponsor-limits sponsor
            (merge current-limits { max-concurrent-visitors: max-concurrent })
        )
        (ok true)
    )
)

(define-public (sponsor-visitor-badge
        (visitor principal)
        (location-id uint)
        (duration-blocks uint)
        (purpose (string-ascii 128))
    )
    (let (
            (visitor-badge-id (var-get next-visitor-badge-id))
            (current-block stacks-block-height)
            (expires-at (+ current-block duration-blocks))
            (sponsor-badges (get-user-badges tx-sender))
            (sponsor-limits-data (get-sponsor-limits tx-sender))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (> (len sponsor-badges) u0) ERR_UNAUTHORIZED)
        (asserts! (can-sponsor-visitor tx-sender) ERR_INVALID_INPUT)
        (asserts! (> duration-blocks u0) ERR_INVALID_INPUT)
        (asserts! (<= duration-blocks u144) ERR_INVALID_INPUT)
        (asserts! (> (len purpose) u0) ERR_INVALID_INPUT)
        (asserts! (has-valid-badge-for-location tx-sender location-id)
            ERR_UNAUTHORIZED
        )
        (map-set visitor-badges visitor-badge-id {
            visitor: visitor,
            sponsor: tx-sender,
            location-id: location-id,
            access-level: u1,
            issued-at: current-block,
            expires-at: expires-at,
            active: true,
            purpose: purpose,
        })
        (map-set sponsor-limits tx-sender
            (merge sponsor-limits-data {
                current-active-visitors: (+ (get current-active-visitors sponsor-limits-data) u1),
                total-sponsored: (+ (get total-sponsored sponsor-limits-data) u1),
            })
        )
        (var-set next-visitor-badge-id (+ visitor-badge-id u1))
        (ok visitor-badge-id)
    )
)

(define-public (visitor-request-access
        (visitor-badge-id uint)
        (location-id uint)
    )
    (let (
            (visitor-badge-data (unwrap! (get-visitor-badge-info visitor-badge-id) ERR_NOT_FOUND))
            (current-block stacks-block-height)
            (timestamp (unwrap-panic (get-stacks-block-info? time current-block)))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (is-eq tx-sender (get visitor visitor-badge-data))
            ERR_UNAUTHORIZED
        )
        (asserts! (is-eq location-id (get location-id visitor-badge-data))
            ERR_INVALID_INPUT
        )
        (asserts! (get active visitor-badge-data) ERR_ACCESS_DENIED)
        (asserts! (> (get expires-at visitor-badge-data) current-block)
            ERR_BADGE_EXPIRED
        )
        (map-set visitor-access-logs {
            visitor-badge-id: visitor-badge-id,
            timestamp: timestamp,
        } {
            location-id: location-id,
            sponsor: (get sponsor visitor-badge-data),
            success: true,
            stacks-block-height: current-block,
        })
        (ok {
            access-granted: true,
            sponsor: (get sponsor visitor-badge-data),
            timestamp: timestamp,
            stacks-block-height: current-block,
        })
    )
)

(define-public (revoke-visitor-badge (visitor-badge-id uint))
    (let (
            (visitor-badge-data (unwrap! (get-visitor-badge-info visitor-badge-id) ERR_NOT_FOUND))
            (sponsor-limits-data (get-sponsor-limits (get sponsor visitor-badge-data)))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts!
            (or
                (is-contract-owner tx-sender)
                (is-eq tx-sender (get sponsor visitor-badge-data))
                (is-location-admin tx-sender (get location-id visitor-badge-data))
            )
            ERR_UNAUTHORIZED
        )
        (map-set visitor-badges visitor-badge-id
            (merge visitor-badge-data { active: false })
        )
        (if (get active visitor-badge-data)
            (map-set sponsor-limits (get sponsor visitor-badge-data)
                (merge sponsor-limits-data { current-active-visitors: (- (get current-active-visitors sponsor-limits-data) u1) })
            )
            true
        )
        (ok true)
    )
)

(define-public (cleanup-expired-visitor-badges (visitor-badge-ids (list 20 uint)))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (ok (map cleanup-single-visitor-badge visitor-badge-ids))
    )
)

(define-private (cleanup-single-visitor-badge (visitor-badge-id uint))
    (match (get-visitor-badge-info visitor-badge-id)
        visitor-badge-data (if (and
                (get active visitor-badge-data)
                (<= (get expires-at visitor-badge-data) stacks-block-height)
            )
            (let ((sponsor-limits-data (get-sponsor-limits (get sponsor visitor-badge-data))))
                (map-set visitor-badges visitor-badge-id
                    (merge visitor-badge-data { active: false })
                )
                (map-set sponsor-limits (get sponsor visitor-badge-data)
                    (merge sponsor-limits-data { current-active-visitors: (- (get current-active-visitors sponsor-limits-data) u1) })
                )
                true
            )
            false
        )
        false
    )
)

(define-map batch-operations
    uint
    {
        operations: (list
            50
            {
                operation-type: (string-ascii 10),
                recipient: principal,
                badge-id: (optional uint),
                location-id: uint,
                access-level: uint,
                duration-blocks: uint,
                metadata-uri: (string-ascii 256),
            }
        ),
        executor: principal,
        total-operations: uint,
        completed-operations: uint,
        created-at: uint,
        status: (string-ascii 20),
    }
)

(define-data-var next-batch-id uint u1)

(define-read-only (get-batch-operation (batch-id uint))
    (map-get? batch-operations batch-id)
)

(define-private (execute-single-operation
        (operation {
            operation-type: (string-ascii 10),
            recipient: principal,
            badge-id: (optional uint),
            location-id: uint,
            access-level: uint,
            duration-blocks: uint,
            metadata-uri: (string-ascii 256),
        })
        (result {
            success-count: uint,
            total-processed: uint,
        })
    )
    (let (
            (operation-type (get operation-type operation))
            (is-success (if (is-eq operation-type "mint")
                (is-ok (mint-badge (get recipient operation) (get location-id operation)
                    (get access-level operation)
                    (get duration-blocks operation)
                    (get metadata-uri operation)
                ))
                (if (is-eq operation-type "revoke")
                    (if (is-some (get badge-id operation))
                        (is-ok (revoke-badge (unwrap-panic (get badge-id operation))))
                        false
                    )
                    (if (is-eq operation-type "extend")
                        (if (is-some (get badge-id operation))
                            (is-ok (extend-badge-expiry
                                (unwrap-panic (get badge-id operation))
                                (get duration-blocks operation)
                            ))
                            false
                        )
                        false
                    )
                )
            ))
        )
        {
            success-count: (if is-success
                (+ (get success-count result) u1)
                (get success-count result)
            ),
            total-processed: (+ (get total-processed result) u1),
        }
    )
)

(define-public (execute-batch-operations (operations (list
    50
    {
        operation-type: (string-ascii 10),
        recipient: principal,
        badge-id: (optional uint),
        location-id: uint,
        access-level: uint,
        duration-blocks: uint,
        metadata-uri: (string-ascii 256),
    }
)))
    (let (
            (batch-id (var-get next-batch-id))
            (current-block stacks-block-height)
            (operations-count (len operations))
        )
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (> operations-count u0) ERR_INVALID_INPUT)
        (asserts! (<= operations-count u50) ERR_INVALID_INPUT)
        (map-set batch-operations batch-id {
            operations: operations,
            executor: tx-sender,
            total-operations: operations-count,
            completed-operations: u0,
            created-at: current-block,
            status: "executing",
        })
        (let ((execution-result (fold execute-single-operation operations {
                success-count: u0,
                total-processed: u0,
            })))
            (map-set batch-operations batch-id {
                operations: operations,
                executor: tx-sender,
                total-operations: operations-count,
                completed-operations: (get success-count execution-result),
                created-at: current-block,
                status: (if (is-eq (get success-count execution-result) operations-count)
                    "completed"
                    "partial"
                ),
            })
            (var-set next-batch-id (+ batch-id u1))
            (ok {
                batch-id: batch-id,
                total-operations: operations-count,
                successful-operations: (get success-count execution-result),
                failed-operations: (- operations-count (get success-count execution-result)),
            })
        )
    )
)

(define-public (batch-mint-badges
        (recipients (list 20 principal))
        (location-id uint)
        (access-level uint)
        (duration-blocks uint)
        (metadata-uri (string-ascii 256))
    )
    (let ((operations (map create-mint-operation recipients)))
        (execute-batch-operations operations)
    )
)

(define-private (create-mint-operation (recipient principal))
    {
        operation-type: "mint",
        recipient: recipient,
        badge-id: none,
        location-id: u1,
        access-level: u1,
        duration-blocks: u1440,
        metadata-uri: "batch-mint",
    }
)

(define-public (batch-revoke-badges (badge-ids (list 20 uint)))
    (let ((operations (map create-revoke-operation badge-ids)))
        (execute-batch-operations operations)
    )
)

(define-private (create-revoke-operation (badge-id uint))
    {
        operation-type: "revoke",
        recipient: CONTRACT_OWNER,
        badge-id: (some badge-id),
        location-id: u0,
        access-level: u0,
        duration-blocks: u0,
        metadata-uri: "",
    }
)

(define-public (batch-extend-badges
        (badge-ids (list 20 uint))
        (additional-blocks uint)
    )
    (let ((operations (map create-extend-operation badge-ids)))
        (execute-batch-operations operations)
    )
)

(define-private (create-extend-operation (badge-id uint))
    {
        operation-type: "extend",
        recipient: CONTRACT_OWNER,
        badge-id: (some badge-id),
        location-id: u0,
        access-level: u0,
        duration-blocks: u1440,
        metadata-uri: "",
    }
)
