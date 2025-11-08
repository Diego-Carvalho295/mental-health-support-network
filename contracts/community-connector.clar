;; community-connector
;; Peer support group matching and moderation

(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u1001))
(define-constant err-unauthorized (err u1002))

(define-data-var group-nonce uint u0)
(define-data-var moderator-nonce uint u0)
(define-data-var session-nonce uint u0)

(define-map support-groups
    { group-id: uint }
    { group-type: (string-ascii 100), moderator-id: uint, member-count: uint, anonymous: bool, active: bool }
)

(define-map group-members
    { group-id: uint, member: principal }
    { joined-at: uint, anonymous-id: (string-ascii 20), active: bool }
)

(define-map moderators
    { moderator-id: uint }
    { moderator: principal, name: (string-ascii 100), lived-experience: (string-ascii 200), trained: bool, groups-moderated: uint }
)

(define-map support-sessions
    { session-id: uint }
    { group-id: uint, session-date: uint, attendance-count: uint, notes-hash: (optional (string-ascii 64)) }
)

(define-map crisis-alerts
    { alert-id: uint }
    { member: principal, severity: uint, handled: bool, escalated: bool, created-at: uint }
)

(define-map resources
    { resource-id: uint }
    { title: (string-ascii 200), content-hash: (string-ascii 64), category: (string-ascii 100), shared-by: principal }
)

(define-map professional-referrals
    { referral-id: uint }
    { from-group: uint, member: principal, therapist-contact: (string-ascii 200), referral-reason: (string-ascii 300) }
)

(define-read-only (get-group (group-id uint))
    (map-get? support-groups { group-id: group-id })
)

(define-read-only (get-moderator (moderator-id uint))
    (map-get? moderators { moderator-id: moderator-id })
)

(define-public (create-support-group (group-type (string-ascii 100)) (moderator-id uint) (anonymous bool))
    (let ((group-id (var-get group-nonce)))
        (asserts! (is-some (get-moderator moderator-id)) err-not-found)
        (map-set support-groups { group-id: group-id }
            { group-type: group-type, moderator-id: moderator-id, member-count: u0, anonymous: anonymous, active: true })
        (var-set group-nonce (+ group-id u1))
        (ok group-id)
    )
)

(define-public (join-group (group-id uint) (anonymous-id (string-ascii 20)))
    (let ((group (unwrap! (get-group group-id) err-not-found)))
        (map-set group-members { group-id: group-id, member: tx-sender }
            { joined-at: stacks-block-height, anonymous-id: anonymous-id, active: true })
        (map-set support-groups { group-id: group-id }
            (merge group { member-count: (+ (get member-count group) u1) }))
        (ok true)
    )
)

(define-public (register-moderator (name (string-ascii 100)) (lived-experience (string-ascii 200)))
    (let ((moderator-id (var-get moderator-nonce)))
        (map-set moderators { moderator-id: moderator-id }
            { moderator: tx-sender, name: name, lived-experience: lived-experience, trained: false, groups-moderated: u0 })
        (var-set moderator-nonce (+ moderator-id u1))
        (ok moderator-id)
    )
)

(define-public (approve-moderator (moderator-id uint))
    (let ((moderator (unwrap! (get-moderator moderator-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (map-set moderators { moderator-id: moderator-id } (merge moderator { trained: true }))
        (ok true)
    )
)

(define-public (record-session (group-id uint) (attendance-count uint) (notes-hash (optional (string-ascii 64))))
    (let ((session-id (var-get session-nonce)))
        (map-set support-sessions { session-id: session-id }
            { group-id: group-id, session-date: stacks-block-height, attendance-count: attendance-count, notes-hash: notes-hash })
        (var-set session-nonce (+ session-id u1))
        (ok session-id)
    )
)

(define-public (create-crisis-alert (severity uint))
    (let ((alert-id (var-get session-nonce)))
        (asserts! (<= severity u3) err-unauthorized)
        (map-set crisis-alerts { alert-id: alert-id }
            { member: tx-sender, severity: severity, handled: false, escalated: (>= severity u2), created-at: stacks-block-height })
        (ok alert-id)
    )
)

(define-public (share-resource (title (string-ascii 200)) (content-hash (string-ascii 64)) (category (string-ascii 100)))
    (let ((resource-id (var-get session-nonce)))
        (map-set resources { resource-id: resource-id }
            { title: title, content-hash: content-hash, category: category, shared-by: tx-sender })
        (ok resource-id)
    )
)

(define-public (create-referral (from-group uint) (therapist-contact (string-ascii 200)) (referral-reason (string-ascii 300)))
    (let ((referral-id (var-get session-nonce)))
        (map-set professional-referrals { referral-id: referral-id }
            { from-group: from-group, member: tx-sender, therapist-contact: therapist-contact, referral-reason: referral-reason })
        (ok referral-id)
    )
)
