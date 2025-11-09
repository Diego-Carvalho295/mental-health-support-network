;; title: wellness-support-coordinator
;; version: 1.0.0
;; summary: Mental health platform with anonymous support and crisis intervention
;; description: Manages peer support matching, professional counseling, crisis protocols,
;;              resource libraries, and wellness tracking with privacy preservation

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-USER-NOT-FOUND (err u101))
(define-constant ERR-COUNSELOR-NOT-FOUND (err u102))
(define-constant ERR-GROUP-NOT-FOUND (err u103))
(define-constant ERR-RESOURCE-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-MATCHED (err u105))
(define-constant ERR-SESSION-NOT-FOUND (err u106))
(define-constant ERR-INVALID-STATUS (err u107))
(define-constant ERR-NOT-AVAILABLE (err u108))
(define-constant ERR-CRISIS-ACTIVE (err u109))

;; Support types
(define-constant SUPPORT-PEER u1)
(define-constant SUPPORT-PROFESSIONAL u2)
(define-constant SUPPORT-CRISIS u3)
(define-constant SUPPORT-GROUP u4)

;; Crisis severity
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MEDIUM u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)

;; Session status
(define-constant STATUS-SCHEDULED u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; data vars
(define-data-var user-counter uint u0)
(define-data-var counselor-counter uint u0)
(define-data-var group-counter uint u0)
(define-data-var session-counter uint u0)
(define-data-var resource-counter uint u0)
(define-data-var crisis-counter uint u0)

;; data maps
(define-map users
  { user-id: uint }
  {
    identity-hash: (buff 32),
    registered-at: uint,
    support-preferences: (list 4 uint),
    total-sessions: uint,
    active: bool,
    crisis-history: uint
  }
)

(define-map user-principals
  { principal: principal }
  { user-id: uint }
)

(define-map counselors
  { counselor-id: uint }
  {
    principal: principal,
    credentials-hash: (buff 32),
    specializations: (string-utf8 200),
    verified: bool,
    availability: bool,
    total-sessions: uint,
    rating: uint,
    registered-at: uint
  }
)

(define-map support-groups
  { group-id: uint }
  {
    topic: (string-utf8 100),
    description: (string-utf8 300),
    max-members: uint,
    current-members: uint,
    facilitator: (optional principal),
    meeting-frequency: uint,
    active: bool,
    created-at: uint
  }
)

(define-map group-members
  { group-id: uint, member-hash: (buff 32) }
  { joined-at: uint, active: bool }
)

(define-map support-sessions
  { session-id: uint }
  {
    user-hash: (buff 32),
    support-type: uint,
    counselor-id: (optional uint),
    group-id: (optional uint),
    scheduled-at: uint,
    completed-at: uint,
    status: uint,
    notes-hash: (optional (buff 32))
  }
)

(define-map crisis-events
  { crisis-id: uint }
  {
    user-hash: (buff 32),
    severity: uint,
    reported-at: uint,
    responder: (optional principal),
    resolved: bool,
    resolved-at: uint,
    notes-hash: (buff 32)
  }
)

(define-map resources
  { resource-id: uint }
  {
    title: (string-utf8 100),
    description: (string-utf8 500),
    category: (string-utf8 50),
    content-hash: (buff 32),
    contributor: principal,
    verified: bool,
    access-count: uint,
    created-at: uint
  }
)

(define-map crisis-responders
  { responder: principal }
  { authorized: bool, responses: uint }
)

;; private functions
(define-private (is-crisis-responder (caller principal))
  (default-to false (get authorized (map-get? crisis-responders { responder: caller })))
)

;; public functions
(define-public (register-user (identity-hash (buff 32)) (preferences (list 4 uint)))
  (let (
    (user-id (+ (var-get user-counter) u1))
  )
    (map-set users
      { user-id: user-id }
      {
        identity-hash: identity-hash,
        registered-at: stacks-block-height,
        support-preferences: preferences,
        total-sessions: u0,
        active: true,
        crisis-history: u0
      }
    )
    
    (map-set user-principals
      { principal: tx-sender }
      { user-id: user-id }
    )
    
    (var-set user-counter user-id)
    (ok user-id)
  )
)

(define-public (register-counselor
  (credentials-hash (buff 32))
  (specializations (string-utf8 200))
)
  (let (
    (counselor-id (+ (var-get counselor-counter) u1))
  )
    (map-set counselors
      { counselor-id: counselor-id }
      {
        principal: tx-sender,
        credentials-hash: credentials-hash,
        specializations: specializations,
        verified: false,
        availability: false,
        total-sessions: u0,
        rating: u0,
        registered-at: stacks-block-height
      }
    )
    
    (var-set counselor-counter counselor-id)
    (ok counselor-id)
  )
)

(define-public (verify-counselor (counselor-id uint) (approve bool))
  (let (
    (counselor (unwrap! (map-get? counselors { counselor-id: counselor-id }) ERR-COUNSELOR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set counselors
      { counselor-id: counselor-id }
      (merge counselor { verified: approve, availability: approve })
    )
    
    (ok true)
  )
)

(define-public (create-support-group
  (topic (string-utf8 100))
  (description (string-utf8 300))
  (max-members uint)
  (meeting-frequency uint)
)
  (let (
    (group-id (+ (var-get group-counter) u1))
  )
    (map-set support-groups
      { group-id: group-id }
      {
        topic: topic,
        description: description,
        max-members: max-members,
        current-members: u0,
        facilitator: (some tx-sender),
        meeting-frequency: meeting-frequency,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set group-counter group-id)
    (ok group-id)
  )
)

(define-public (join-support-group (group-id uint) (member-hash (buff 32)))
  (let (
    (group (unwrap! (map-get? support-groups { group-id: group-id }) ERR-GROUP-NOT-FOUND))
  )
    (asserts! (get active group) ERR-NOT-AVAILABLE)
    (asserts! (< (get current-members group) (get max-members group)) ERR-NOT-AVAILABLE)
    
    (map-set group-members
      { group-id: group-id, member-hash: member-hash }
      { joined-at: stacks-block-height, active: true }
    )
    
    (map-set support-groups
      { group-id: group-id }
      (merge group { current-members: (+ (get current-members group) u1) })
    )
    
    (ok true)
  )
)

(define-public (schedule-session
  (user-hash (buff 32))
  (support-type uint)
  (counselor-id (optional uint))
  (group-id (optional uint))
)
  (let (
    (session-id (+ (var-get session-counter) u1))
  )
    (map-set support-sessions
      { session-id: session-id }
      {
        user-hash: user-hash,
        support-type: support-type,
        counselor-id: counselor-id,
        group-id: group-id,
        scheduled-at: stacks-block-height,
        completed-at: u0,
        status: STATUS-SCHEDULED,
        notes-hash: none
      }
    )
    
    (var-set session-counter session-id)
    (ok session-id)
  )
)

(define-public (start-session (session-id uint))
  (let (
    (session (unwrap! (map-get? support-sessions { session-id: session-id }) ERR-SESSION-NOT-FOUND))
  )
    (asserts! (is-eq (get status session) STATUS-SCHEDULED) ERR-INVALID-STATUS)
    
    (map-set support-sessions
      { session-id: session-id }
      (merge session { status: STATUS-ACTIVE })
    )
    
    (ok true)
  )
)

(define-public (complete-session (session-id uint) (notes-hash (buff 32)))
  (let (
    (session (unwrap! (map-get? support-sessions { session-id: session-id }) ERR-SESSION-NOT-FOUND))
  )
    (asserts! (is-eq (get status session) STATUS-ACTIVE) ERR-INVALID-STATUS)
    
    (map-set support-sessions
      { session-id: session-id }
      (merge session {
        status: STATUS-COMPLETED,
        completed-at: stacks-block-height,
        notes-hash: (some notes-hash)
      })
    )
    
    (match (get counselor-id session)
      cid (let ((counselor (unwrap! (map-get? counselors { counselor-id: cid }) ERR-COUNSELOR-NOT-FOUND)))
            (map-set counselors
              { counselor-id: cid }
              (merge counselor { total-sessions: (+ (get total-sessions counselor) u1) })
            )
            (ok true))
      (ok true)
    )
  )
)

(define-public (report-crisis (user-hash (buff 32)) (severity uint) (notes-hash (buff 32)))
  (let (
    (crisis-id (+ (var-get crisis-counter) u1))
  )
    (asserts! (<= severity SEVERITY-CRITICAL) ERR-INVALID-STATUS)
    
    (map-set crisis-events
      { crisis-id: crisis-id }
      {
        user-hash: user-hash,
        severity: severity,
        reported-at: stacks-block-height,
        responder: none,
        resolved: false,
        resolved-at: u0,
        notes-hash: notes-hash
      }
    )
    
    (var-set crisis-counter crisis-id)
    (ok crisis-id)
  )
)

(define-public (respond-to-crisis (crisis-id uint))
  (let (
    (crisis (unwrap! (map-get? crisis-events { crisis-id: crisis-id }) ERR-CRISIS-ACTIVE))
  )
    (asserts! (is-crisis-responder tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved crisis)) ERR-CRISIS-ACTIVE)
    
    (map-set crisis-events
      { crisis-id: crisis-id }
      (merge crisis { responder: (some tx-sender) })
    )
    
    (let ((responder-data (default-to { authorized: false, responses: u0 } (map-get? crisis-responders { responder: tx-sender }))))
      (map-set crisis-responders
        { responder: tx-sender }
        (merge responder-data { responses: (+ (get responses responder-data) u1) })
      )
    )
    
    (ok true)
  )
)

(define-public (resolve-crisis (crisis-id uint))
  (let (
    (crisis (unwrap! (map-get? crisis-events { crisis-id: crisis-id }) ERR-CRISIS-ACTIVE))
  )
    (asserts! (is-crisis-responder tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved crisis)) ERR-CRISIS-ACTIVE)
    
    (map-set crisis-events
      { crisis-id: crisis-id }
      (merge crisis {
        resolved: true,
        resolved-at: stacks-block-height
      })
    )
    
    (ok true)
  )
)

(define-public (add-resource
  (title (string-utf8 100))
  (description (string-utf8 500))
  (category (string-utf8 50))
  (content-hash (buff 32))
)
  (let (
    (resource-id (+ (var-get resource-counter) u1))
  )
    (map-set resources
      { resource-id: resource-id }
      {
        title: title,
        description: description,
        category: category,
        content-hash: content-hash,
        contributor: tx-sender,
        verified: false,
        access-count: u0,
        created-at: stacks-block-height
      }
    )
    
    (var-set resource-counter resource-id)
    (ok resource-id)
  )
)

(define-public (verify-resource (resource-id uint) (approve bool))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) ERR-RESOURCE-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set resources
      { resource-id: resource-id }
      (merge resource { verified: approve })
    )
    
    (ok true)
  )
)

(define-public (access-resource (resource-id uint))
  (let (
    (resource (unwrap! (map-get? resources { resource-id: resource-id }) ERR-RESOURCE-NOT-FOUND))
  )
    (map-set resources
      { resource-id: resource-id }
      (merge resource { access-count: (+ (get access-count resource) u1) })
    )
    
    (ok true)
  )
)

(define-public (add-crisis-responder (responder principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set crisis-responders
      { responder: responder }
      { authorized: true, responses: u0 }
    )
    
    (ok true)
  )
)

(define-public (update-counselor-availability (counselor-id uint) (available bool))
  (let (
    (counselor (unwrap! (map-get? counselors { counselor-id: counselor-id }) ERR-COUNSELOR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get principal counselor)) ERR-NOT-AUTHORIZED)
    
    (map-set counselors
      { counselor-id: counselor-id }
      (merge counselor { availability: available })
    )
    
    (ok true)
  )
)

;; read only functions
(define-read-only (get-user (user-id uint))
  (ok (map-get? users { user-id: user-id }))
)

(define-read-only (get-counselor (counselor-id uint))
  (ok (map-get? counselors { counselor-id: counselor-id }))
)

(define-read-only (get-support-group (group-id uint))
  (ok (map-get? support-groups { group-id: group-id }))
)

(define-read-only (get-session (session-id uint))
  (ok (map-get? support-sessions { session-id: session-id }))
)

(define-read-only (get-crisis (crisis-id uint))
  (ok (map-get? crisis-events { crisis-id: crisis-id }))
)

(define-read-only (get-resource (resource-id uint))
  (ok (map-get? resources { resource-id: resource-id }))
)

(define-read-only (get-user-count)
  (ok (var-get user-counter))
)

(define-read-only (get-counselor-count)
  (ok (var-get counselor-counter))
)

(define-read-only (get-active-crises)
  (ok (var-get crisis-counter))
)

(define-read-only (is-responder-authorized (responder principal))
  (ok (is-crisis-responder responder))
)

