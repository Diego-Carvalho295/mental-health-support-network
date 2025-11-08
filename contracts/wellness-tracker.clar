;; wellness-tracker
;; Mood tracking, crisis resources, and treatment integration

(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u1101))

(define-data-var mood-entry-nonce uint u0)
(define-data-var coping-strategy-nonce uint u0)

(define-map mood-entries
    { entry-id: uint }
    { user: principal, mood-score: uint, triggers: (string-ascii 300), notes: (string-ascii 500), entry-date: uint }
)

(define-map coping-strategies
    { strategy-id: uint }
    { strategy-type: (string-ascii 100), description: (string-ascii 500), effectiveness-rating: uint, times-used: uint }
)

(define-map crisis-resources
    { resource-type: (string-ascii 50) }
    { contact: (string-ascii 200), availability: (string-ascii 100), description: (string-ascii 300) }
)

(define-map medication-tracking
    { user: principal, date: uint }
    { medications-taken: uint, medications-missed: uint, side-effects: (optional (string-ascii 300)) }
)

(define-map therapist-integration
    { user: principal }
    { therapist-contact: (string-ascii 200), frequency: (string-ascii 50), last-session: uint, next-session: uint }
)

(define-map community-impact
    { user: principal }
    { loneliness-reduction: uint, coping-skills-improvement: uint, mental-health-score: uint, last-assessment: uint }
)

(define-read-only (get-mood-entry (entry-id uint))
    (map-get? mood-entries { entry-id: entry-id })
)

(define-read-only (get-coping-strategy (strategy-id uint))
    (map-get? coping-strategies { strategy-id: strategy-id })
)

(define-public (log-mood (mood-score uint) (triggers (string-ascii 300)) (notes (string-ascii 500)))
    (let ((entry-id (var-get mood-entry-nonce)))
        (asserts! (<= mood-score u10) err-not-found)
        (map-set mood-entries { entry-id: entry-id }
            { user: tx-sender, mood-score: mood-score, triggers: triggers, notes: notes, entry-date: stacks-block-height })
        (var-set mood-entry-nonce (+ entry-id u1))
        (ok entry-id)
    )
)

(define-public (add-coping-strategy (strategy-type (string-ascii 100)) (description (string-ascii 500)))
    (let ((strategy-id (var-get coping-strategy-nonce)))
        (map-set coping-strategies { strategy-id: strategy-id }
            { strategy-type: strategy-type, description: description, effectiveness-rating: u0, times-used: u0 })
        (var-set coping-strategy-nonce (+ strategy-id u1))
        (ok strategy-id)
    )
)

(define-public (use-coping-strategy (strategy-id uint) (effectiveness uint))
    (let ((strategy (unwrap! (get-coping-strategy strategy-id) err-not-found)))
        (asserts! (<= effectiveness u5) err-not-found)
        (map-set coping-strategies { strategy-id: strategy-id }
            (merge strategy {
                times-used: (+ (get times-used strategy) u1),
                effectiveness-rating: (/ (+ (* (get effectiveness-rating strategy) (get times-used strategy)) effectiveness) (+ (get times-used strategy) u1))
            }))
        (ok true)
    )
)

(define-public (add-crisis-resource (resource-type (string-ascii 50)) (contact (string-ascii 200)) (availability (string-ascii 100)) (description (string-ascii 300)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-not-found)
        (map-set crisis-resources { resource-type: resource-type }
            { contact: contact, availability: availability, description: description })
        (ok true)
    )
)

(define-public (track-medication (date uint) (medications-taken uint) (medications-missed uint) (side-effects (optional (string-ascii 300))))
    (begin
        (map-set medication-tracking { user: tx-sender, date: date }
            { medications-taken: medications-taken, medications-missed: medications-missed, side-effects: side-effects })
        (ok true)
    )
)

(define-public (set-therapist (therapist-contact (string-ascii 200)) (frequency (string-ascii 50)) (next-session uint))
    (begin
        (map-set therapist-integration { user: tx-sender }
            { therapist-contact: therapist-contact, frequency: frequency, last-session: stacks-block-height, next-session: next-session })
        (ok true)
    )
)

(define-public (update-community-impact (loneliness-reduction uint) (coping-skills-improvement uint) (mental-health-score uint))
    (begin
        (map-set community-impact { user: tx-sender }
            { loneliness-reduction: loneliness-reduction, coping-skills-improvement: coping-skills-improvement, mental-health-score: mental-health-score, last-assessment: stacks-block-height })
        (ok true)
    )
)
