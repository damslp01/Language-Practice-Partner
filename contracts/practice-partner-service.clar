;; Simple Language Practice Partner
;; A comprehensive system for matching language learners and tracking their progress

;; Error codes
(define-constant ERR_NOT_AUTHORIZED (err u1000))
(define-constant ERR_USER_NOT_FOUND (err u1001))
(define-constant ERR_ALREADY_REGISTERED (err u1002))
(define-constant ERR_INVALID_LANGUAGE (err u1003))
(define-constant ERR_SELF_MATCH_NOT_ALLOWED (err u1004))
(define-constant ERR_SESSION_NOT_FOUND (err u1005))
(define-constant ERR_SESSION_ALREADY_COMPLETED (err u1006))
(define-constant ERR_INVALID_RATING (err u1007))
(define-constant ERR_PARTNER_NOT_AVAILABLE (err u1008))
(define-constant ERR_INVALID_SESSION_TIME (err u1009))
(define-constant ERR_SESSION_CONFLICT (err u1010))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Supported languages (using uint codes for efficiency)
(define-constant LANG_ENGLISH u1)
(define-constant LANG_SPANISH u2)
(define-constant LANG_FRENCH u3)
(define-constant LANG_GERMAN u4)
(define-constant LANG_ITALIAN u5)
(define-constant LANG_PORTUGUESE u6)
(define-constant LANG_CHINESE u7)
(define-constant LANG_JAPANESE u8)
(define-constant LANG_KOREAN u9)
(define-constant LANG_ARABIC u10)

;; Session status constants
(define-constant STATUS_SCHEDULED u1)
(define-constant STATUS_COMPLETED u2)
(define-constant STATUS_CANCELLED u3)

;; User profiles with language learning preferences
(define-map user-profiles
  { user: principal }
  {
    native-language: uint,
    learning-language: uint,
    proficiency-level: uint, ;; 1=beginner, 2=intermediate, 3=advanced
    total-sessions: uint,
    total-hours: uint,
    average-rating: uint, ;; out of 100
    is-available: bool,
    joined-at: uint
  }
)

;; Practice sessions between matched partners
(define-map practice-sessions
  { session-id: uint }
  {
    learner: principal,
    partner: principal,
    scheduled-time: uint, ;; block height when session is scheduled
    duration-minutes: uint,
    status: uint,
    learner-rating: (optional uint),
    partner-rating: (optional uint),
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Language matching queue for finding practice partners
(define-map language-queue
  { native-lang: uint, learning-lang: uint, proficiency: uint }
  { waiting-users: (list 20 principal) }
)

;; User session history for progress tracking
(define-map user-sessions
  { user: principal }
  { session-ids: (list 100 uint) }
)

;; Global counters
(define-data-var next-session-id uint u1)
(define-data-var total-users uint u0)
(define-data-var total-sessions uint u0)

;; Helper function to validate language codes
(define-private (is-valid-language (lang uint))
  (and (>= lang u1) (<= lang u10))
)

;; Helper function to validate proficiency level
(define-private (is-valid-proficiency (level uint))
  (and (>= level u1) (<= level u3))
)

;; Helper function to validate rating
(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u100))
)

;; Register a new user with language preferences
(define-public (register-user (native-lang uint) (learning-lang uint) (proficiency uint))
  (let (
    (user tx-sender)
    (current-block burn-block-height)
  )
    (asserts! (is-valid-language native-lang) ERR_INVALID_LANGUAGE)
    (asserts! (is-valid-language learning-lang) ERR_INVALID_LANGUAGE)
    (asserts! (is-valid-proficiency proficiency) ERR_INVALID_LANGUAGE)
    (asserts! (not (is-eq native-lang learning-lang)) ERR_INVALID_LANGUAGE)
    (asserts! (is-none (map-get? user-profiles { user: user })) ERR_ALREADY_REGISTERED)

    ;; Create user profile
    (map-set user-profiles
      { user: user }
      {
        native-language: native-lang,
        learning-language: learning-lang,
        proficiency-level: proficiency,
        total-sessions: u0,
        total-hours: u0,
        average-rating: u50, ;; Start with neutral rating
        is-available: true,
        joined-at: current-block
      }
    )

    ;; Initialize empty session history
    (map-set user-sessions
      { user: user }
      { session-ids: (list) }
    )

    ;; Increment total users
    (var-set total-users (+ (var-get total-users) u1))

    (ok true)
  )
)

;; Update user availability status
(define-public (set-availability (available bool))
  (let (
    (user tx-sender)
    (profile (unwrap! (map-get? user-profiles { user: user }) ERR_USER_NOT_FOUND))
  )
    (map-set user-profiles
      { user: user }
      (merge profile { is-available: available })
    )
    (ok true)
  )
)

;; Find and match with a practice partner
(define-public (find-practice-partner)
  (let (
    (user tx-sender)
    (profile (unwrap! (map-get? user-profiles { user: user }) ERR_USER_NOT_FOUND))
    (learning-lang (get learning-language profile))
    (native-lang (get native-language profile))
    (proficiency (get proficiency-level profile))
  )
    (asserts! (get is-available profile) ERR_PARTNER_NOT_AVAILABLE)

    ;; Look for someone who speaks our target language natively and wants to learn our native language
    (match (find-compatible-partner native-lang learning-lang proficiency user)
      partner (ok (some partner))
      (begin
        ;; Add to queue if no match found
        (add-to-queue learning-lang native-lang proficiency user)
        (ok none)
      )
    )
  )
)

;; Helper function to find compatible partners
(define-private (find-compatible-partner (native-lang uint) (learning-lang uint) (proficiency uint) (user principal))
  (let (
    (queue-key { native-lang: learning-lang, learning-lang: native-lang, proficiency: proficiency })
    (queue-data (map-get? language-queue queue-key))
  )
    (match queue-data
      data (let (
        (waiting-users (get waiting-users data))
      )
        (if (> (len waiting-users) u0)
          (let (
            (partner (unwrap-panic (element-at waiting-users u0)))
            (remaining-users (unwrap-panic (slice? waiting-users u1 (len waiting-users))))
          )
            ;; Update queue by removing the matched partner
            (map-set language-queue queue-key { waiting-users: remaining-users })
            (some partner)
          )
          none
        )
      )
      none
    )
  )
)

;; Helper function to add user to matching queue
(define-private (add-to-queue (native-lang uint) (learning-lang uint) (proficiency uint) (user principal))
  (let (
    (queue-key { native-lang: native-lang, learning-lang: learning-lang, proficiency: proficiency })
    (current-queue (default-to { waiting-users: (list) } (map-get? language-queue queue-key)))
    (waiting-users (get waiting-users current-queue))
  )
    (if (< (len waiting-users) u20)
      (map-set language-queue queue-key
        { waiting-users: (unwrap-panic (as-max-len? (append waiting-users user) u20)) }
      )
      false ;; Queue is full
    )
  )
)

;; Schedule a practice session with a matched partner
(define-public (schedule-session (partner principal) (duration-minutes uint) (scheduled-time uint))
  (let (
    (user tx-sender)
    (session-id (var-get next-session-id))
    (current-block burn-block-height)
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR_USER_NOT_FOUND))
    (partner-profile (unwrap! (map-get? user-profiles { user: partner }) ERR_USER_NOT_FOUND))
  )
    (asserts! (not (is-eq user partner)) ERR_SELF_MATCH_NOT_ALLOWED)
    (asserts! (get is-available user-profile) ERR_PARTNER_NOT_AVAILABLE)
    (asserts! (get is-available partner-profile) ERR_PARTNER_NOT_AVAILABLE)
    (asserts! (> scheduled-time current-block) ERR_INVALID_SESSION_TIME)

    ;; Create the session
    (map-set practice-sessions
      { session-id: session-id }
      {
        learner: user,
        partner: partner,
        scheduled-time: scheduled-time,
        duration-minutes: duration-minutes,
        status: STATUS_SCHEDULED,
        learner-rating: none,
        partner-rating: none,
        created-at: current-block,
        completed-at: none
      }
    )

    ;; Add session to both users' history
    (add-session-to-user-history user session-id)
    (add-session-to-user-history partner session-id)

    ;; Increment counters
    (var-set next-session-id (+ session-id u1))
    (var-set total-sessions (+ (var-get total-sessions) u1))

    (ok session-id)
  )
)

;; Helper function to add session to user's history
(define-private (add-session-to-user-history (user principal) (session-id uint))
  (let (
    (current-history (default-to { session-ids: (list) } (map-get? user-sessions { user: user })))
    (session-ids (get session-ids current-history))
  )
    (if (< (len session-ids) u100)
      (map-set user-sessions
        { user: user }
        { session-ids: (unwrap-panic (as-max-len? (append session-ids session-id) u100)) }
      )
      true ;; History is full, could implement rotation here
    )
  )
)

;; Complete a practice session and allow rating
(define-public (complete-session (session-id uint) (rating uint))
  (let (
    (user tx-sender)
    (session (unwrap! (map-get? practice-sessions { session-id: session-id }) ERR_SESSION_NOT_FOUND))
    (current-block burn-block-height)
  )
    (asserts! (is-valid-rating rating) ERR_INVALID_RATING)
    (asserts! (is-eq (get status session) STATUS_SCHEDULED) ERR_SESSION_ALREADY_COMPLETED)
    (asserts! (or (is-eq user (get learner session)) (is-eq user (get partner session))) ERR_NOT_AUTHORIZED)

    ;; Update session with rating
    (if (is-eq user (get learner session))
      ;; Learner is rating the partner
      (map-set practice-sessions
        { session-id: session-id }
        (merge session {
          learner-rating: (some rating),
          status: (if (is-some (get partner-rating session)) STATUS_COMPLETED STATUS_SCHEDULED),
          completed-at: (if (is-some (get partner-rating session)) (some current-block) none)
        })
      )
      ;; Partner is rating the learner
      (map-set practice-sessions
        { session-id: session-id }
        (merge session {
          partner-rating: (some rating),
          status: (if (is-some (get learner-rating session)) STATUS_COMPLETED STATUS_SCHEDULED),
          completed-at: (if (is-some (get learner-rating session)) (some current-block) none)
        })
      )
    )

    ;; Update user statistics if session is now complete
    (let (
      (updated-session (unwrap-panic (map-get? practice-sessions { session-id: session-id })))
    )
      (if (is-eq (get status updated-session) STATUS_COMPLETED)
        (begin
          (update-user-stats (get learner updated-session) session-id)
          (update-user-stats (get partner updated-session) session-id)
        )
        true
      )
    )

    (ok true)
  )
)

;; Helper function to update user statistics after session completion
(define-private (update-user-stats (user principal) (session-id uint))
  (let (
    (profile (unwrap-panic (map-get? user-profiles { user: user })))
    (session (unwrap-panic (map-get? practice-sessions { session-id: session-id })))
    (duration-hours (/ (get duration-minutes session) u60))
    (new-total-sessions (+ (get total-sessions profile) u1))
    (new-total-hours (+ (get total-hours profile) duration-hours))
    (user-rating (if (is-eq user (get learner session))
                   (unwrap-panic (get partner-rating session))
                   (unwrap-panic (get learner-rating session))))
    (current-avg (get average-rating profile))
    (new-average (/ (+ (* current-avg (get total-sessions profile)) user-rating) new-total-sessions))
  )
    (map-set user-profiles
      { user: user }
      (merge profile {
        total-sessions: new-total-sessions,
        total-hours: new-total-hours,
        average-rating: new-average
      })
    )
  )
)

;; Read-only functions for querying data

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get session details
(define-read-only (get-session (session-id uint))
  (map-get? practice-sessions { session-id: session-id })
)

;; Get user's session history
(define-read-only (get-user-sessions (user principal))
  (map-get? user-sessions { user: user })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-users: (var-get total-users),
    total-sessions: (var-get total-sessions),
    next-session-id: (var-get next-session-id)
  }
)

;; Get users in a specific language queue
(define-read-only (get-language-queue (native-lang uint) (learning-lang uint) (proficiency uint))
  (map-get? language-queue { native-lang: native-lang, learning-lang: learning-lang, proficiency: proficiency })
)

;; Check if user is registered
(define-read-only (is-user-registered (user principal))
  (is-some (map-get? user-profiles { user: user }))
)

;; Get language name (for UI purposes)
(define-read-only (get-language-name (lang-code uint))
  (if (is-eq lang-code LANG_ENGLISH) "English"
  (if (is-eq lang-code LANG_SPANISH) "Spanish"
  (if (is-eq lang-code LANG_FRENCH) "French"
  (if (is-eq lang-code LANG_GERMAN) "German"
  (if (is-eq lang-code LANG_ITALIAN) "Italian"
  (if (is-eq lang-code LANG_PORTUGUESE) "Portuguese"
  (if (is-eq lang-code LANG_CHINESE) "Chinese"
  (if (is-eq lang-code LANG_JAPANESE) "Japanese"
  (if (is-eq lang-code LANG_KOREAN) "Korean"
  (if (is-eq lang-code LANG_ARABIC) "Arabic"
  "Unknown"
  ))))))))))
)

;; Administrative functions (contract owner only)

;; Emergency session cancellation
(define-public (admin-cancel-session (session-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (session (unwrap! (map-get? practice-sessions { session-id: session-id }) ERR_SESSION_NOT_FOUND))
    )
      (map-set practice-sessions
        { session-id: session-id }
        (merge session { status: STATUS_CANCELLED })
      )
      (ok true)
    )
  )
)
