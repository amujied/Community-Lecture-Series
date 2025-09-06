;; Community Lecture Series Smart Contract
;; Enables local experts to host lectures and distribute attendance tokens

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-lecture-ended (err u105))
(define-constant err-already-registered (err u106))
(define-constant err-registration-closed (err u107))
(define-constant err-not-registered (err u108))
(define-constant err-already-attended (err u109))
(define-constant err-lecture-not-active (err u110))
(define-constant err-insufficient-balance (err u111))

;; Data Variables
(define-data-var next-lecture-id uint u1)
(define-data-var platform-fee uint u50) ;; 0.5% fee in basis points
(define-data-var min-stake-amount uint u1000000) ;; 1 STX minimum stake

;; Expert registration map
(define-map experts
  { expert: principal }
  {
    name: (string-ascii 100),
    bio: (string-ascii 500),
    stake-amount: uint,
    total-lectures: uint,
    reputation-score: uint,
    is-active: bool
  }
)

;; Lecture information map
(define-map lectures
  { lecture-id: uint }
  {
    expert: principal,
    title: (string-ascii 200),
    description: (string-ascii 1000),
    category: (string-ascii 50),
    max-attendees: uint,
    current-attendees: uint,
    start-block: uint,
    end-block: uint,
    token-reward: uint,
    registration-fee: uint,
    status: (string-ascii 20), ;; "scheduled", "active", "ended", "cancelled"
    total-earnings: uint
  }
)

;; Attendance tracking
(define-map attendance-records
  { lecture-id: uint, attendee: principal }
  {
    registered-at: uint,
    attended: bool,
    tokens-earned: uint,
    feedback-rating: (optional uint)
  }
)

;; Lecture registrations
(define-map lecture-registrations
  { lecture-id: uint, attendee: principal }
  { registered-at: uint, paid-fee: uint }
)

;; Attendee token balances
(define-map attendee-balances
  { attendee: principal }
  { token-balance: uint, total-lectures-attended: uint }
)

;; Expert earnings tracking
(define-map expert-earnings
  { expert: principal }
  { total-earned: uint, pending-withdrawal: uint }
)

;; Public Functions

;; Register as an expert
(define-public (register-expert (name (string-ascii 100)) (bio (string-ascii 500)))
  (let (
    (stake-amount (var-get min-stake-amount))
  )
    (asserts! (>= (stx-get-balance tx-sender) stake-amount) err-insufficient-balance)
    (asserts! (is-none (map-get? experts { expert: tx-sender })) err-already-exists)
    
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set experts
      { expert: tx-sender }
      {
        name: name,
        bio: bio,
        stake-amount: stake-amount,
        total-lectures: u0,
        reputation-score: u100,
        is-active: true
      }
    )
    
    (ok true)
  )
)

;; Create a new lecture
(define-public (create-lecture 
  (title (string-ascii 200))
  (description (string-ascii 1000))
  (category (string-ascii 50))
  (max-attendees uint)
  (start-block uint)
  (end-block uint)
  (token-reward uint)
  (registration-fee uint)
)
  (let (
    (lecture-id (var-get next-lecture-id))
    (expert-data (unwrap! (map-get? experts { expert: tx-sender }) err-unauthorized))
  )
    (asserts! (get is-active expert-data) err-unauthorized)
    (asserts! (> start-block block-height) err-invalid-input)
    (asserts! (> end-block start-block) err-invalid-input)
    (asserts! (> max-attendees u0) err-invalid-input)
    
    (map-set lectures
      { lecture-id: lecture-id }
      {
        expert: tx-sender,
        title: title,
        description: description,
        category: category,
        max-attendees: max-attendees,
        current-attendees: u0,
        start-block: start-block,
        end-block: end-block,
        token-reward: token-reward,
        registration-fee: registration-fee,
        status: "scheduled",
        total-earnings: u0
      }
    )
    
    (var-set next-lecture-id (+ lecture-id u1))
    
    ;; Update expert stats
    (map-set experts
      { expert: tx-sender }
      (merge expert-data { total-lectures: (+ (get total-lectures expert-data) u1) })
    )
    
    (ok lecture-id)
  )
)

;; Register for a lecture
(define-public (register-for-lecture (lecture-id uint))
  (let (
    (lecture-data (unwrap! (map-get? lectures { lecture-id: lecture-id }) err-not-found))
    (registration-fee (get registration-fee lecture-data))
  )
    (asserts! (is-none (map-get? lecture-registrations { lecture-id: lecture-id, attendee: tx-sender })) err-already-registered)
    (asserts! (< (get current-attendees lecture-data) (get max-attendees lecture-data)) err-registration-closed)
    (asserts! (< block-height (get start-block lecture-data)) err-registration-closed)
    (asserts! (is-eq (get status lecture-data) "scheduled") err-lecture-not-active)
    
    ;; Pay registration fee if required
    (if (> registration-fee u0)
      (begin
        (asserts! (>= (stx-get-balance tx-sender) registration-fee) err-insufficient-balance)
        (try! (stx-transfer? registration-fee tx-sender (get expert lecture-data)))
      )
      true
    )
    
    ;; Register attendee
    (map-set lecture-registrations
      { lecture-id: lecture-id, attendee: tx-sender }
      { registered-at: block-height, paid-fee: registration-fee }
    )
    
    ;; Update lecture attendee count
    (map-set lectures
      { lecture-id: lecture-id }
      (merge lecture-data { 
        current-attendees: (+ (get current-attendees lecture-data) u1),
        total-earnings: (+ (get total-earnings lecture-data) registration-fee)
      })
    )
    
    (ok true)
  )
)

;; Mark attendance (called by expert or contract owner)
(define-public (mark-attendance (lecture-id uint) (attendee principal))
  (let (
    (lecture-data (unwrap! (map-get? lectures { lecture-id: lecture-id }) err-not-found))
    (registration (unwrap! (map-get? lecture-registrations { lecture-id: lecture-id, attendee: attendee }) err-not-registered))
    (token-reward (get token-reward lecture-data))
  )
    (asserts! (or (is-eq tx-sender (get expert lecture-data)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (>= block-height (get start-block lecture-data)) err-lecture-not-active)
    (asserts! (<= block-height (get end-block lecture-data)) err-lecture-ended)
    (asserts! (is-none (map-get? attendance-records { lecture-id: lecture-id, attendee: attendee })) err-already-attended)
    
    ;; Record attendance
    (map-set attendance-records
      { lecture-id: lecture-id, attendee: attendee }
      {
        registered-at: (get registered-at registration),
        attended: true,
        tokens-earned: token-reward,
        feedback-rating: none
      }
    )
    
    ;; Update attendee balance
    (let (
      (current-balance (default-to { token-balance: u0, total-lectures-attended: u0 } 
                                 (map-get? attendee-balances { attendee: attendee })))
    )
      (map-set attendee-balances
        { attendee: attendee }
        {
          token-balance: (+ (get token-balance current-balance) token-reward),
          total-lectures-attended: (+ (get total-lectures-attended current-balance) u1)
        }
      )
    )
    
    (ok true)
  )
)

;; Submit feedback for a lecture
(define-public (submit-feedback (lecture-id uint) (rating uint))
  (let (
    (attendance (unwrap! (map-get? attendance-records { lecture-id: lecture-id, attendee: tx-sender }) err-not-found))
  )
    (asserts! (get attended attendance) err-unauthorized)
    (asserts! (<= rating u5) err-invalid-input)
    
    (map-set attendance-records
      { lecture-id: lecture-id, attendee: tx-sender }
      (merge attendance { feedback-rating: (some rating) })
    )
    
    (ok true)
  )
)

;; Start lecture (expert only)
(define-public (start-lecture (lecture-id uint))
  (let (
    (lecture-data (unwrap! (map-get? lectures { lecture-id: lecture-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get expert lecture-data)) err-unauthorized)
    (asserts! (>= block-height (get start-block lecture-data)) err-lecture-not-active)
    (asserts! (is-eq (get status lecture-data) "scheduled") err-invalid-input)
    
    (map-set lectures
      { lecture-id: lecture-id }
      (merge lecture-data { status: "active" })
    )
    
    (ok true)
  )
)

;; End lecture (expert only)
(define-public (end-lecture (lecture-id uint))
  (let (
    (lecture-data (unwrap! (map-get? lectures { lecture-id: lecture-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get expert lecture-data)) err-unauthorized)
    (asserts! (is-eq (get status lecture-data) "active") err-invalid-input)
    
    (map-set lectures
      { lecture-id: lecture-id }
      (merge lecture-data { status: "ended" })
    )
    
    (ok true)
  )
)

;; Withdraw expert earnings
(define-public (withdraw-earnings)
  (let (
    (expert-data (unwrap! (map-get? experts { expert: tx-sender }) err-unauthorized))
    (earnings-data (default-to { total-earned: u0, pending-withdrawal: u0 } 
                              (map-get? expert-earnings { expert: tx-sender })))
    (withdrawal-amount (get pending-withdrawal earnings-data))
  )
    (asserts! (> withdrawal-amount u0) err-insufficient-balance)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender tx-sender)))
    
    (map-set expert-earnings
      { expert: tx-sender }
      (merge earnings-data { pending-withdrawal: u0 })
    )
    
    (ok withdrawal-amount)
  )
)

;; Read-only Functions

;; Get expert info
(define-read-only (get-expert-info (expert principal))
  (map-get? experts { expert: expert })
)

;; Get lecture info
(define-read-only (get-lecture-info (lecture-id uint))
  (map-get? lectures { lecture-id: lecture-id })
)

;; Get attendance record
(define-read-only (get-attendance-record (lecture-id uint) (attendee principal))
  (map-get? attendance-records { lecture-id: lecture-id, attendee: attendee })
)

;; Get attendee balance
(define-read-only (get-attendee-balance (attendee principal))
  (map-get? attendee-balances { attendee: attendee })
)

;; Check if registered for lecture
(define-read-only (is-registered-for-lecture (lecture-id uint) (attendee principal))
  (is-some (map-get? lecture-registrations { lecture-id: lecture-id, attendee: attendee }))
)

;; Get next lecture ID
(define-read-only (get-next-lecture-id)
  (var-get next-lecture-id)
)

;; Admin Functions

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-input) ;; Max 10%
    (var-set platform-fee new-fee)
    (ok true)
  )
)

;; Update minimum stake (owner only)
(define-public (set-min-stake-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-stake-amount new-amount)
    (ok true)
  )
)