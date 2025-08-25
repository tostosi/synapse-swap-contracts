;; Synapse Swap - Neural Network Knowledge Exchange

;; ==========================================
;; Section 1: Protocol Error Constants
;; ==========================================
(define-constant admin-only-error (err u200))
(define-constant insufficient-tokens-error (err u201))
(define-constant invalid-expertise-error (err u202))
(define-constant invalid-compensation-error (err u203))
(define-constant capacity-threshold-reached-error (err u204))
(define-constant restricted-participant-error (err u205))
(define-constant fee-limit-error (err u212))
(define-constant invalid-capacity-error (err u213))
(define-constant capacity-threshold-error (err u214))
(define-constant invalid-assessment-error (err u215))
(define-constant deposit-amount-error (err u210))
(define-constant expertise-limit-error (err u211))

;; ==========================================
;; Section 2: Protocol Configuration
;; ==========================================
(define-constant protocol-admin tx-sender)
(define-data-var expertise-compensation uint u10) ;; Compensation per unit of expertise (microstacks)
(define-data-var expertise-capacity-maximum uint u100) ;; Maximum expertise capacity per participant
(define-data-var protocol-commission uint u10) ;; Commission percentage collected by protocol (10%)
(define-data-var global-expertise-capacity uint u0) ;; Total available expertise capacity
(define-data-var maximum-expertise-threshold uint u1000) ;; Global threshold for expertise capacity

;; ==========================================
;; Section 3: Primary Data Storage
;; ==========================================
(define-map participant-expertise-holdings principal uint) ;; Participant's expertise balance in time units
(define-map participant-token-holdings principal uint) ;; Participant's token balance
(define-map expertise-offerings {participant: principal} {time-units: uint, compensation: uint})
(define-map participant-assessments {provider: principal, assessor: principal} uint)
(define-map participant-assessment-count principal uint)
(define-map participant-assessment-sum principal uint)
(define-map exchange-requests 
  {request-id: uint} 
  {
    requester: principal,
    provider: principal,
    time-units: uint,
    compensation: uint,
    status: uint, ;; 0=pending, 1=accepted, 2=rejected, 3=completed
    initiated-at: uint
  }
)
(define-data-var request-counter uint u1)

;; ==========================================
;; Section 4: Internal Protocol Functions
;; ==========================================

;; Calculate protocol commission for a given amount
;; @param transaction-amount: amount for which commission is calculated
;; @returns commission amount based on protocol commission rate
(define-private (calculate-commission (transaction-amount uint))
  (/ (* transaction-amount (var-get protocol-commission)) u100))

;; Adjust global expertise capacity
;; @param adjustment: the amount to adjust (positive or negative)
;; @returns success or error if threshold would be exceeded
(define-private (adjust-expertise-capacity (adjustment int))
  (let (
    (current-capacity (var-get global-expertise-capacity))
    (new-capacity (if (< adjustment 0)
                     (if (>= current-capacity (to-uint (- 0 adjustment)))
                         (- current-capacity (to-uint (- 0 adjustment)))
                         u0)
                     (+ current-capacity (to-uint adjustment))))
  )
    (asserts! (<= new-capacity (var-get maximum-expertise-threshold)) capacity-threshold-reached-error)
    (var-set global-expertise-capacity new-capacity)
    (ok true)))

;; ==========================================
;; Section 5: Participant Registration Functions
;; ==========================================

;; Register new expertise time units
;; @param time-units: the number of expertise time units to register
;; @returns new expertise balance after registration
(define-public (register-expertise (time-units uint))
  (let (
    (current-balance (default-to u0 (map-get? participant-expertise-holdings tx-sender)))
    (max-capacity (var-get expertise-capacity-maximum))
    (new-balance (+ current-balance time-units))
  )
    (asserts! (> time-units u0) invalid-expertise-error) ;; Ensure time units are greater than 0
    (asserts! (<= new-balance max-capacity) expertise-limit-error) ;; Ensure participant doesn't exceed maximum capacity
    (map-set participant-expertise-holdings tx-sender new-balance)
    (ok new-balance)))

;; Deposit tokens into participant account
;; @param amount: the amount of tokens (in microtokens) to deposit
;; @returns new token balance after deposit
(define-public (deposit-tokens (amount uint))
  (let (
    (participant tx-sender)
    (current-balance (default-to u0 (map-get? participant-token-holdings participant)))
    (new-balance (+ current-balance amount))
  )
    (asserts! (> amount u0) deposit-amount-error) ;; Ensure deposit amount is greater than 0
    (try! (stx-transfer? amount participant (as-contract tx-sender)))
    (map-set participant-token-holdings participant new-balance)
    (ok new-balance)))

;; ==========================================
;; Section 6: Expertise Offering Management
;; ==========================================

;; Publish expertise for exchange
;; @param time-units: number of time units being offered
;; @param compensation: requested compensation per time unit
;; @returns success or error if parameters invalid
(define-public (publish-expertise-offering (time-units uint) (compensation uint))
  (let (
    (current-balance (default-to u0 (map-get? participant-expertise-holdings tx-sender)))
    (current-offering (get time-units (default-to {time-units: u0, compensation: u0} (map-get? expertise-offerings {participant: tx-sender}))))
    (new-offering-amount (+ time-units current-offering))
  )
    (asserts! (> time-units u0) invalid-expertise-error) ;; Ensure time units are greater than 0
    (asserts! (> compensation u0) invalid-compensation-error) ;; Ensure compensation is greater than 0
    (asserts! (>= current-balance new-offering-amount) insufficient-tokens-error)
    (try! (adjust-expertise-capacity (to-int time-units)))
    (map-set expertise-offerings {participant: tx-sender} {time-units: new-offering-amount, compensation: compensation})
    (ok true)))

;; Withdraw expertise from exchange
;; @param time-units: number of time units to withdraw from offering
;; @returns success or error if withdrawal exceeds available offering
(define-public (withdraw-expertise-offering (time-units uint))
  (let (
    (current-offering (get time-units (default-to {time-units: u0, compensation: u0} (map-get? expertise-offerings {participant: tx-sender}))))
  )
    (asserts! (>= current-offering time-units) insufficient-tokens-error)
    (try! (adjust-expertise-capacity (to-int (- time-units))))
    (map-set expertise-offerings {participant: tx-sender} 
             {time-units: (- current-offering time-units), compensation: (get compensation (default-to {time-units: u0, compensation: u0} (map-get? expertise-offerings {participant: tx-sender})))})
    (ok true)))

;; ==========================================
;; Section 7: Expertise Exchange Functions
;; ==========================================

;; Execute expertise exchange between participants
;; @param provider: principal of the expertise provider
;; @param time-units: number of time units being exchanged
;; @returns success or error based on exchange conditions
(define-public (execute-expertise-exchange (provider principal) (time-units uint))
  (let (
    (exchange-details (default-to {time-units: u0, compensation: u0} (map-get? expertise-offerings {participant: provider})))
    (transaction-value (* time-units (get compensation exchange-details)))
    (protocol-fee (calculate-commission transaction-value))
    (total-cost (+ transaction-value protocol-fee))
    (provider-expertise (default-to u0 (map-get? participant-expertise-holdings provider)))
    (requester-balance (default-to u0 (map-get? participant-token-holdings tx-sender)))
    (provider-balance (default-to u0 (map-get? participant-token-holdings provider)))
  )
    (asserts! (not (is-eq tx-sender provider)) restricted-participant-error)
    (asserts! (> time-units u0) invalid-expertise-error) ;; Ensure time units are greater than 0
    (asserts! (>= (get time-units exchange-details) time-units) insufficient-tokens-error)
    (asserts! (>= provider-expertise time-units) insufficient-tokens-error)
    (asserts! (>= requester-balance total-cost) insufficient-tokens-error)

    ;; Update provider's expertise balance and available expertise
    (map-set participant-expertise-holdings provider (- provider-expertise time-units))
    (map-set expertise-offerings {participant: provider} 
             {time-units: (- (get time-units exchange-details) time-units), compensation: (get compensation exchange-details)})

    ;; Update requester's token and expertise balance
    (map-set participant-token-holdings tx-sender (- requester-balance total-cost))
    (map-set participant-expertise-holdings tx-sender (+ (default-to u0 (map-get? participant-expertise-holdings tx-sender)) time-units))

    ;; Update provider's token balance
    (map-set participant-token-holdings provider (+ provider-balance transaction-value))

    ;; Update protocol admin's balance for the fee
    (map-set participant-token-holdings protocol-admin (+ (default-to u0 (map-get? participant-token-holdings protocol-admin)) protocol-fee))

    (ok true)))

;; ==========================================
;; Section 8: Protocol Administration
;; ==========================================

;; Update protocol parameters
;; @param new-compensation-rate: new base compensation rate per time unit
;; @param new-max-capacity: new maximum expertise capacity per participant
;; @param new-commission: new protocol commission percentage
;; @param new-threshold: new global threshold for expertise capacity
;; @returns success or error if parameters invalid
(define-public (update-protocol-parameters (new-compensation-rate uint) (new-max-capacity uint) (new-commission uint) (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender protocol-admin) admin-only-error)
    (asserts! (<= new-commission u100) fee-limit-error) ;; Ensure commission is not greater than 100%
    (asserts! (> new-compensation-rate u0) invalid-compensation-error) ;; Ensure compensation rate is greater than 0
    (asserts! (> new-max-capacity u0) invalid-capacity-error) ;; Ensure max capacity is greater than 0
    (asserts! (>= new-threshold (var-get global-expertise-capacity)) capacity-threshold-error) ;; Ensure new threshold not less than current capacity

    (var-set expertise-compensation new-compensation-rate)
    (var-set expertise-capacity-maximum new-max-capacity)
    (var-set protocol-commission new-commission)
    (var-set maximum-expertise-threshold new-threshold)

    (ok true)))

;; ==========================================
;; Section 9: Provider Quality Assessment System
;; ==========================================

;; Submit assessment for expertise provider
;; @param provider: the principal of the provider being assessed
;; @param assessment: the assessment score (1-5) given to the provider
;; @returns success or error if assessment parameters invalid
(define-public (submit-provider-assessment (provider principal) (assessment uint))
  (let (
    (assessor tx-sender)
    (current-assessment (default-to u0 (map-get? participant-assessments {provider: provider, assessor: assessor})))
    (assessment-count (default-to u0 (map-get? participant-assessment-count provider)))
    (assessment-sum (default-to u0 (map-get? participant-assessment-sum provider)))
    (new-count (if (is-eq current-assessment u0) (+ assessment-count u1) assessment-count))
    (new-sum (+ (- assessment-sum current-assessment) assessment))
  )
    (asserts! (not (is-eq assessor provider)) restricted-participant-error) ;; Participants cannot assess themselves
    (asserts! (and (>= assessment u1) (<= assessment u5)) invalid-assessment-error) ;; Ensure assessment is between 1 and 5

    ;; Update assessment records
    (map-set participant-assessments {provider: provider, assessor: assessor} assessment)
    (map-set participant-assessment-count provider new-count)
    (map-set participant-assessment-sum provider new-sum)

    (ok true)))

;; ==========================================
;; Section 10: Expertise Exchange Proposal System
;; ==========================================

;; Initialize expertise exchange proposal
;; @param provider: principal of the expertise provider
;; @param time-units: number of time units requested
;; @param proposed-compensation: compensation proposed for the exchange
;; @returns proposal ID or error if proposal parameters invalid
(define-public (initialize-exchange-proposal (provider principal) (time-units uint) (proposed-compensation uint))
  (let (
    (requester tx-sender)
    (proposal-id (var-get request-counter))
    (exchange-details (default-to {time-units: u0, compensation: u0} (map-get? expertise-offerings {participant: provider})))
    (transaction-value (* time-units proposed-compensation))
    (calculated-commission (calculate-commission transaction-value))
    (total-cost (+ transaction-value calculated-commission))
    (requester-balance (default-to u0 (map-get? participant-token-holdings requester)))
  )
    (asserts! (not (is-eq requester provider)) restricted-participant-error) ;; Cannot create proposal for yourself
    (asserts! (> time-units u0) invalid-expertise-error) ;; Ensure time units are greater than 0
    (asserts! (>= (get time-units exchange-details) time-units) insufficient-tokens-error) ;; Provider has enough expertise
    (asserts! (> proposed-compensation u0) invalid-compensation-error) ;; Ensure compensation is greater than 0
    (asserts! (>= requester-balance total-cost) insufficient-tokens-error) ;; Requester has sufficient balance

    ;; Create the exchange proposal
    (map-set exchange-requests
      {request-id: proposal-id}
      {
        requester: requester,
        provider: provider,
        time-units: time-units,
        compensation: proposed-compensation,
        status: u0, ;; pending status
        initiated-at: block-height
      }
    )

    ;; Reserve requester tokens for the proposal
    (map-set participant-token-holdings requester (- requester-balance total-cost))

    ;; Increment proposal counter
    (var-set request-counter (+ proposal-id u1))

    (ok proposal-id)))

