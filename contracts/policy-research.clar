
(define-map policies
  { policy-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 200),
    policy-type: (string-ascii 50),
    status: (string-ascii 20),
    created-by: principal,
    impact-score: uint
  }
)

(define-map policy-evaluations
  { evaluation-id: uint }
  {
    policy-id: uint,
    evaluator: principal,
    feasibility-rating: uint,
    environmental-impact: uint,
    economic-benefit: uint,
    recommendation: (string-ascii 50)
  }
)

(define-map stakeholder-positions
  { stakeholder-id: uint }
  {
    stakeholder-name: (string-ascii 50),
    policy-id: uint,
    position: (string-ascii 30),
    supporting-points: (string-ascii 150),
    engagement-level: (string-ascii 20)
  }
)

(define-map impact-assessments
  { assessment-id: uint }
  {
    policy-id: uint,
    methodology: (string-ascii 50),
    social-impact: uint,
    financial-impact: uint,
    environmental-impact: uint,
    timeframe: (string-ascii 20)
  }
)

(define-data-var policy-counter uint u0)
(define-data-var evaluation-counter uint u0)
(define-data-var stakeholder-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var research-director principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-POLICY-NOT-FOUND (err u404))
(define-constant ERR-INVALID-RATING (err u400))
(define-constant ERR-POLICY-EXISTS (err u409))

(define-public (create-policy (title (string-ascii 100)) (description (string-ascii 200)) (policy-type (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get research-director)) ERR-UNAUTHORIZED)
    (let ((policy-id (var-get policy-counter)))
      (map-set policies
        { policy-id: policy-id }
        {
          title: title,
          description: description,
          policy-type: policy-type,
          status: "under-review",
          created-by: tx-sender,
          impact-score: u0
        }
      )
      (var-set policy-counter (+ policy-id u1))
      (ok policy-id)
    )
  )
)

(define-public (add-policy-evaluation (policy-id uint) (feasibility uint) (environmental uint) (economic uint) (recommendation (string-ascii 50)))
  (let ((policy (map-get? policies { policy-id: policy-id })))
    (match policy
      policy-data
        (begin
          (asserts! (and (<= feasibility u100) (<= environmental u100) (<= economic u100)) ERR-INVALID-RATING)
          (let ((evaluation-id (var-get evaluation-counter)))
            (map-set policy-evaluations
              { evaluation-id: evaluation-id }
              {
                policy-id: policy-id,
                evaluator: tx-sender,
                feasibility-rating: feasibility,
                environmental-impact: environmental,
                economic-benefit: economic,
                recommendation: recommendation
              }
            )
            (var-set evaluation-counter (+ evaluation-id u1))
            (ok evaluation-id)
          )
        )
      ERR-POLICY-NOT-FOUND
    )
  )
)

(define-public (register-stakeholder (stakeholder-name (string-ascii 50)) (policy-id uint) (position (string-ascii 30)) (supporting-points (string-ascii 150)))
  (begin
    (asserts! (is-eq tx-sender (var-get research-director)) ERR-UNAUTHORIZED)
    (let ((stakeholder-id (var-get stakeholder-counter)))
      (map-set stakeholder-positions
        { stakeholder-id: stakeholder-id }
        {
          stakeholder-name: stakeholder-name,
          policy-id: policy-id,
          position: position,
          supporting-points: supporting-points,
          engagement-level: "registered"
        }
      )
      (var-set stakeholder-counter (+ stakeholder-id u1))
      (ok stakeholder-id)
    )
  )
)

(define-public (conduct-impact-assessment (policy-id uint) (methodology (string-ascii 50)) (social uint) (financial uint) (environmental uint) (timeframe (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender (var-get research-director)) ERR-UNAUTHORIZED)
    (asserts! (and (<= social u100) (<= financial u100) (<= environmental u100)) ERR-INVALID-RATING)
    (let ((assessment-id (var-get assessment-counter)))
      (map-set impact-assessments
        { assessment-id: assessment-id }
        {
          policy-id: policy-id,
          methodology: methodology,
          social-impact: social,
          financial-impact: financial,
          environmental-impact: environmental,
          timeframe: timeframe
        }
      )
      (var-set assessment-counter (+ assessment-id u1))
      (ok assessment-id)
    )
  )
)

(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
  (let ((policy (map-get? policies { policy-id: policy-id })))
    (match policy
      policy-data
        (begin
          (asserts! (is-eq tx-sender (var-get research-director)) ERR-UNAUTHORIZED)
          (map-set policies
            { policy-id: policy-id }
            (merge policy-data { status: new-status })
          )
          (ok true)
        )
      ERR-POLICY-NOT-FOUND
    )
  )
)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-evaluation (evaluation-id uint))
  (map-get? policy-evaluations { evaluation-id: evaluation-id })
)

(define-read-only (get-stakeholder (stakeholder-id uint))
  (map-get? stakeholder-positions { stakeholder-id: stakeholder-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? impact-assessments { assessment-id: assessment-id })
)

(define-read-only (get-policy-count)
  (var-get policy-counter)
)

