;; Agricultural Real Estate Appraisal Contract

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_APPRAISAL_NOT_FOUND (err u102))
(define-constant ERR_INVALID_VALUATION (err u103))
(define-constant ERR_COMPARABLE_NOT_FOUND (err u104))
(define-constant ERR_SOIL_TEST_NOT_FOUND (err u105))

(define-data-var next-property-id uint u1)
(define-data-var next-appraisal-id uint u1)
(define-data-var next-comparable-id uint u1)
(define-data-var next-soil-test-id uint u1)

(define-map agricultural-properties
  uint
  {
    owner: principal,
    property-name: (string-ascii 100),
    location: (string-ascii 200),
    total-acreage: uint,
    tillable-acres: uint,
    property-type: (string-ascii 50),
    zoning: (string-ascii 30),
    water-rights: bool,
    improvements: (string-ascii 300),
    registered-at: uint
  }
)

(define-map property-appraisals
  uint
  {
    property-id: uint,
    appraiser: principal,
    appraisal-date: uint,
    market-approach-value: uint,
    income-approach-value: uint,
    cost-approach-value: uint,
    final-appraised-value: uint,
    appraisal-method: (string-ascii 50),
    report-status: (string-ascii 20)
  }
)

(define-map comparable-sales
  uint
  {
    appraisal-id: uint,
    sale-date: uint,
    sale-price: uint,
    property-size: uint,
    location-proximity: uint,
    property-characteristics: (string-ascii 200),
    adjustment-factors: (string-ascii 200),
    adjusted-price-per-acre: uint
  }
)

(define-map income-assessments
  uint
  {
    property-id: uint,
    assessor: principal,
    annual-gross-income: uint,
    operating-expenses: uint,
    net-operating-income: uint,
    capitalization-rate: uint,
    income-multiplier: uint,
    crop-yield-history: (list 5 uint),
    assessment-date: uint
  }
)

(define-map soil-evaluations
  uint
  {
    property-id: uint,
    evaluator: principal,
    soil-type: (string-ascii 50),
    productivity-index: uint,
    drainage-classification: (string-ascii 30),
    erosion-factor: uint,
    ph-level: uint,
    organic-matter-content: uint,
    evaluation-date: uint
  }
)

(define-map authorized-appraisers principal bool)
(define-map appraisal-access-permissions {property-id: uint, appraiser: principal} bool)

(define-public (add-appraiser (appraiser principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-appraisers appraiser true))
  )
)

(define-public (register-property
  (property-name (string-ascii 100))
  (location (string-ascii 200))
  (total-acreage uint)
  (tillable-acres uint)
  (property-type (string-ascii 50))
  (zoning (string-ascii 30))
  (water-rights bool)
  (improvements (string-ascii 300))
)
  (let ((property-id (var-get next-property-id)))
    (map-set agricultural-properties property-id {
      owner: tx-sender,
      property-name: property-name,
      location: location,
      total-acreage: total-acreage,
      tillable-acres: tillable-acres,
      property-type: property-type,
      zoning: zoning,
      water-rights: water-rights,
      improvements: improvements,
      registered-at: stacks-block-height
    })
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (grant-appraisal-access (property-id uint) (appraiser principal))
  (let ((property-data (unwrap! (map-get? agricultural-properties property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner property-data)) ERR_NOT_AUTHORIZED)
    (ok (map-set appraisal-access-permissions {property-id: property-id, appraiser: appraiser} true))
  )
)

(define-public (conduct-property-appraisal
  (property-id uint)
  (market-approach-value uint)
  (income-approach-value uint)
  (cost-approach-value uint)
  (final-appraised-value uint)
  (appraisal-method (string-ascii 50))
)
  (begin
    (asserts! (default-to false (map-get? authorized-appraisers tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? appraisal-access-permissions {property-id: property-id, appraiser: tx-sender})) ERR_NOT_AUTHORIZED)
    (asserts! (> final-appraised-value u0) ERR_INVALID_VALUATION)
    (let ((appraisal-id (var-get next-appraisal-id)))
      (map-set property-appraisals appraisal-id {
        property-id: property-id,
        appraiser: tx-sender,
        appraisal-date: stacks-block-height,
        market-approach-value: market-approach-value,
        income-approach-value: income-approach-value,
        cost-approach-value: cost-approach-value,
        final-appraised-value: final-appraised-value,
        appraisal-method: appraisal-method,
        report-status: "COMPLETED"
      })
      (var-set next-appraisal-id (+ appraisal-id u1))
      (ok appraisal-id)
    )
  )
)

(define-public (add-comparable-sale
  (appraisal-id uint)
  (sale-date uint)
  (sale-price uint)
  (property-size uint)
  (location-proximity uint)
  (property-characteristics (string-ascii 200))
  (adjustment-factors (string-ascii 200))
  (adjusted-price-per-acre uint)
)
  (let ((appraisal-data (unwrap! (map-get? property-appraisals appraisal-id) ERR_APPRAISAL_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get appraiser appraisal-data)) ERR_NOT_AUTHORIZED)
    (let ((comparable-id (var-get next-comparable-id)))
      (map-set comparable-sales comparable-id {
        appraisal-id: appraisal-id,
        sale-date: sale-date,
        sale-price: sale-price,
        property-size: property-size,
        location-proximity: location-proximity,
        property-characteristics: property-characteristics,
        adjustment-factors: adjustment-factors,
        adjusted-price-per-acre: adjusted-price-per-acre
      })
      (var-set next-comparable-id (+ comparable-id u1))
      (ok comparable-id)
    )
  )
)

(define-public (assess-income-potential
  (property-id uint)
  (annual-gross-income uint)
  (operating-expenses uint)
  (capitalization-rate uint)
  (income-multiplier uint)
  (crop-yield-history (list 5 uint))
)
  (begin
    (asserts! (default-to false (map-get? authorized-appraisers tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? appraisal-access-permissions {property-id: property-id, appraiser: tx-sender})) ERR_NOT_AUTHORIZED)
    (let ((assessment-id property-id))
      (map-set income-assessments assessment-id {
        property-id: property-id,
        assessor: tx-sender,
        annual-gross-income: annual-gross-income,
        operating-expenses: operating-expenses,
        net-operating-income: (- annual-gross-income operating-expenses),
        capitalization-rate: capitalization-rate,
        income-multiplier: income-multiplier,
        crop-yield-history: crop-yield-history,
        assessment-date: stacks-block-height
      })
      (ok assessment-id)
    )
  )
)

(define-public (evaluate-soil-quality
  (property-id uint)
  (soil-type (string-ascii 50))
  (productivity-index uint)
  (drainage-classification (string-ascii 30))
  (erosion-factor uint)
  (ph-level uint)
  (organic-matter-content uint)
)
  (begin
    (asserts! (default-to false (map-get? authorized-appraisers tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? appraisal-access-permissions {property-id: property-id, appraiser: tx-sender})) ERR_NOT_AUTHORIZED)
    (let ((soil-test-id (var-get next-soil-test-id)))
      (map-set soil-evaluations soil-test-id {
        property-id: property-id,
        evaluator: tx-sender,
        soil-type: soil-type,
        productivity-index: productivity-index,
        drainage-classification: drainage-classification,
        erosion-factor: erosion-factor,
        ph-level: ph-level,
        organic-matter-content: organic-matter-content,
        evaluation-date: stacks-block-height
      })
      (var-set next-soil-test-id (+ soil-test-id u1))
      (ok soil-test-id)
    )
  )
)

(define-read-only (get-property-info (property-id uint))
  (map-get? agricultural-properties property-id)
)

(define-read-only (get-appraisal-report (appraisal-id uint))
  (map-get? property-appraisals appraisal-id)
)

(define-read-only (get-comparable-sale (comparable-id uint))
  (map-get? comparable-sales comparable-id)
)

(define-read-only (get-income-assessment (property-id uint))
  (map-get? income-assessments property-id)
)

(define-read-only (get-soil-evaluation (soil-test-id uint))
  (map-get? soil-evaluations soil-test-id)
)

(define-read-only (check-appraisal-access (property-id uint) (appraiser principal))
  (default-to false (map-get? appraisal-access-permissions {property-id: property-id, appraiser: appraiser}))
)

(define-read-only (is-authorized-appraiser (appraiser principal))
  (default-to false (map-get? authorized-appraisers appraiser))
)

(define-read-only (calculate-value-per-acre (total-value uint) (acreage uint))
  (if (> acreage u0)
    (/ total-value acreage)
    u0
  )
)
