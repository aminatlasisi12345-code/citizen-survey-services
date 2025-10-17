(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SURVEY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_RESPONSE_NOT_FOUND (err u103))
(define-constant ERR_SURVEY_CLOSED (err u104))

(define-map citizen-surveys
  { survey-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    coordinator: principal,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20),
    target-participants: uint,
    current-participants: uint,
    survey-type: (string-ascii 50)
  }
)

(define-map survey-questions
  { survey-id: uint, question-id: uint }
  {
    question-text: (string-ascii 200),
    question-type: (string-ascii 30),
    required: bool,
    response-options: (string-ascii 300)
  }
)

(define-map citizen-responses
  { survey-id: uint, respondent: principal }
  {
    submission-date: uint,
    responses: (string-ascii 500),
    demographics: (string-ascii 100),
    completion-status: (string-ascii 20)
  }
)

(define-map survey-analytics
  { survey-id: uint }
  {
    total-responses: uint,
    completion-rate: uint,
    avg-satisfaction: uint,
    key-findings: (string-ascii 300),
    analysis-date: uint
  }
)

(define-data-var next-survey-id uint u1)
(define-data-var next-question-id uint u1)

(define-public (create-citizen-survey
  (title (string-ascii 100))
  (target-participants uint))
  (let ((survey-id (var-get next-survey-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> target-participants u0) ERR_INVALID_DATA)
    (map-set citizen-surveys
      { survey-id: survey-id }
      {
        title: title,
        description: "Community feedback survey",
        coordinator: tx-sender,
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height u1440),
        status: "active",
        target-participants: target-participants,
        current-participants: u0,
        survey-type: "general"
      })
    (var-set next-survey-id (+ survey-id u1))
    (ok survey-id)))

(define-public (submit-citizen-response
  (survey-id uint)
  (responses (string-ascii 500)))
  (let ((survey (unwrap! (map-get? citizen-surveys { survey-id: survey-id }) ERR_SURVEY_NOT_FOUND)))
    (asserts! (is-eq (get status survey) "active") ERR_SURVEY_CLOSED)
    (asserts! (<= stacks-block-height (get end-date survey)) ERR_SURVEY_CLOSED)
    (map-set citizen-responses
      { survey-id: survey-id, respondent: tx-sender }
      {
        submission-date: stacks-block-height,
        responses: responses,
        demographics: "unspecified",
        completion-status: "completed"
      })
    (map-set citizen-surveys
      { survey-id: survey-id }
      (merge survey {
        current-participants: (+ (get current-participants survey) u1)
      }))
    (ok true)))

(define-read-only (get-citizen-survey (survey-id uint))
  (map-get? citizen-surveys { survey-id: survey-id }))

(define-read-only (get-survey-question (survey-id uint) (question-id uint))
  (map-get? survey-questions { survey-id: survey-id, question-id: question-id }))

(define-read-only (get-citizen-response (survey-id uint) (respondent principal))
  (map-get? citizen-responses { survey-id: survey-id, respondent: respondent }))

(define-read-only (get-survey-status (survey-id uint))
  (match (map-get? citizen-surveys { survey-id: survey-id })
    survey (ok (get status survey))
    (err ERR_SURVEY_NOT_FOUND)))

(define-read-only (get-next-survey-id)
  (var-get next-survey-id))
