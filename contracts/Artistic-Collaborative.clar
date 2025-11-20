;; Artistic Collaborative - Art project collaboration and funding platform
;; Artists earn tokens through collaborative project validation and community funding

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ALREADY_CONTRIBUTED (err u104))
(define-constant ERR_ALREADY_EVALUATED (err u105))
(define-constant ERR_SELF_EVALUATION (err u106))
(define-constant ERR_EMPTY_STRING (err u107))
(define-constant ERR_INVALID_IMPACT (err u108))
(define-constant ERR_INVALID_PROJECT_ID (err u109))
(define-constant ERR_EMPTY_MANIFEST (err u110))

;; Constants
(define-constant MAX_IMPACT u5)
(define-constant CONTRIBUTION_REWARD u12)
(define-constant EXHIBITION_REWARD u30)
(define-constant LEGACY_REWARD u75)

;; Data maps
(define-map artists
  { artist-id: principal }
  { pseudonym: (string-ascii 50), medium: (string-ascii 20), reputation: uint, tokens: uint, featured: bool }
)

(define-map art-projects
  { project-id: uint }
  { 
    creator: principal, 
    title: (string-ascii 500), 
    manifest-hash: (buff 32),
    timestamp: uint, 
    exhibited: bool,
    contribution-count: uint,
    collaboration-count: uint,
    impact-rating: uint,
    evaluation-count: uint
  }
)

(define-map project-contributions
  { project-id: uint, contributor: principal }
  { contributed: bool }
)

(define-map collaborations
  { project-id: uint, collaborator: principal }
  { collaboration-level: uint, collab-date: uint }
)

(define-map impact-evaluations
  { project-id: uint, evaluator: principal }
  { impact: uint }
)

;; Variables
(define-data-var next-project-id uint u1)
(define-data-var action-counter uint u0)

;; Helper functions
(define-private (is-valid-project-id (project-id uint))
  (< project-id (var-get next-project-id))
)

;; Artist functions
(define-public (register-artist (pseudonym (string-ascii 50)) (medium (string-ascii 20)))
  (let ((caller tx-sender))
    (asserts! (> (len pseudonym) u0) ERR_EMPTY_STRING)
    (asserts! (or (is-eq medium "painting") (is-eq medium "sculpture") (is-eq medium "digital")) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? artists {artist-id: caller})) ERR_ALREADY_EXISTS)
    (ok (map-set artists 
      {artist-id: caller} 
      {pseudonym: pseudonym, medium: medium, reputation: u0, tokens: u100, featured: false}))
  )
)

(define-public (update-artist (pseudonym (string-ascii 50)) (medium (string-ascii 20)))
  (let ((caller tx-sender))
    (asserts! (> (len pseudonym) u0) ERR_EMPTY_STRING)
    (asserts! (or (is-eq medium "painting") (is-eq medium "sculpture") (is-eq medium "digital")) ERR_INVALID_INPUT)
    (asserts! (is-some (map-get? artists {artist-id: caller})) ERR_NOT_FOUND)
    (ok (map-set artists 
      {artist-id: caller} 
      (merge (unwrap! (map-get? artists {artist-id: caller}) ERR_NOT_FOUND)
             {pseudonym: pseudonym, medium: medium})))
  )
)

;; Project functions
(define-public (initiate-project (title (string-ascii 500)) (manifest-hash (buff 32)))
  (let ((caller tx-sender)
        (project-id (var-get next-project-id)))
    (asserts! (> (len title) u0) ERR_EMPTY_STRING)
    (asserts! (> (len manifest-hash) u0) ERR_EMPTY_MANIFEST)
    (asserts! (is-some (map-get? artists {artist-id: caller})) ERR_NOT_FOUND)
    (var-set action-counter (+ (var-get action-counter) u1))
    
    (map-set art-projects 
      {project-id: project-id} 
      { 
        creator: caller, 
        title: title, 
        manifest-hash: manifest-hash,
        timestamp: (var-get action-counter), 
        exhibited: false,
        contribution-count: u0,
        collaboration-count: u0,
        impact-rating: u0,
        evaluation-count: u0
      })
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

(define-public (contribute-to-project (project-id uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-project-id project-id) ERR_INVALID_PROJECT_ID)
    (asserts! (is-some (map-get? artists {artist-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? art-projects {project-id: project-id})) ERR_NOT_FOUND)
    
    (let ((project (unwrap! (map-get? art-projects {project-id: project-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get creator project))) ERR_SELF_EVALUATION)
      (asserts! (is-none (map-get? project-contributions {project-id: project-id, contributor: caller})) ERR_ALREADY_CONTRIBUTED)
      
      (map-set project-contributions 
        {project-id: project-id, contributor: caller} 
        {contributed: true})
      
      (let ((new-contribution-count (+ (get contribution-count project) u1))
            (project-creator (unwrap! (map-get? artists {artist-id: (get creator project)}) ERR_NOT_FOUND))
            (contributor-artist (unwrap! (map-get? artists {artist-id: caller}) ERR_NOT_FOUND)))
        
        (map-set art-projects 
          {project-id: project-id} 
          (merge project {
            contribution-count: new-contribution-count,
            exhibited: (>= new-contribution-count u3)
          }))
        
        (map-set artists 
          {artist-id: caller} 
          (merge contributor-artist {
            tokens: (+ (get tokens contributor-artist) u5),
            reputation: (+ (get reputation contributor-artist) u1)
          }))
        
        (if (and (>= new-contribution-count u3) (not (get exhibited project)))
          (map-set artists 
            {artist-id: (get creator project)} 
            (merge project-creator {
              tokens: (+ (get tokens project-creator) LEGACY_REWARD),
              reputation: (+ (get reputation project-creator) u10),
              featured: true
            }))
          true)
        
        (ok new-contribution-count)
      )
    )
  )
)

(define-public (collaborate-on-project (project-id uint) (collaboration-level uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-project-id project-id) ERR_INVALID_PROJECT_ID)
    (asserts! (> collaboration-level u0) ERR_INVALID_INPUT)
    (asserts! (is-some (map-get? artists {artist-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? art-projects {project-id: project-id})) ERR_NOT_FOUND)
    
    (let ((project (unwrap! (map-get? art-projects {project-id: project-id}) ERR_NOT_FOUND)))
      (asserts! (get exhibited project) ERR_UNAUTHORIZED)
      
      (map-set collaborations 
        {project-id: project-id, collaborator: caller} 
        {collaboration-level: collaboration-level, collab-date: (var-get action-counter)})
      
      (let ((new-collaboration-count (+ (get collaboration-count project) collaboration-level))
            (project-creator (unwrap! (map-get? artists {artist-id: (get creator project)}) ERR_NOT_FOUND)))
        
        (map-set art-projects 
          {project-id: project-id} 
          (merge project {collaboration-count: new-collaboration-count}))
        
        (map-set artists 
          {artist-id: (get creator project)} 
          (merge project-creator {
            tokens: (+ (get tokens project-creator) (* CONTRIBUTION_REWARD collaboration-level))
          }))
        
        (ok new-collaboration-count)
      )
    )
  )
)

(define-public (evaluate-impact (project-id uint) (impact uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-project-id project-id) ERR_INVALID_PROJECT_ID)
    (asserts! (and (>= impact u1) (<= impact MAX_IMPACT)) ERR_INVALID_IMPACT)
    (asserts! (is-some (map-get? artists {artist-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? art-projects {project-id: project-id})) ERR_NOT_FOUND)
    
    (let ((project (unwrap! (map-get? art-projects {project-id: project-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get creator project))) ERR_SELF_EVALUATION)
      (asserts! (is-none (map-get? impact-evaluations {project-id: project-id, evaluator: caller})) ERR_ALREADY_EVALUATED)
      
      (map-set impact-evaluations 
        {project-id: project-id, evaluator: caller} 
        {impact: impact})
      
      (let ((current-total-impact (* (get impact-rating project) (get evaluation-count project)))
            (new-evaluation-count (+ (get evaluation-count project) u1))
            (new-total-impact (+ current-total-impact impact))
            (new-average-impact (/ new-total-impact new-evaluation-count))
            (project-creator (unwrap! (map-get? artists {artist-id: (get creator project)}) ERR_NOT_FOUND))
            (evaluator-artist (unwrap! (map-get? artists {artist-id: caller}) ERR_NOT_FOUND)))
        
        (map-set art-projects 
          {project-id: project-id} 
          (merge project {
            impact-rating: new-average-impact,
            evaluation-count: new-evaluation-count
          }))
        
        (map-set artists 
          {artist-id: caller} 
          (merge evaluator-artist {
            tokens: (+ (get tokens evaluator-artist) u2),
            reputation: (+ (get reputation evaluator-artist) u1)
          }))
        
        (if (>= impact u4)
          (map-set artists 
            {artist-id: (get creator project)} 
            (merge project-creator {
              tokens: (+ (get tokens project-creator) EXHIBITION_REWARD),
              reputation: (+ (get reputation project-creator) u5)
            }))
          true)
        
        (ok new-average-impact)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-artist-profile (artist-id principal))
  (map-get? artists {artist-id: artist-id})
)

(define-read-only (get-project (project-id uint))
  (map-get? art-projects {project-id: project-id})
)

(define-read-only (get-project-contribution (project-id uint) (contributor principal))
  (map-get? project-contributions {project-id: project-id, contributor: contributor})
)

(define-read-only (get-collaboration (project-id uint) (collaborator principal))
  (map-get? collaborations {project-id: project-id, collaborator: collaborator})
)

(define-read-only (get-impact-evaluation (project-id uint) (evaluator principal))
  (map-get? impact-evaluations {project-id: project-id, evaluator: evaluator})
)

(define-read-only (get-total-projects)
  (- (var-get next-project-id) u1)
)