;; Digital Book Club Manager
;; A comprehensive contract for managing digital book clubs with voting, progress tracking, and rewards

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-PARAMS (err u104))
(define-constant ERR-VOTING-CLOSED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-NOT-MEMBER (err u107))
(define-constant ERR-INSUFFICIENT-BALANCE (err u108))
(define-constant ERR-INVALID-PROGRESS (err u109))
(define-constant ERR-BOOK-NOT-ACTIVE (err u110))

;; Voting and reward constants
(define-constant VOTING-PERIOD-BLOCKS u1440) ;; ~10 days at 10 min/block
(define-constant MIN-MEMBERS-TO-START u3)
(define-constant MEMBERSHIP-FEE u1000000) ;; 1 STX in microSTX
(define-constant COMPLETION-REWARD u500000) ;; 0.5 STX reward for completion
(define-constant PARTICIPATION-REWARD u100000) ;; 0.1 STX for active participation

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Club member information
(define-map club-members
  principal
  {
    join-block: uint,
    books-completed: uint,
    total-participation: uint,
    active: bool
  })

;; Book proposals and information
(define-map books
  uint
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    isbn: (string-ascii 20),
    total-pages: uint,
    proposer: principal,
    proposal-block: uint,
    votes: uint,
    status: (string-ascii 10), ;; "proposed", "active", "completed"
    start-block: uint,
    end-block: uint
  })

;; Voting records
(define-map book-votes
  {book-id: uint, voter: principal}
  {vote-block: uint})

;; Member reading progress
(define-map reading-progress
  {book-id: uint, member: principal}
  {
    pages-read: uint,
    last-update: uint,
    completed: bool,
    progress-percentage: uint
  })

;; Discussion sessions
(define-map discussions
  uint
  {
    book-id: uint,
    session-title: (string-ascii 100),
    scheduled-block: uint,
    organizer: principal,
    attendees: (list 50 principal),
    completed: bool
  })

;; Global state variables
(define-data-var next-book-id uint u1)
(define-data-var next-discussion-id uint u1)
(define-data-var active-book-id uint u0)
(define-data-var total-members uint u0)
(define-data-var club-treasury uint u0)

;; ===========================================
;; MEMBERSHIP FUNCTIONS
;; ===========================================

;; Join the book club
(define-public (join-club)
  (let
    (
      (member tx-sender)
      (current-block stacks-block-height)
    )
    (asserts! (is-none (map-get? club-members member)) ERR-ALREADY-EXISTS)
    (try! (stx-transfer? MEMBERSHIP-FEE member (as-contract tx-sender)))
    (map-set club-members member {
      join-block: current-block,
      books-completed: u0,
      total-participation: u0,
      active: true
    })
    (var-set total-members (+ (var-get total-members) u1))
    (var-set club-treasury (+ (var-get club-treasury) MEMBERSHIP-FEE))
    (ok true)
  )
)

;; Check if address is a club member
(define-read-only (is-club-member (member principal))
  (match (map-get? club-members member)
    member-data (get active member-data)
    false
  )
)

;; Get member information
(define-read-only (get-member-info (member principal))
  (ok (map-get? club-members member))
)

;; ===========================================
;; BOOK PROPOSAL & VOTING FUNCTIONS
;; ===========================================

;; Propose a new book for the club
(define-public (propose-book (title (string-ascii 100)) (author (string-ascii 50)) (isbn (string-ascii 20)) (total-pages uint))
  (let
    (
      (book-id (var-get next-book-id))
      (current-block stacks-block-height)
      (proposer tx-sender)
    )
    (asserts! (is-club-member proposer) ERR-NOT-MEMBER)
    (asserts! (> total-pages u0) ERR-INVALID-PARAMS)
    (asserts! (> (len title) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len author) u0) ERR-INVALID-PARAMS)

    (map-set books book-id {
      title: title,
      author: author,
      isbn: isbn,
      total-pages: total-pages,
      proposer: proposer,
      proposal-block: current-block,
      votes: u0,
      status: "proposed",
      start-block: u0,
      end-block: u0
    })

    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

;; Vote for a book proposal
(define-public (vote-for-book (book-id uint))
  (let
    (
      (voter tx-sender)
      (current-block stacks-block-height)
      (book-data (unwrap! (map-get? books book-id) ERR-NOT-FOUND))
    )
    (asserts! (is-club-member voter) ERR-NOT-MEMBER)
    (asserts! (is-eq (get status book-data) "proposed") ERR-VOTING-CLOSED)
    (asserts! (< current-block (+ (get proposal-block book-data) VOTING-PERIOD-BLOCKS)) ERR-VOTING-CLOSED)
    (asserts! (is-none (map-get? book-votes {book-id: book-id, voter: voter})) ERR-ALREADY-VOTED)

    ;; Record the vote
    (map-set book-votes {book-id: book-id, voter: voter} {vote-block: current-block})

    ;; Update book vote count
    (map-set books book-id
      (merge book-data {votes: (+ (get votes book-data) u1)})
    )

    (ok true)
  )
)

;; Start reading a book (admin function)
(define-public (start-book-reading (book-id uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-eq (get status book-data) "proposed") ERR-INVALID-PARAMS)
    (asserts! (>= (get votes book-data) MIN-MEMBERS-TO-START) ERR-INVALID-PARAMS)

    (map-set books book-id
      (merge book-data {
        status: "active",
        start-block: current-block,
        end-block: (+ current-block (* VOTING-PERIOD-BLOCKS u3)) ;; 30 days to read
      })
    )

    (var-set active-book-id book-id)
    (ok true)
  )
)

;; Get book information
(define-read-only (get-book-info (book-id uint))
  (ok (map-get? books book-id))
)

;; Get current active book
(define-read-only (get-active-book)
  (let ((active-id (var-get active-book-id)))
    (if (is-eq active-id u0)
      (ok none)
      (ok (map-get? books active-id))
    )
  )
)

;; ===========================================
;; READING PROGRESS FUNCTIONS
;; ===========================================

;; Update reading progress
(define-public (update-reading-progress (book-id uint) (pages-read uint))
  (let
    (
      (member tx-sender)
      (current-block stacks-block-height)
      (book-data (unwrap! (map-get? books book-id) ERR-NOT-FOUND))
      (total-pages (get total-pages book-data))
      (progress-percentage (if (> total-pages u0) (/ (* pages-read u100) total-pages) u0))
      (is-completed (>= pages-read total-pages))
    )
    (asserts! (is-club-member member) ERR-NOT-MEMBER)
    (asserts! (is-eq (get status book-data) "active") ERR-BOOK-NOT-ACTIVE)
    (asserts! (<= pages-read total-pages) ERR-INVALID-PROGRESS)

    ;; Update progress
    (map-set reading-progress {book-id: book-id, member: member} {
      pages-read: pages-read,
      last-update: current-block,
      completed: is-completed,
      progress-percentage: progress-percentage
    })

    ;; Award completion reward if book is completed for the first time
    (if (and is-completed
             (match (map-get? reading-progress {book-id: book-id, member: member})
               existing-progress (not (get completed existing-progress))
               true))
      (begin
        (try! (award-completion-bonus member))
        (update-member-stats member true)
      )
      (update-member-stats member false)
    )

    (ok {completed: is-completed, progress: progress-percentage})
  )
)

;; Get reading progress for a member and book
(define-read-only (get-reading-progress (book-id uint) (member principal))
  (ok (map-get? reading-progress {book-id: book-id, member: member}))
)

;; Get all members' progress for a book (simplified version)
(define-read-only (get-book-completion-stats (book-id uint))
  (ok {book-id: book-id}) ;; In a full implementation, this would aggregate all member progress
)

;; ===========================================
;; DISCUSSION FUNCTIONS
;; ===========================================

;; Schedule a discussion session
(define-public (schedule-discussion (book-id uint) (session-title (string-ascii 100)) (scheduled-block uint))
  (let
    (
      (discussion-id (var-get next-discussion-id))
      (organizer tx-sender)
      (book-data (unwrap! (map-get? books book-id) ERR-NOT-FOUND))
    )
    (asserts! (is-club-member organizer) ERR-NOT-MEMBER)
    (asserts! (is-eq (get status book-data) "active") ERR-BOOK-NOT-ACTIVE)
    (asserts! (> scheduled-block stacks-block-height) ERR-INVALID-PARAMS)
    (asserts! (> (len session-title) u0) ERR-INVALID-PARAMS)

    (map-set discussions discussion-id {
      book-id: book-id,
      session-title: session-title,
      scheduled-block: scheduled-block,
      organizer: organizer,
      attendees: (list),
      completed: false
    })

    (var-set next-discussion-id (+ discussion-id u1))
    (ok discussion-id)
  )
)

;; Join a discussion session
(define-public (join-discussion (discussion-id uint))
  (let
    (
      (member tx-sender)
      (discussion-data (unwrap! (map-get? discussions discussion-id) ERR-NOT-FOUND))
      (current-attendees (get attendees discussion-data))
    )
    (asserts! (is-club-member member) ERR-NOT-MEMBER)
    (asserts! (not (get completed discussion-data)) ERR-INVALID-PARAMS)

    ;; Check if already attending (simplified check)
    (asserts! (is-none (index-of current-attendees member)) ERR-ALREADY-EXISTS)

    ;; Add member to attendees list
    (map-set discussions discussion-id
      (merge discussion-data {
        attendees: (unwrap! (as-max-len? (append current-attendees member) u50) ERR-INVALID-PARAMS)
      })
    )

    (ok true)
  )
)

;; Complete a discussion session (organizer only)
(define-public (complete-discussion (discussion-id uint))
  (let
    (
      (discussion-data (unwrap! (map-get? discussions discussion-id) ERR-NOT-FOUND))
      (organizer (get organizer discussion-data))
    )
    (asserts! (is-eq tx-sender organizer) ERR-UNAUTHORIZED)
    (asserts! (not (get completed discussion-data)) ERR-INVALID-PARAMS)

    (map-set discussions discussion-id
      (merge discussion-data {completed: true})
    )

    ;; Award participation rewards to attendees
    (try! (award-participation-rewards (get attendees discussion-data)))

    (ok true)
  )
)

;; Get discussion information
(define-read-only (get-discussion-info (discussion-id uint))
  (ok (map-get? discussions discussion-id))
)

;; ===========================================
;; REWARD FUNCTIONS
;; ===========================================

;; Award completion bonus to a member
(define-private (award-completion-bonus (member principal))
  (if (>= (var-get club-treasury) COMPLETION-REWARD)
    (begin
      (try! (as-contract (stx-transfer? COMPLETION-REWARD tx-sender member)))
      (var-set club-treasury (- (var-get club-treasury) COMPLETION-REWARD))
      (ok true)
    )
    (ok false) ;; Not enough treasury funds
  )
)

;; Award participation rewards to discussion attendees
(define-private (award-participation-rewards (attendees (list 50 principal)))
  (let
    (
      (reward-per-person PARTICIPATION-REWARD)
      (total-reward (* (len attendees) reward-per-person))
    )
    (if (>= (var-get club-treasury) total-reward)
      (begin
        (try! (distribute-participation-rewards attendees))
        (var-set club-treasury (- (var-get club-treasury) total-reward))
        (ok true)
      )
      (ok false) ;; Not enough treasury funds
    )
  )
)

;; Distribute participation rewards to all attendees
(define-private (distribute-participation-rewards (attendees (list 50 principal)))
  (fold distribute-single-reward attendees (ok true))
)

;; Award single participation reward with error handling
(define-private (distribute-single-reward (member principal) (prev-result (response bool uint)))
  (match prev-result
    success (as-contract (stx-transfer? PARTICIPATION-REWARD tx-sender member))
    error-val (err error-val)
  )
)

;; Update member statistics
(define-private (update-member-stats (member principal) (completed-book bool))
  (match (map-get? club-members member)
    member-data
    (map-set club-members member
      (merge member-data {
        books-completed: (if completed-book
                           (+ (get books-completed member-data) u1)
                           (get books-completed member-data)),
        total-participation: (+ (get total-participation member-data) u1)
      }))
    false
  )
)

;; ===========================================
;; ADMIN FUNCTIONS
;; ===========================================

;; Complete a book reading period
(define-public (complete-book (book-id uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-eq (get status book-data) "active") ERR-INVALID-PARAMS)

    (map-set books book-id
      (merge book-data {status: "completed"})
    )

    ;; Reset active book if this was the active one
    (if (is-eq book-id (var-get active-book-id))
      (var-set active-book-id u0)
      false
    )

    (ok true)
  )
)

;; Emergency withdraw (owner only)
(define-public (emergency-withdraw (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= amount (var-get club-treasury)) ERR-INSUFFICIENT-BALANCE)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (var-set club-treasury (- (var-get club-treasury) amount))
    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

;; Get club statistics
(define-read-only (get-club-stats)
  (ok {
    total-members: (var-get total-members),
    active-book-id: (var-get active-book-id),
    next-book-id: (var-get next-book-id),
    next-discussion-id: (var-get next-discussion-id),
    treasury-balance: (var-get club-treasury)
  })
)

;; Get member leaderboard data
(define-read-only (get-member-stats (member principal))
  (match (map-get? club-members member)
    member-data (ok (some {
      books-completed: (get books-completed member-data),
      total-participation: (get total-participation member-data),
      join-block: (get join-block member-data),
      active: (get active member-data)
    }))
    (ok none)
  )
)

;; Check if voting is still open for a book
(define-read-only (is-voting-open (book-id uint))
  (match (map-get? books book-id)
    book-data
    (and
      (is-eq (get status book-data) "proposed")
      (< stacks-block-height (+ (get proposal-block book-data) VOTING-PERIOD-BLOCKS))
    )
    false
  )
)
