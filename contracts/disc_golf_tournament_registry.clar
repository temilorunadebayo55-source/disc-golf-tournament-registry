;; title: disc_golf_tournament_registry
;; version: 1.0.0
;; summary: Smart contract for Disc Golf Tournament Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map tournaments
  { tournament-id: uint }
  {
    name: (string-ascii 100),
    organizer: principal,
    location: (string-ascii 100),
    max-participants: uint,
    entry-fee: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map tournament-participants
  { tournament-id: uint, player: principal }
  {
    registration-time: uint,
    score: (optional uint)
  }
)

(define-map leaderboards
  { tournament-id: uint }
  {
    winner: (optional principal),
    total-participants: uint,
    completed: bool
  }
)

(define-data-var tournament-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (create-tournament (name (string-ascii 100)) (location (string-ascii 100)) (max-participants uint) (entry-fee uint))
  (let ((tournament-id (var-get tournament-counter)))
    (if (> max-participants u0)
      (begin
        (map-set tournaments
          { tournament-id: tournament-id }
          {
            name: name,
            organizer: tx-sender,
            location: location,
            max-participants: max-participants,
            entry-fee: entry-fee,
            created-at: burn-block-height,
            status: "open"
          }
        )
        (map-set leaderboards
          { tournament-id: tournament-id }
          {
            winner: none,
            total-participants: u0,
            completed: false
          }
        )
        (var-set tournament-counter (+ tournament-id u1))
        (ok tournament-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (register-player (tournament-id uint))
  (let ((tournament (map-get? tournaments { tournament-id: tournament-id }))
        (current-leaderboard (map-get? leaderboards { tournament-id: tournament-id })))
    (if (is-some tournament)
      (if (is-some current-leaderboard)
        (let ((leaderboard-data (unwrap! current-leaderboard (err ERR-NOT-FOUND))))
          (if (< (get total-participants leaderboard-data) (get max-participants (unwrap! tournament (err ERR-NOT-FOUND))))
            (begin
              (map-set tournament-participants
                { tournament-id: tournament-id, player: tx-sender }
                {
                  registration-time: burn-block-height,
                  score: none
                }
              )
              (map-set leaderboards
                { tournament-id: tournament-id }
                {
                  winner: (get winner leaderboard-data),
                  total-participants: (+ (get total-participants leaderboard-data) u1),
                  completed: (get completed leaderboard-data)
                }
              )
              (ok true)
            )
            (err ERR-INVALID-INPUT)
          )
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-score (tournament-id uint) (score uint))
  (let ((participant (map-get? tournament-participants { tournament-id: tournament-id, player: tx-sender })))
    (if (is-some participant)
      (begin
        (map-set tournament-participants
          { tournament-id: tournament-id, player: tx-sender }
          {
            registration-time: (get registration-time (unwrap! participant (err ERR-NOT-FOUND))),
            score: (some score)
          }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (close-tournament (tournament-id uint))
  (let ((tournament (map-get? tournaments { tournament-id: tournament-id })))
    (if (is-some tournament)
      (if (is-eq (get organizer (unwrap! tournament (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set tournaments
            { tournament-id: tournament-id }
            {
              name: (get name (unwrap! tournament (err ERR-NOT-FOUND))),
              organizer: (get organizer (unwrap! tournament (err ERR-NOT-FOUND))),
              location: (get location (unwrap! tournament (err ERR-NOT-FOUND))),
              max-participants: (get max-participants (unwrap! tournament (err ERR-NOT-FOUND))),
              entry-fee: (get entry-fee (unwrap! tournament (err ERR-NOT-FOUND))),
              created-at: (get created-at (unwrap! tournament (err ERR-NOT-FOUND))),
              status: "closed"
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-tournament (tournament-id uint))
  (map-get? tournaments { tournament-id: tournament-id })
)

(define-read-only (get-tournament-leaderboard (tournament-id uint))
  (map-get? leaderboards { tournament-id: tournament-id })
)

(define-read-only (get-player-score (tournament-id uint) (player principal))
  (map-get? tournament-participants { tournament-id: tournament-id, player: player })
)
