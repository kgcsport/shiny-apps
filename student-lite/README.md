# Student Lite (demo)

A fast phone page for the two things students do most in Class Job Market:
check their points and enter wage bids. It is a demo on a branch, not a
replacement for the Shiny app.

## What it is

- One small R process (`server.R`) that answers plain HTTP requests, plus one
  static page (`public/index.html`). There is no Shiny session, no websocket,
  and no per-student polling loop on the server.
- It uses the same SQLite database as the Shiny app and loads the Shiny app's
  own code. Whether bidding is open, which jobs can be bid on, the no-anchor
  switch, and the password check are the app's functions, not a second copy.
- Bids are written to the same `job_wage_bids` rows the Shiny app reads, so the
  instructor's draw sees them with no sync step.

## Instructor tracker

`/tracker` (in production `/student-lite/tracker`) is a fast page for the
in-class loop, for instructors only:

- **Cold call:** draw a student who is present, then record Answer, Board,
  Pass, or Absent. Pass and Absent draw the next student.
- **Volunteers:** pick the volunteer job, tap S, T, or M beside a student.
- **Jobs today:** draw the jobs (all, or start / during / end of class), show
  them to students or hide them, mark each job Done, Tried, or Miss, and hand a
  job on with Pass or Absent.
- **Today's run sheet:** the day's steps, each marked done from what has been
  recorded (not a tick box), and a short form to log anything that went
  differently, which is exported with the research tables.
- **Bottom bar:** how many scores are waiting, Undo last, and Commit.

Every action runs the hub's own function in `apps/class-job-market/app.R`,
which the main Live Tracker also calls, so the two cannot disagree:
`queue_cold_call`, `queue_volunteer_event`, `queue_assignment_score`,
`run_job_draw`, `redraw_job`, `toggle_section_reveal`, `commit_pending_scores`.
A cold-call draw freezes the date's wages and closes bidding, as the main
draw does.

It does not preview a draw, add assignments by hand, record offers, release
held tokens, or run repairs. Those stay in the main app. A pass on a cold call
by a student who holds Pass Insurance is refused with a message to record it
in the main tracker, so the claim is paid there.

An instructor sees only the sections they run: every section for a super
admin, a course's sections for a course admin, one section for a section admin.

Timed on one machine, one user, phone-sized Chromium (2026-11-24), median of
five taps:

| | Fast tracker | Main Live Tracker |
|---|---|---|
| Page ready to sign in | about 80 ms | 0.9 to 1.5 s |
| Draw a cold call | 110 to 210 ms | about 330 ms |
| Record an answer | 50 to 65 ms | about 220 ms |
| Record a volunteer | about 65 ms | not timed |
| Score a job | 70 to 85 ms | not timed |

## Sign-in

Students sign in with Google through the hub's existing login. That flow
already ends by storing a session token in the hub database and setting it as
the `arcade_token` cookie for the whole site. Student Lite accepts the same
cookie, so:

- a student already signed in to the Shiny app is signed in here, and the
  reverse;
- the "Sign in with your school Google account" button goes to the existing
  `/auth/login`, which now may return to `/student-lite/`;
- signing out here ends the shared session.

A username and password also work, tucked under a disclosure, and issue the
same kind of session.

Sharing the cookie requires Student Lite to be served from the same domain as
the Shiny app. `nginx.conf` on this branch routes `/student-lite/` to the
service for that reason.

## More student pages

Tabs at the top of the student page open read-only views. Each is fetched when
opened, when the student comes back to the page, or on Reload; never on a
timer. Reading one writes nothing.

The live pages (Today and the tracker) ask `GET /api/changed` once a second
while on screen. It reads SQLite's change counters and no table (about 0.6
ms); the page fetches its state only when the answer moves, and every 30
seconds anyway for what changes with the clock.

- **Grades and account** (`GET /api/account`): course grade breakdown, released
  assessment grades, the student's jobs, token history. A grade that must be
  revealed shows only its name until the student reveals it in the main app.
- **Assignments** (`GET /api/assignments`): problem sets still to hand in, by
  the hub's `account_pending_problem_sets`. The assignment portal is asked at
  most once a minute for the whole class; without it the page falls back to
  the gradebook and says so.
- **Prices** (`GET /api/prices`): what each spending option costs and whether
  its price is cumulative, from the hub's `spend_price_data`, which the Spend
  tab draws too. Buying stays in the main app.

Measured locally on test data (2026-12-03): 4 to 33 ms per request; memory
settles at about 174 MB and stays flat over 4,000 requests.

- **Games** (`GET /api/games`) shows the class's active game. Students can play
  live Price War, Prisoner's Dilemma, Bonus Pot and Risk & Insurance on the Games
  tab. Instructors run rounds and apply payouts in the corresponding Shiny app.
- **Bonus Pot** (`POST /api/bonus-pot`) supports contributions, reset-to-zero,
  Club Choice and results after reveal. Save the round with an explicit course
  and section in Bonus Pot's Admin tab before opening Student Lite. Existing
  round and section numbers with established ownership cannot be reassigned to
  another course. Start a fresh round number if legacy records mix courses.
- **Prisoner's Dilemma** (`POST /api/prisoners-dilemma`) uses Cooperate and Defect.
  Open its Settings at `/prisoners-dilemma/`. The payoff matrix and pairing
  rules are shared with Price War, and the two games keep separate round,
  submission and payout records.
- **Risk & Insurance** (`POST /api/risk-insurance`) uses the same choice validation
  and SQLite records as the Shiny game. Students see their outcome after reveal
  and can open the class results explorer in Shiny.
- **Airplanes and Tax Incidence** open browser activities under
  `/student-lite/activities/`. These pages use the same assets as the
  lightweight Worker and make no server calls during play. Airplanes keeps
  its table in the current browser and supports CSV export. The other linked
  games and demos open their existing apps.
- **Quiz** (`GET /api/quiz`, `POST /api/quiz-answer`, `POST /api/quiz-name`):
  Review Quiz for students. It follows the instructor's question and reveal
  within a second. The answer key is sent only once the answer is shown. The
  instructor still runs the quiz from the Review Quiz app's Admin tab. Rules in
  `apps/_shared/review_quiz.R`, shared with that app.
- **Exam questions** (`GET /api/questions`): each exam's fund and the questions
  the class has revealed, with their tables or graphs. A question's text is
  sent only once revealed; answers and rubrics are never sent.

Things a student can do from these pages, each through the hub's own rule:
reveal a grade that is waiting (`POST /api/reveal`), pay into the Candidate
Question Fund (`POST /api/contribute`, the hub's `fund_contribute`), buy Pass
Insurance (`POST /api/insurance`, `insurance_checkout`), and change their
display name (`POST /api/name`, `set_display_name`), and ask for a grade
reweight (`POST /api/reweight-quote` for the price, then `POST /api/reweight`,
`reweight_checkout`), and buy or refund an assignment extension
(`POST /api/extension-quote`, `POST /api/extension`, `POST /api/extension-refund`;
`extension_checkout`, `extension_refund`, `extension_refund_request`). An
extension purchase or refund waits on the assignment portal, up to 12 seconds
if it hangs, and this service answers nobody else meanwhile. Exam questions updates
within a second while a question is being funded.

## Course coverage

- The policy brief opens in the Shiny app.
- Students enrolled in more than one course see their primary course only.

## To put it in front of a class

1. Run the `student-lite` service next to the Shiny container, with the same
   image, the same data volume, and the same Google environment variables
   (set `LITE_SECURE_COOKIE=1` behind HTTPS).
2. Deploy this branch's `nginx.conf` (adds the `/student-lite/` route).
3. Rebuild and deploy the demo-kit image, which hosts the Google login relay,
   so it accepts `/student-lite/` as a place to return to.
4. Send students to `https://<shiny domain>/student-lite/`.

Isolated Docker staging verified the nginx route with a seeded shared session
cookie. Through `/student-lite/`, a student played Risk & Insurance while
the instructor opened, closed, settled and revealed the round in Shiny. The
same staging run exercised the Airplanes and Tax Incidence links.

## Run it

```
Rscript student-lite/server.R
```

Settings, all optional environment variables:

| Variable | Default | Meaning |
|---|---|---|
| `LITE_PORT` | `8090` | Port to listen on |
| `LITE_HOST` | `0.0.0.0` | Address to bind |
| `LITE_SECURE_COOKIE` | `0` | Set to `1` behind HTTPS |
| `LITE_HUB_APP` | found automatically | Path to `class-job-market/app.R` |
| `CONNECT_CONTENT_DIR` | as for the Shiny app | Where the database lives |

`docker-compose.student-lite.yml` runs Student Lite beside the staging stack
and mounts the browser activity assets from the same checkout.

## Production

`docker-compose.student-lite.prod.yml` runs it beside the production stack, on
the production database, reachable only through the `/student-lite/` route
already in `nginx.conf`.

```
git checkout <the commit the promoted image was built from>
scripts/reclaim.sh lite        # start or update, and reload nginx
scripts/reclaim.sh lite-down   # stop; the route then shows the maintenance page
```

The page code and browser activities are read from the checkout. The hub and
the Risk & Insurance rules are read from the image. Use the same revision for
the checkout and the image.

## Tests

```
Rscript tests/student-lite.R
Rscript tests/student-lite-pages.R
Rscript tests/risk-insurance-game.R
(cd lightweight-apps && npm test)
```

## Measured on one machine, one user (2026-11-23)

Phone-sized Chromium against both services on the same scratch database:

| | Student Lite | Shiny app |
|---|---|---|
| Page weight to the sign-in form | about 11 KB, 2 requests | about 530 KB, 8 requests |
| Time to a usable sign-in form | about 50 ms | 1 to 8 s across three loads |
| Sign in to bid form on screen | about 140 ms | about 1.1 s |
| Save bids | about 180 ms | not timed |
| Process memory | about 130 MB | about 260 MB with one session |

Fifty simultaneous state requests to Student Lite: median 370 ms, slowest
750 ms. These are local numbers with no network and no real class load; they
show the shape of the difference, not what a classroom will see.

## Resource use under a class-sized load (2026-11-23)

Students signed in and left on the bid page, each app measured from a fresh
start on the same machine and scratch database. CPU is the share of one core
over a 30-second window; the Shiny app runs on a single core.

| Students on the bid page | Student Lite memory | Student Lite CPU | Shiny memory | Shiny CPU |
|---:|---:|---:|---:|---:|
| 0 | 134 MB | – | 156 MB | – |
| 1 | 134 MB | 0.2% | 211 MB | 1.2% |
| 10 | 134 MB | 1.4% | 317 MB | 10.1% |
| 25 | 134 MB | 3.7% | 586 MB | 22.8% |

Student Lite costs a fixed 134 MB whether or not anyone uses it. Each student
on the Shiny bid page costs about 17 MB and about 1% of a core, so it is a net
memory saving once roughly eight students use it instead of the Shiny page,
and a net cost if students keep both open. The Shiny process did not hand
memory back after sessions closed in an earlier run.


## Risk & Insurance class-size check (2026-12-23)

Twelve authenticated phone-sized Chromium tabs displayed the same open round
in each service, measured separately on a scratch database. CPU is the share
of one core during a 20-second idle window. Both R processes had already served
the game during the browser walkthrough.

| Risk & Insurance student play | R process RSS with 12 tabs | CPU with 12 tabs |
|---|---:|---:|
| Student Lite | 185 MiB | 2.0% |
| Standalone Shiny | 208 MiB | 8.4% |

The benchmark measures the student route. An instructor's Shiny connection
and the class results explorer add their own cost. Airplanes and Tax Incidence
make no server requests during play.
