# Shiny Apps Plan

This repository is a classroom Shiny app suite for semester-long course systems and short in-class games. The long-run goal is one coherent teaching platform: students should be able to use the same identity, token/account balance, class section, and semester context across repeated class meetings, while instructors can still launch one-off games when a particular lesson needs them.

## Current Structure

- `apps/` contains deployable Shiny apps. Each app is self-contained enough to run under Shiny Server, but several apps share helpers and database conventions.
- `apps/class-job-market/` is the main semester-long classroom economy app. It combines login, student wallet/token state, job markets, live class tracking, gradebook-style views, and embedded classroom activities.
- `apps/_shared/` contains shared app infrastructure, including demo/sandbox login and database bootstrapping.
- Root deployment files such as `Dockerfile`, `docker-compose.yml`, and Shiny Server config define the Reclaim/GHCR deployment path.
- Planning and operational notes live in root markdown files. Keep detailed migrations and audits there rather than burying them in code comments.

## Product Direction

The app suite should support two kinds of classroom experiences:

- Semester-long systems: persistent mechanisms that accumulate meaning over weeks, such as token balances, jobs, gradebook records, public goods, flex questions, class sections, and instructor live tracking.
- One-off games: focused lesson activities that can be launched for a single class period, such as auctions, coordination games, quizzes, experiments, or market simulations.

The design principle is that one-off games should feed the semester-long structure when useful. A game can stand alone for a concept demo, but it should also be able to write participation, outcomes, tokens, reflection prompts, or completion records back into the course economy.

## Class Job Market

`apps/class-job-market/app.R` is currently the hub app. It should remain the place where an instructor can run the course economy during class from a phone or laptop.

Core responsibilities:

- Authenticate students and admins.
- Track students, sections, and demo/sandbox users.
- Maintain token ledger and job assignment state.
- Manage job categories, job posts, templates, voluntary jobs, draw eligibility, and start/end timing.
- Support live class workflows: draw jobs, reveal assignments by group, mark live scores, audit before committing, and redraw absent-student assignments.
- Provide student-facing views for current jobs, job pools, wallet state, and semester activities.

Future work should keep this hub coherent. Avoid turning every new classroom idea into a new top-level workflow if it can be represented as a job, event, token action, or one-off game result inside the semester economy.

## One-Off Games

One-off games should be built as reusable classroom modules with clear boundaries:

- Setup: instructor chooses parameters, section/group, and whether results should affect tokens or records.
- Play: students interact with the activity during class.
- Results: instructor sees a compact summary suitable for discussion.
- Integration: optional write-back to token ledger, participation events, job outcomes, or gradebook records.

When adding or revising a one-off game, prefer explicit handoff points to the semester app rather than implicit database side effects. The instructor should be able to tell whether a game is just for discussion or will affect persistent records.

## Demo Kit / Gamebuilder

`apps/demo-kit-site/` is a related side project for AI-assisted one-off game creation. It is a vibe-coded app for quickly generating classroom demo games with API keys, then using the generated app as a starting point for further development.

This should grow alongside the main Shiny suite, but it has a different role:

- Rapidly prototype one-off games or classroom demos before deciding whether they belong in the semester-long structure.
- Provide instructions for porting generated apps into Claude Code, Codex, or a similar coding workflow for continued development.
- Serve as an experimentation layer for new game ideas, UI patterns, and lightweight teaching tools.

Future work should make it easier to graduate successful Demo Kit outputs into the main app suite, with clear expectations about persistence, authentication, token write-back, and instructor controls.

## Sandbox/Demo Mode

Sandbox mode is for testing the live class experience without touching student records. It should mirror the main course setup where that helps testing:

- Job categories, templates, rounds, and job posts should be copied from the main class database.
- Demo users, scoring, token events, and live interactions should remain isolated in the demo database.
- Sandbox should be realistic enough to test phone workflows, live scoring, volunteering, revealing jobs, and draw behavior.

## Architecture Notes

- Keep schema changes idempotent with `CREATE TABLE IF NOT EXISTS` and guarded `ALTER TABLE` statements.
- Prefer shared helpers in `apps/_shared/` for cross-app login, demo behavior, and deployment-sensitive conventions.
- Keep app-level behavior near the relevant Shiny server/UI code unless it is genuinely reused across apps.
- Treat the SQLite database as the course state source of truth for now.
- Keep admin live workflows mobile-friendly: compact controls, low-friction confirmation for destructive actions, and clear audit/commit steps where mistakes are likely.

## Future Plans

- Multi-tenant architecture is a future platform direction, not the current app assumption. Use `MULTI_TENANT_TODO.md` as the planning document for `class_id` isolation, tenant-aware tables, per-course configuration, and Reclaim Cloud self-serve deployment.
- Polling/performance guidance belongs in `POLLING_AUDIT.md`. New live polling should follow that document's general pattern: avoid sub-second database polling unless a game truly requires it, document interval rationale, and keep Reclaim/Docker resource use in mind.
- Continue separating demo/sandbox behavior from production records while making sandbox setup mirror real course configuration.
- Build export/import and course reset workflows only after the multi-tenant shape is clearer.

## Near-Term Build Priorities

- [x] Move Bonus Pot student play and the classic Prisoner's Dilemma to Student Lite, with instructor setup and settlement in Shiny.

- [x] Serve Risk & Insurance student play, Airplanes, and Tax Incidence through Student Lite. *(2026-12-23. Risk & Insurance uses the same SQLite choice and settlement records. Airplanes and Tax Incidence run in the browser.)*

- [x] Add a no-stakes Voting Lab to Class Job Market Games & Demos, with scoped roles, private ballots, explicit round states, all requested tabulators, cycle/agenda comparison, strategic replay, projector dashboard, and recoverable archive/reset. *(2026-12-01; see Voting Lab Change Contract, Decision Log, and Work Log.)*

- [x] Add a reusable persistent live-word-cloud question manager for slide-embedded classroom polling. *(2026-09-13: questions are created and edited in the instructor screen, routed by stable URL key, and require no app-code or slide-source change after embedding.)*
- [x] Stabilize the class-job-market hub around live teaching workflows. *(2026-08-26: round setup, template auto-copy, and settings-panel reactivity fixed; see Work Log.)*
- [x] Apply Pass Insurance only to the original class period, including existing purchases, and limit new purchases to the next scheduled class.
- [x] Repair Pass Insurance checkout and allow live purchases until the instructor closes sales or settles the market.
- [x] Add a four-class Pass Insurance market to Class Job Market with advance purchase, one live-pass claim, pooled zero-profit repricing, equal class dividends, and an instructor run sheet. *(2026-11-06: implementation and focused regressions complete; immutable-image staging remains required before production promotion.)*
- [x] Make job setup easier to maintain: fewer defaults, clearer timing, clean in-draw/voluntary controls, and sensible demo mirroring. *(2026-08-26: simplified 4-category / 11-template catalog with one-time migration; template-level timing/voluntary/in-draw/auto-copy controls.)*
- [x] Add interactive policy-project rubrics with private drafts, team release, student Account feedback, and optional gradebook write-back. *(2026-10-07: presentation, progress/revision, and written-brief forms use five point anchors with Missing separated from Incomplete.)*
- [ ] Add write-back contracts for one-off games so participation and outcomes can feed the semester economy.
- [ ] Improve admin observability: what changed, who committed it, and what is still pending.
- [ ] Keep deployment predictable through GitHub/GHCR and Reclaim Docker Compose.

## Current State — Class Job Market (2026-08-26)

This section documents the expected behavior of `apps/class-job-market` after the simplification pass (branch `claude/class-job-market-simplify-szx2ai`). Treat it as the reference for how the job market is supposed to work.

### Job catalog

Four job categories. Categories are the level students bid on; whether a job is drawn or volunteered is a post/template-level flag, not a category.

| Category | Voluntary | In draw | Purpose |
|---|---|---|---|
| Class roles | no | yes | Recurring assigned per-class jobs |
| Answer a question | no | yes | Cold call or volunteer |
| Ask a question | yes | no | Volunteer only |
| Board work | no | yes | Graph/answer on the board — cold call or volunteer |

Eleven seeded templates. Templates carry name, category, slots, wage, timing, voluntary, in-draw, and an Auto-copy flag (`active`):

- Every class, auto-copy ON, assigned at start of class: **Materials summary**, **Last class recap**.
- Every class, auto-copy ON, assigned after class: **Note taker**, **Critic/skeptic**, **Policy/example scout**.
- Some sessions, seeded auto-copy OFF (toggle on for rounds that need them): **Discussion lead** (end), **Cold call: answer a question** (during), **Cold call: graph/answer on board** (during).
- Volunteering, auto-copy ON, never drawn, 99 slots: **Volunteer: answer a question**, **Volunteer: ask a question**, **Volunteer: graph/answer on board**.

Timing codes on posts/templates: `any` / `start` / `during` / `end` / `volunteer`. All names/wages/flags are editable in Settings → Jobs.

A one-time migration (guarded by the `job_catalog_v2_migrated` key in `labor_settings`) runs at app startup: old seeded per-job categories are merged into the new four (posts, templates, and bids move with them, then the old categories are deleted), and old seeded job names are deactivated. Instructor-created categories are untouched. After the marker is set, restarts only insert missing rows and never overwrite instructor edits.

### Date-based class sessions

Rounds are no longer an instructor-facing workflow. Settings → Job Market Controls uses a **Class date** plus direct toggles for assignment mode, multiple jobs, auction pricing, bidding state, tickets, tie-break, and token reveal. Choosing a date immediately switches Today, Job Market, Live Tracker, and Jobs. A new date carries the prior date's job posts and standing wage/ticket bids forward; existing assignments and score events remain attached to their original date. Internal `round_id` columns remain only as compatibility keys.

Assignment modes are `random`, `application_bidding` (point/ticket bids), and `wage_bidding` (lowest-wage bids).

### Bid lock schedule and manual override

Bidding is continuous between classes. Settings → Job Market Controls → Bid Lock Schedule stores the recurring class schedule in `labor_settings`:

- Defaults: class days Mon/Wed, class starts 12:00, lock 60 minutes before (11:00 AM), reopen 5:00 PM, timezone America/New_York, enabled.
- The first main-job or cold-call draw freezes every active post's wage in `class_wage_snapshots` and closes bidding. With the recurring schedule enabled, bids reopen at the configured time; with it disabled, they remain closed until manually reopened.
- **Open now** is an explicit instructor override of both scheduled and draw-triggered locks.
- Both wage and ticket submission handlers enforce the effective lock server-side; students see the lock status in Job Market.

### Draws and cold calls

Live Tracker → Job Assignments:

- Draw filter: All timings / Start of class / During class (cold call) / End-post class.
- The **All timings** draw clears and redraws the full assigned-job round but **excludes `during` posts**. Each lecture can allow multiple distinct regular jobs per student or limit each student to one, in which case the editable job clearing order determines which post gets first claim. Live cold calls and voluntary contributions are independent, repeatable score events and may stack with assigned jobs or each other.
- In `wage_bidding` mode, draws take the cheapest bids per category. Each class date can pay winners their own bids or use uniform reverse-second-price pricing, where every winner on a post receives the next losing bid (with the posted wage as the no-loser fallback).
- In `random` and `application_bidding` modes, every assignment snapshots the post's configured default wage when selected. A completed job pays that fixed amount, a genuine try pays 1 token, and a miss pays 0. Clearing wages never leak into these modes.
- **Add Assignment Back** is a repair for an accidental removal: it restores a normal assignment on the selected class date, snapshots the post wage, appears in that date's assignment and Today job-pool counts, and ages into the overdue table normally.

### Volunteer clearing wage

With wage bidding, every volunteer in a category is paid the **same equilibrium wage** derived from the selected class date's bids — never their own bid, and nobody is rationed out. The first draw snapshots this wage, so later bid edits cannot change volunteer or cold-call pay during class. Rule selected in Settings → Jobs → Volunteer Clearing Wage (`volunteer_clearing_rule`):

1. **Lowest bid** (default): the cheapest bid in the category (k = 1).
2. **Demand-based**: the k-th lowest bid, k = the volunteer post's slots (standing demand).
3. **Posted demand**: the k-th lowest bid, k = expected demand posted for the class date in Live Tracker; it falls back to post slots until posted. Stored in `volunteer_demand(round_id, category_id)`.

k is capped at the number of bids; with no bids the post's default wage is used. Students see "Volunteer Wages For This Class" on Job Market. In random or application-bidding mode, volunteers earn the snapshotted post default.

### Fixed bugs (context for why things looked broken before)

- The admin Settings panel now refreshes after every mutation (rounds/categories/posts/templates); previously most handlers never invalidated it, so create/delete looked like no-ops.
- The student job poll watched a nonexistent `weekly_rounds.updated_at` column; new rounds/posts never appeared. It now keys on round/post/demand counts and ids.
- `ALTER TABLE weekly_rounds` migrations ran before its `CREATE TABLE`, so fresh databases lacked `tokens_revealed`/`tiebreak_method` and round creation failed until a restart.

### Testing

`tests/smoke-class-job-market.R` (run `Rscript tests/smoke-class-job-market.R` from repo root; needs DBI + RSQLite) exercises the seed migration, template auto-copy, idempotence across restarts, bid-lock windows, and all three clearing-wage rules against a scratch SQLite DB by extracting the relevant functions from `app.R`. The testthat suite in `tests/unit/` has 20 pre-existing failures unrelated to this work (regex/locale issues in the test environment).

## Voting Lab Change Contract (2026-12-01)

- **Scope:** Add a no-stakes Voting Lab inside Class Job Market Games & Demos, reusing authentication, authorized class/section scope, styling, SQLite, and active-game architecture. Only separate `voting_*` tables change; jobs, tokens, participation/completion records, grades, other games, and top-level navigation are out of scope.
- **Invariants:** Ballot identities remain server-side; open rounds expose submission counts but never totals; cross-session ballot writes update only the instructor's live count and never rebuild an in-progress ballot or setup form; closing locks ballots without revealing; ties are explicit; instructors and students remain in authorized scope; impersonation never grants instructor mutation.
- **Acceptance:** The instructor can create the seeded Transit/Housing/Highway game, rename proposals, give the stable A/B/C preference groups classroom names, set percentage shares totaling 100%, publish roster-rounded roles, run/reveal pairwise, sequential-agenda, plurality, IRV, approval, negative, and strategic rounds, show the cycle and projector dashboard, and archive recoverably. Students see their custom group name, underlying type, preference, no-stakes notice, method-specific ballot, revision confirmation while open, and no live totals.
- **Verification:** `tests/critical-voting-lab.R` covers share validation and roster rounding, the instructor setup/publish flow, role/ballot uniqueness, revisions, closed and hidden results, tabulators, cycle/agenda outcomes, ties, scope, strategic comparison, and non-voting table snapshots. Also run Games regressions, parser, Class Job Market smoke, image build, and local role walkthrough before deployment.

## Candidate Question Fund upload change (2026-12-08)

- Keep append, activation, exam and section scope, funding history, and archive recovery.
- Put append and replacement next to the file picker. Replacement archives unused questions in the scopes represented by the file. Give each upload a version and let instructors filter the management table before selecting rows. Identify older rows by their recorded added time and existing bank ID where available.
- Verify both upload actions, confirmation, distinct versions for repeated filenames, filtered selection, archive recovery, scope and funding protection, and rollback after a failed write.

## Active game Off control (2026-12-08)

- Preserve the game picker, authorized instructor controls, scope of active games, and saved game rounds. Turning a game off clears the class or section's Active Now card.
- Give Games & Demos an Off button that clears the active game regardless of the picker value. Check the Games & Demos and Settings actions, student view, other sections, and a rejected database write.

## Candidate question queue (2026-12-08)

- Keep revealed prompts, their purchase history, locked prices, student balances, and separate exam and funding scopes. Deactivating or reordering an unrevealed prompt must leave pledges in the same fund and carry them to the next eligible position.
- Give the instructor compact prompt previews and editable positions within each exam and section. Verify older inactive prompts with pending pledges, reordering, the last active prompt being turned off, and a later reveal.

## Candidate question queue removal (2026-12-08)

- Use one Remove from queue action for unrevealed questions and let instructors add archived prompts directly back to the queue. Uploaded drafts remain available for review. Removing a finished exam hides its prompts and retains completed purchases.
- Verify that pending pledges and locked prices survive an archive, an empty queue, reactivation, and the eventual reveal. Check compact rows and drag ordering against the same local exam and section positions as keyboard ordering.

## Decision Log

- **2026-12-23** — Bonus Pot keeps one current round and pins the existing round/section key to its course when the instructor saves. Its legacy records stay in place. The classic Prisoner's Dilemma uses the Price War pairing and configurable payoff matrix, with Cooperate/Defect labels and its own scoped rounds, choices and credits.

- **2026-12-23** — Add Risk & Insurance to Student Lite when it is active for the student's class. Both interfaces use the same choice validation and SQLite transaction. Instructor controls, settlement and the class results explorer use Shiny. Direct students to the browser versions of Airplanes and Tax Incidence from the Games tab, with the existing Shiny URLs available separately.

- **2026-12-15** — Optimize one paid grade reweight at a time using the highest projected course grade under the existing gradebook rules and released scores. Student submissions require instructor approval. The professor can preview and apply selected revisions in the active course and sections. Bulk uses approved purchases, skips pending requests and unrevealed scores, and rechecks the preview before applying. Existing token debits carry forward.

- **2026-12-14** — Show a Revise button and a numbered receipt. An instructor can submit through View as Student within their authorized course and sections, with the submitting instructor recorded on the request. Open pending reviews at the top of Grades & Gradebook and refresh the queue when another session files a request. The original payment and grading rules still apply.

- **2026-12-14** — Students may propose a replacement for a paid grade-reweight request during the existing spending window. The replacement uses the same number of percentage points and the original token debit. An instructor must approve the replacement. A declined revision retains the original purchase and its prior approval status. A revision can move weight from an individual assignment into a different category, including from the final to Participation or Problem Sets.

- **2026-12-08** — Student candidate-question views show only exams with active questions and only active prompts within them. Hidden reveals still count toward the exam's cumulative prices and stay in the purchase records. Remove from queue archives the prompt, including one with funding or a completed reveal, and Add back restores it as active. Pending pledges stay in the same exam and pool.

- **2026-12-08** — Pending Candidate Question Fund pledges and locked prices follow the next unrevealed position within the same exam and funding pool. An empty active queue holds its pledges until a prompt returns. The prompt shown at reveal keeps the completed receipts. The question table has local exam and section positions, exact swaps, and a compact view.

- **2026-12-08** — Give Games & Demos a dedicated Turn off active game button. It clears only the active slot in the selected scope and reports a rejected write as an error.

- **2026-12-08** — Candidate Question Fund replacements must archive at least one unused question before inserting the upload. A zero match reports the targeted exam and section and saves no rows. Uploaded rows share a version label, and the instructor's version filter applies to bulk selection and archive recovery.

- **2026-12-07** — For a numbered ECON 342 problem set linked to a local course offering, use active Classroom Economy enrollments to find missing initial work. Use the assignment deadline from Cloudflare and approved local initial-PDF extensions. Preserve verified work, instructor exceptions, existing grades, and exclusions. A course roster upload to the grading Worker is unnecessary for this gradebook rule.

- **2026-12-07** — Import Cloudflare's missing-initial-submission zero only into a gradebook cell without a saved grade. Keep equivalent manual grades, uploaded grades, and exclusions protected. Record the automatic zero in the existing grade note so that a later verified PDF can replace it under the configured policy. Verify the Sync selected button and scheduled import with a SQLite roster, existing grades, protected items, and a late verified PDF.

- **2026-12-07** — Render a saved class or assignment date as stored when the tracker cannot parse it. This keeps a newly drawn job visible alongside existing assignments and lets the instructor choose a valid date for manual assignment.

- **2026-12-07** — Selecting Review Quiz as the active game shows the quiz link in the class's Active Now card, with a slide-view link for instructors. Quiz pacing and answer reveal use the quiz's own controls.

- **2026-12-07** — Review Quiz offers an instructor-only slide view using the existing Class Job Market sign-in and the same quiz state as students. It shows the response count during voting and aggregate counts after reveal.

- **2026-12-07** — PS6 and PS6 corrections activate when the Shiny app starts with the published PS6 defaults. The one-time upgrade enables the existing Worker-mapped products and fills their verified deadlines. Later instructor changes to availability persist. The extension editor keeps a timed deadline when its displayed date stays the same.

- **2026-12-07** — Class Job Market accepts the final policy brief as a team PDF. Any team member may submit a version. The latest confirmed upload appears in the existing grading workspace, and the assignment archive copies each version into the team's Google Drive folder.

- **2026-12-06** — Import an explicit Cloudflare instructor grade as the final percentage, including zero and scores entered before the student submits corrections. The manual and scheduled imports share this rule. Ordinary self-grades continue to use the configured grading policy. Course and roster matching, excluded items, and Classroom Economy grade protections still apply. The Sync selected picker sends the stored gradebook key, so a renamed item remains selectable.

- **2026-12-06 — Candidate Question Fund replacement contract.** Append, activation, pricing, and funding remain available. Replacement archives unused candidates for the uploaded course, exam, and section. Individual removal is recoverable through the archive view. Verify inactive duplicates disappear, other scopes and funded candidates are preserved, activation excludes removed rows, restoration works, and a failed upload rolls back.

- **2026-12-03** — Review Quiz scores are hidden until the answer is revealed (Kyle: "The score should be hidden until the answer is revealed"). In a live review, the Review Quiz app's leaderboard and score chip now leave out the instructor's current question until it is revealed, as the fast page already did (`review_quiz_hidden_question` in `apps/_shared/review_quiz.R`). **Unchanged:** earlier questions, self-paced scoring (the answer is shown on submission there), and the token release, which scores separately at the end. **Verification:** `tests/smoke-review-quiz-payout.R` (an open question's answers are not scored, and count once revealed); `tests/student-lite-pages.R`.

- **2026-12-03** — Review Quiz is played on the fast page (wanted for the review session on Monday 7 December). **Moved, not rewritten:** the built-in questions, the quiz tables, question loading, the leaderboard scoring and the student's answer and leaderboard-name rules now live in `apps/_shared/review_quiz.R`; the Review Quiz app and the hub both load it, and the app's answer button, name box and leaderboard call it. **Unchanged:** the tables, one answer per student per question, switching until the reveal in a live review, the "too late" refusal after it, the instructor's Admin tab (pacing, reveal, uploads, token release), and the token release scoring (`get_payout_scores`, not touched). **One rule tightened, in the app too:** when the quiz is self-paced the answer is shown as soon as a student submits, so a second submission for that question is now refused. The app's screen already hid the buttons at that point; only a hand-made request could do it before. **New on the fast page:** a Quiz tab (`GET /api/quiz`, `POST /api/quiz-answer`, `POST /api/quiz-name`) that follows the instructor's question and reveal within a second. **Never sent before the answer is shown:** the correct letter, the explanation, the spread of answers. **Different on the fast page only:** its leaderboard leaves out a live question that has not been revealed; the app's leaderboard counts it (see Questions for Kyle). **Not on the fast page:** submitting a question for the bank, and everything on the Admin tab. **As before:** one quiz for every class at once; it is not per course. **Verification:** `tests/smoke-review-quiz-payout.R` passes and now presses the app's answer and name buttons; `tests/student-lite-pages.R` covers the fast page (nothing secret before the reveal in either mode, switching, too late, self-paced, name, built-in questions); answered in a phone-sized browser with a reveal from another process showing in about a second. Not run with a class, in Docker, or on Reclaim.

- **2026-12-03** — Price War is played on the fast page (Kyle's order for the games: Price War, Review Quiz, then the rest). **Moved, not rewritten:** Price War's tables and the student's moves now live in `apps/_shared/price_war.R` (`price_war_schema`, `pair_code_counts`, `price_war_game_state`, `price_war_my_choice`, `price_war_pair_counts`, `price_war_play`, `price_war_withdraw`). The Price War app and the hub both load it; the Price War app's buttons call the same functions. **Unchanged:** the tables, one choice per student per round, changing or withdrawing only while the round is open, pair counts sealed until the instructor reveals, the instructor's round settings and payouts (still in the Price War Shiny app). **New on the fast page:** the Games view shows the live Price War round with High, Low and Withdraw, and the pair counts after the reveal; `POST /api/price-war`. Only the student's own choice is sent to them. **Deployment note:** the hub now needs `_shared/price_war.R` beside it; it is in the same directory as the other shared files the image already carries. **Verification:** `tests/price-war-student-play.R` and `tests/critical-game-navigation.R` pass against the Shiny app; `tests/student-lite-pages.R` covers the fast page (not live, no round, pending, open, change, withdraw, closed, revealed, nobody else's choice sent); played in a phone-sized browser, with a reveal from another process appearing without a reload.

- **2026-12-03** — A Games view on the fast page. **New:** `GET /api/games` (the hub's `GAMES` and `DEMOS` catalogs and the game started for the student's class, read from `scope_arcade_state`); the view updates within a second when the instructor starts or stops a game. **Unchanged:** the games themselves. Each is still its own Shiny app, opened by a link; a game the main app shows inside its own page opens with the student's course and section in the address, and Voting Lab opens the main app. **Not done:** rewriting any game off Shiny. **Verification:** `tests/student-lite-pages.R` (catalog matches the hub's, the live game is this class's only, links); a game started from another process appeared in a phone-sized browser without a reload.

- **2026-12-03** — Assignment extensions on the fast page (Kyle: extensions and games should be fast; the policy brief should not move). **Moved out of the Shiny server, not rewritten:** buying (`extension_checkout`), refunding before the deadline (`extension_refund`), asking for a refund after it (`extension_refund_request`), and the list of a student's purchases with each one's status and allowed action (`extension_purchase_rows`); the Spend tab's buttons and its purchases table now call them. **Unchanged:** every check and message, the price, the single-transaction debit and purchase (`record_extension_purchase`), instructor approval after the deadline, the portal sync and revoke calls, and the refund claim/finalize steps. **New on the fast page:** a form and "Your extensions" list under Prices, `POST /api/extension-quote`, `POST /api/extension`, `POST /api/extension-refund`. **Stricter on the fast page only:** a purchase goes through only at the price the student was just shown. **Known cost:** the fast service handles one request at a time, so a purchase or refund that waits on the assignment portal (up to 12 seconds if the portal hangs) holds every fast page for that long. **Not verified:** against the real assignment portal; tests and the browser check used a stand-in. **Still Shiny-only for students:** policy brief (by decision), games. **Verification:** `tests/student-lite-pages.R` (refusals, purchase before and after the deadline, refund only by the owner and only once, portal down at refund and at purchase, switched off); `tests/critical-grade-reweighting.R` presses the Shiny buy and refund buttons; done in a phone-sized browser.

- **2026-12-03** — Grade reweight requests on the fast page. **Moved out of the Shiny server, not rewritten:** the checkout (`reweight_checkout`); the Spend tab's Submit button now calls it. **Unchanged:** every check and message, the price (`rw_cost_for_request`, including pricing by the student's own gain where a class has it on), the debit, the pending request row, the one-pending-request rule and its automatic refund, and instructor review. **New on the fast page:** a form under Prices, `POST /api/reweight-quote` (the price of one request) and `POST /api/reweight`. **Stricter on the fast page only:** it accepts only the categories and assignments it offered, and files a request only at the price the student was just shown; if the price moved, it asks them to check again. **Not on the fast page:** the before-and-after grade table the Spend tab shows. **Still Shiny-only for students:** extensions, policy brief, games. **Verification:** `tests/student-lite-pages.R` (refusals, one request with its ledger row, one at a time, switched off); `tests/critical-grade-reweighting.R` now presses the Shiny Submit button (too few tokens, one request, no second); one source-text line in `tests/critical-insurance-market.R` pointed at the moved check; done in a phone-sized browser.

- **2026-12-03** — More of the student app on the fast page (Kyle: keep moving it over): an Exam questions view, buying Pass Insurance, and changing the display name. **Moved out of the Shiny server, not rewritten:** the insurance checkout (`insurance_purchase_record`, `insurance_checkout`) and the display-name rule (`set_display_name`); the Spend tab and Account tab handlers now call them. **Unchanged:** every check, message, price and ledger row; the insurance checkout is still one transaction. **New on the fast page:** `GET /api/questions` (each exam's fund, the pay form, and the questions the class has revealed with their tables or graphs), `POST /api/insurance`, `POST /api/name`. The pay form moved from Prices to Exam questions, which is the page that updates within a second while a question is being funded. **Never sent to a student:** the text or exhibit of a question not yet revealed, and any model answer or rubric. An image exhibit is passed on only as one of the image types the main app accepts; the page's content policy now allows embedded images and nothing else new. **Still Shiny-only for students:** extensions, grade reweights, policy brief, games. **Verification:** `tests/student-lite-pages.R` (nothing secret before or after a reveal; insurance refusals and one purchase with its ledger row; name rule); `tests/critical-insurance-market.R` passes through the Shiny handler, with one source-text line pointed at the moved check; all 55 suites pass; each action done in a phone-sized browser.

- **2026-12-03** — Two actions on the fast student page (Kyle: try them): reveal a grade, and pay into the Candidate Question Fund. **Reveal:** `POST /api/reveal` writes the same single `assessment_grade_reveals` row the Account tab writes, only for a grade that is the student's own and waiting to be revealed; the page asks "Yes, show it" first. **Contribute:** the rule moved out of the Shiny server into `fund_contribute(uid, name, scope, exam_key, amount)` in `apps/class-job-market/app.R`; the Spend tab's handler now calls it and shows its message, and `POST /api/contribute` calls the same function. **Unchanged:** every check, in the same order, with the same messages (spending off, option off, amount, already unlocked, capped at the balance and at what the question still needs), the price locked for a question, the ledger row and the reveal. **New, and it applies to the Spend tab too:** the read-and-write runs inside one `BEGIN IMMEDIATE` transaction. Before, Shiny was the only writer, so two students could not collide; with a second process they could both have paid for the same last token. Now the second waits, and a failure part-way leaves no debit behind. **Also:** the fast Prices page updates within a second while a question is being funded, and never over a number being typed. **Still Shiny-only:** insurance, extensions, reweights, reading revealed questions. **Verification:** `tests/student-lite-pages.R` (own grade only; caps; reveal at the price; switched off; a forced failure rolls back); `tests/critical-exam-question-funds.R` passes unchanged through the Shiny handler; all 55 suites pass; both actions done in a phone-sized browser, where a classmate's payment showed in 690 ms.

- **2026-12-03** — Live fast pages ask "has anything changed?" once a second (Kyle: up to 10 seconds to see someone else's action is too slow; a push connection is too expensive). Today and the instructor tracker each ask `GET /api/changed` every second while on screen. It returns the hub's `db_change_stamp` (SQLite's own change counters, no table read) and the page fetches its state only when that moves, and every 30 seconds anyway for what changes with the clock, such as a bidding window closing. This replaces Today's 10-second and the tracker's 8-second state fetch. **Unchanged:** what the pages show; read-only pages still have no timer; `apps/class-job-market`. **Cost, measured locally:** 0.6 ms per check against 7 to 8 ms for a state fetch, so 30 students on Today cost about 2% of a core while nothing is happening, about what the 10-second fetch cost. Every write to the database, from any class, makes each open Today page fetch its state once. **Also:** the session cookie check uses a faster pattern matcher, which took a third off every request. **Verification:** `tests/student-lite-pages.R` (signed-in only; steady when nothing is written; moves on a write from this service or another process; the check writes nothing); in a browser, 10 seconds idle on Today made 10 checks and no state fetch, and a payment written by another process showed in 675 ms.

- **2026-12-03** — How often a fast page asks the server (Kyle): a page students only read is brought up to date when they open it, come back to it (unlock the phone, switch back to the browser) or tap Reload, and never on a timer. A page students act on during class, and the instructor's tracker, update on a timer. So: Grades, Assignments and Prices have no timer; Today keeps its 10-second check, and that check now stops while another tab is showing. **Unchanged:** every number shown. **Verification:** counted requests in a browser: 12 seconds on Grades or Prices makes none after the first; coming back makes one; Today makes one every 10 seconds only while it is the tab on screen. `tests/student-lite-pages.R` checks the page still has one timer, tied to Today.

- **2026-12-03** — Fast page 3, assignments. `/student-lite/` gains an Assignments view listing the problem sets a student still has to hand in, by the hub's `account_pending_problem_sets`, as in the Account tab's "Needs your attention". **Unchanged:** `apps/class-job-market` (no edit for this page), the rule, the database. **New:** `GET /api/assignments`. **Different from the Shiny page, on purpose:** the assignment portal is asked at most once a minute for the whole class and the answer is held in memory, where Shiny asks once per student each time the tab opens; each student is still sent only their own rows. Deadlines show in the reader's own time zone, not UTC. If the portal is not set up or does not answer, the page falls back to the gradebook and says so. **Known limit:** the fast service answers one request at a time, so a portal that hangs can hold every student's page for up to 40 seconds (two requests, 20-second limit each), once a minute. **Measured locally, test data:** state 9 ms, grades 19 ms, assignments 4 ms, prices 33 ms per request; memory settles at about 174 MB and stays flat over 4,000 requests. **Verification:** `tests/student-lite-pages.R` (same list as the hub's function; own rows only; one portal call for two students; fallback; nothing written); seen in a phone-sized browser. Not run in Docker or against the real portal.

- **2026-12-03** — Fast page 2, spend prices, and the first rules moved out of the Shiny server to make it possible. **Moved, not rewritten (in `apps/class-job-market/app.R`):** the Candidate Question Fund's read functions (`fund_pool_is_course`, `fund_key`, `fund_roster_size`, `fund_schedule_for_exam`, `fund_question_rows`, `fund_question_state`), the spending switches (`spend_options_for`), the next insurance offer (`insurance_offer_for`), and the Spend page price lists, now plain data from `spend_price_data`. Each takes the class as an argument; the server keeps one-line versions under the old names that pass the session's class. **Unchanged:** every price, switch, fund state and checkout; the Spend tab's wording. **New:** `GET /api/prices` on the fast page returns the same `spend_price_data` the Spend tab draws, so the two cannot differ. Read-only, fetched on open; buying stays in the main app; no question text is sent. **Verification:** `tests/critical-spend-price-schedules.R` passes unchanged; `tests/student-lite-pages.R` compares the fast page with the hub's function; on the masked production copy the Spend page is identical before and after the move for 18 of 18 sampled students across ECON 342, ECON 160 and the demo sections; all 55 suites pass. Seen in a phone-sized browser. This is the first slice of step 3 in `RULES_EXTRACTION_PLAN.md`.

- **2026-12-03** — The fast student page gains read-only pages, in this order: grades and account, spend prices, assignments (Kyle: continue making lite versions; the goal is lower memory and processor use, not only speed). **Grades and account (built):** `/student-lite/` has a second view showing the course grade breakdown, released assessment grades, the student's jobs and token history. **Unchanged:** the Shiny app, every grade and balance, and the database: the page calls `compute_student_grade`, `assignment_history_state`, `gross_participation_tokens` and `token_balance_in_course` and writes nothing. A grade the student must reveal stays out of the course grade and shows only its name until revealed in the main app, as on the Account tab. **New:** `GET /api/account`. It is fetched when the view is opened or reloaded, never on a timer, so an open page costs the server nothing. **Not on the fast page:** changing the display name, revealing a grade, pending problem sets (third page). **Verification:** `tests/student-lite-pages.R` (same grade as the hub with and without the unrevealed item; own rows only; database identical before and after); seen in a phone-sized browser, light and dark.

- **2026-12-02** — Each price list on the Spend page says whether the price is cumulative (Kyle: make clear that token pricing can be cumulative this semester, or however the market works). One bold line per option, written from how the checkout charges: Grade Reweight is cumulative this semester (all the student's non-rejected points in the course count; a new request continues from the last price); Candidate Question Fund is cumulative for the class within each exam; an Assignment Extension is priced each time by its own length; the Pass Insurance premium is set new for each class date. **Unchanged:** every price and charge. **New:** wording only. **Verification:** `tests/critical-spend-price-schedules.R` (the insurance line is not covered: the fixture has insurance off); all 54 suites pass. Not seen in a browser.

- **2026-12-02** — The student Spend page lists what every spending option costs (Kyle: each spend should have its pricing schedule outlined explicitly on the spend page). A "Prices" section sits between the option cards and Spending History: Pass Insurance premium and benefit; Assignment Extension tokens for each standard length up to the longest allowed; Grade Reweight total and per-point cost for every point up to the cap, with how many the student has used and what the next one costs; Candidate Question Fund price of each question, per exam. **Unchanged:** no price, charge, balance or checkout; the section reads the same settings and functions the checkouts charge from (`extension_cost_for_hours`, `rw_cost_for_n`, each exam's question schedule), so it shows fall's prices for fall. An option that is switched off lists nothing, and a question schedule the instructor has hidden stays hidden. **New:** display only. **Verification:** `tests/critical-spend-price-schedules.R`; all 54 suites pass. Not seen in a browser.

- **2026-12-02** — Spring pricing is not in place yet (Kyle). The Economy panel cannot replace any price until `ECONOMY_PRICES_CAN_BE_APPLIED` in `apps/class-job-market/app.R` is set to TRUE: the tick box from the entry below is not shown, and Apply writes only the earning numbers. The panel still shows the formula's prices as spring's proposal beside what is charged now. **In force for fall by default, after this:** fall's own extension, reweight and exam-question prices; pay as bid; no wage limit, floor, full-credit override or question tokens. **The one deliberate change to fall pay:** a fair try pays half the wage (Kyle, 2026-11-27). **Verification:** `tests/critical-price-formula.R`.

- **2026-12-02** — Economy settings' Apply does not replace a class's prices unless asked (Kyle: the fall grade-reweight cost was changed and should not have been). **Finding:** nothing in the code changes the reweight schedule by itself; run against the 2026-11-30 copy of production, the current code prices 1 to 10 points at 2, 5, 9, 14, 20, 27, 35, 44, 56, 70, the fall schedule, and startup changes no price setting. The one path that replaces it is the Apply button, which wrote the formula's `2 * n` over the schedule and a linear 12-per-24-hours over the extension price. Whether Apply was pressed in production cannot be seen from the cloud session. **Changed:** Apply now sets the earning numbers only. Extension and reweight prices are replaced only when a new box, unticked by default, is ticked. **Fall values, to restore by hand if they were overwritten:** reweight schedule `1:2,2:5,3:9,4:14,5:20,6:27,7:35,8:44,9:56,10:70` with a maximum of 10 points; extensions 3 tokens for 24 hours with exponent 1.35; Econ 342's exam-question schedule `N*(1+(q/2)^2)`. **Verification:** `tests/critical-price-formula.R` (Apply without the box leaves every price as it was; with it, prices follow the formula).

- **2026-12-02** — How wages are set is chosen in one place: Settings → Class day → Wage and bidding rules (Kyle: he could not find random wage there, and two controls for it is a confusing overlap). **Finding:** the choice, including random wage, has been in production since 2026-11-24, but only inside the selected date's collapsed "Allocation and bidding" block, labelled "Wage auction pricing". **Changed:** that dropdown is removed. A dropdown at the top of Wage and bidding rules, "How wages are set on the selected class date", offers pay as bid, second price and random wage, and saves with that section's Save button. Choosing second price or random wage on a date that is not in wage bidding switches the date to wage bidding and says so. The date's block shows the rule in force and points to the new place. **Unchanged:** the rule is still stored on the class date; a new class date starts with the previous date's rule; saving a date's other controls keeps its rule; the draw itself. **Verification:** `tests/critical-random-wage-draw.R` (one control on the page, it sets random wage and wage bidding, and the rule survives saving the date's controls).

- **2026-12-02** — Voting Lab role assignment is configured as percentage shares totaling 100%, then deterministically rounded to the current eligible roster with the largest-remainder method. The setup form no longer reads its own label/share inputs inside the parent `renderUI`; only a separate projected-count message reacts, so typing and Tab do not reconstruct the controls. Removed the named-vector fallback that could create `A.A` keys and fail setup/publish. Cross-session polling is selective: game and round transitions refresh the relevant panels, while submissions refresh only the instructor's live count and do not reconstruct setup or in-progress ballot controls. **Verification:** the critical regression covers share validation, 12/13/15-player rounding, initial instructor rendering, custom labels, publishing, simulated external round transitions, a simultaneous ballot, live-count refresh, and byte-stable parent UI during that ballot refresh.

- **2026-12-01** — Voting Lab voter groups may have instructor-defined classroom names such as NIMBY, YUPPIE, or Urbanist. The labels are stored per game in the separate `voting_role_labels` table and lock when assignments are published; stable A/B/C identifiers and their preference orders do not change. Existing games fall back to Type A/B/C. Students see the custom name plus the stable type, instructor summaries show each name and preference order, and strategic aggregates use names without exposing individual ballots. **Verification:** `Rscript --vanilla tests/critical-voting-lab.R` covers defaults, nonblank/distinct validation, persistence, preference invariance, and labeled strategic output.

- **2026-12-01** — Tests run side by side through `tests/run-all.sh`, and the image build uses it (Kyle: get rid of the noise, speed up the testing, no loops in R). **Build gate:** `tests/build-suites.txt` preserves the prior 21 image suites and adds Voting Lab as the 22nd; `tests/suites.txt` lists all 53 supported top-level suites for local runs. One build step runs them one per CPU and prints one line per suite; a suite's own output, including the errors three insurance checks provoke on purpose, goes to a log shown only if the suite fails. **Noise removed at the source:** the bid-window and pending-date boxes no longer make Shiny warn about an empty date (`optional_date_input()`). **Loops:** the roster sync, the Worker grade import and the gradebook and exam-question migration helpers are rewritten with set-based SQL, vectorised parameter binding and `lapply`; the roster sync now makes three statements whatever the class size. **Finding:** loops were not what made the suites slow. A test session draws every page of the app, including Settings and the Live Tracker, because nothing is hidden in a test; that is about two seconds per session, and the slowest suites open dozens. Making that cheaper means changing how the app reads its scope and settings, which is production code and is left for a separate decision. **Verification:** the same command used by the image build, `bash tests/run-all.sh --list tests/build-suites.txt`, passes all 22 suites locally; a full Docker build also passes all 22 in 130 seconds with four workers (image `bfe13134e03a`).

- **2026-11-30** — A sandbox database follows the real database's shape. **Finding:** the sandbox copies table definitions with CREATE TABLE IF NOT EXISTS, which adds nothing to a table it already has. A sandbox made before the per-course work therefore lacked the `course` columns, the item key, the exam-question columns and the rekeyed exam-drop and manual-mark tables; the app's queries for those fail quietly there, so a sandbox balance read as zero and a sandbox grade as empty. Real classes were not affected. **Must remain unchanged:** the real database; sandbox sign-in; what is in an existing sandbox's ledger, grades and questions. **New behavior:** each time a sandbox session starts, every sandbox table gains any column the real table has (`reconcile_demo_columns()`), the two rekeyed tables are replaced if they still have the old key, and the grade index is brought up to date. **Verification:** `Rscript tests/critical-sandbox-schema-upgrade.R` (an old-style sandbox file keeps its rows, gains every column, and answers the balance and grade queries correctly), with `tests/critical-sandbox-separation.R`.

- **2026-11-30** — Exam questions keep the existing system (Kyle). A revealed question's chance of appearing is the draw chance stored on the question (the fall midterm used groups of four with 3, 2 and 1 drawn: 75%, 50%, 25%), and its price comes from the class's or the exam's own schedule on the Exam questions page. This supersedes the 2026-11-26 design in which a revealed question's chance fell with each reveal (6 / (11 + number revealed)) and the Economy formula priced questions from that. **Changed:** the Economy settings panel no longer asks for exam facts or proposes question prices, and Apply no longer writes the exam-question schedule; it still sets extension and reweight prices. The preview shows what each perk is charged now beside the proposal, under a notice that the proposal is not in force until Apply. **Unchanged:** every stored price; `price_formula()` still computes question prices for analysis. **Stale:** `analysis/price_schedule.R`, the preregistration draft and the rehearsal plan still describe the falling-chance design. **Verification:** `Rscript tests/critical-price-formula.R`.
- **2026-12-01** — Added a no-stakes Voting Lab inside Class Job Market → Games & Demos. It reuses app authentication and course/section authorization while storing all game, option, role, round, and ballot state in separate `voting_*` tables. Student identities and individual ballots remain server-side; open rounds show only submission counts, closed rounds remain hidden, and aggregate results appear only after reveal. Instructor mutations are disabled during impersonation. The module supports pairwise voting, sequential agendas, plurality, IRV, approval, negative voting, and strategic replay; ties are explicit and Condorcet cycles and agenda-dependent winners are surfaced rather than collapsed. Existing jobs, tokens, participation/completion records, grades, other games, and top-level navigation are unchanged. **Verification:** `Rscript tests/critical-voting-lab.R`, Games activation/navigation regressions, Class Job Market smoke, parser checks, and immutable image `class-job-market-voting-lab:test` (`sha256:d6ab24a9f6407f738bca93bb9998351c60f78e32b2234c08af0a2992cef704c8`). A deterministic local preview was rendered; an authenticated two-role browser walkthrough and staging promotion remain next actions.

- **2026-11-30** — Rich cumulative exam questions belong only to the Class Job Market Candidate Question Fund, not Review Quiz. The existing Settings → Tokens & spending → Exam questions uploader now accepts a paired ZIP containing prompts, structured tables/graphs, private model answers/rubrics, and a SHA-256 manifest. Graph assets are validated and embedded into the existing question row; no second asset store or question system exists. Imports default inactive for instructor review, then use the existing exam-batch activation, scope, pricing, contribution, and reveal controls. Students receive only unlocked prompts/exhibits; grading material is rendered only in instructor settings. Legacy text/CSV uploads remain supported. **Verification:** Rscript tests/critical-exam-question-rich-content.R; Rscript tests/critical-exam-question-funds.R; Rscript tests/smoke-review-quiz-payout.R.

- **2026-11-28** — Tokens, grade reweights, exam drops and manual-grade marks belong to one student in one course (Kyle: one balance per course; phases 3 and 4 of `ENROLLMENT_ID_DESIGN.md`). **Must remain unchanged, and checked on a database with none of this:** every ledger entry and every balance and grade of a student in one course; approvals, refunds and the one-pending-request rule; the Grades page controls. **New:** `token_ledger` and `grade_reweight_requests` have a `course`; `gradebook_exam_drops` and `assignment_grade_sync_override` are rebuilt once with the course in their key, every row kept. At startup each existing record takes its student's home course. A balance, points earned (and so the participation grade), spending history, reweight allowance and pending request, an approved reweight's effect on the grade, an exam drop and a manual-grade mark are read for the course in the banner only. Every write in this app records that course. One reweight request may await review per student per course. The instructor's reweight lists, exam-drop list, token ledger download and roster balances show the banner course only (the two reweight lists used to show every course's). **Entries with no course** (written by Bonus Pot, Price War, Risk & Insurance, Review Quiz or Class Job Picker, which were not changed) count for the student's home course. **Not done:** those other apps still show and spend one combined balance; problem sets and extension purchases are still one list for the whole app; instructor rosters list a student under their home course only, so a student in two courses does not appear on the second course's instructor screens. **Verification:** `Rscript tests/critical-records-per-course.R`.

- **2026-11-28** — Exam question funds are by exam (the contract under "Exam Question Funds By Exam" is built). **Unchanged, checked on a fall-style database:** every contribution, revealed question, locked price and token; a partly funded question keeps its price and progress; a class with one exam sees the page it always saw, with the same input names; 0.01-token contributions; the price locked at the first contribution; the exam batch switches; inactive questions; the section-or-course pool switch. **New:** each question has an exam (`exam_item_key`, the key of an item in its course's gradebook) and optionally one section. At startup a question whose typed exam name matches a gradebook item is linked to it; one that matches nothing stays fundable under its typed name and is listed on the settings page. Each exam is its own fund: its own next question, its own count of reveals for pricing, and optionally its own price schedule (Settings → exam questions → "Price schedule by exam"; empty means the class's schedule). The student page shows one block per exam when there is more than one. A section-only question is seen and funded only by that section, also when the pool is the whole course. Add and edit use an exam dropdown and a section dropdown. A CSV upload takes `exam` and `section` columns, is read as text, and is refused whole if a row names an exam that is not a gradebook item or a section that is not in the class. The contributions export gains `exam`, `exam_item_key` and `question_section`. **Effect on a running class:** the next unstarted question of an exam is priced by that exam's own count of reveals, not the count across exams. **Verification:** `Rscript tests/critical-exam-question-funds.R`. Not staged and not seen in a browser; the multi-exam student page in particular needs a look.

- **2026-11-28** — The gradebook sync files grades by offering, sign-in email and item key (phase 2 of `ENROLLMENT_ID_DESIGN.md`). **Contract.** *Must remain unchanged:* which fall grades the sync imports, the grade policy, protected and excluded items, manual overrides, and the sync button and its assignment filter. *New behavior:* (1) An offering's ID is now the Worker's course ID: course name without spaces or punctuation, then the term as year-season, e.g. `econ342-2026-fall` (this replaces the `2026fa` form built a day earlier, before anything read it). (2) Every gradebook item has a key: its name reduced to letters and digits, stored when the item is renamed so the key outlives the name (`gradebook_item_names.item_key`). (3) A Worker row whose `courseId` is an offering of the course in the banner is matched exactly: student by `externalId` or `studentEmail` among that offering's active enrollments, item by key in that course's gradebook, grade filed under that course. A row for another course's offering is left for that course. A row whose `courseId` is no offering here is matched as before and counted in the result message. (4) A display name is used only when the email does not match and the name picks out exactly one student; before, the first student with that name was taken. Name matches are counted in the result message so the Worker's IDs can be fixed. *Both copies changed:* the in-app sync (now one function, `import_worker_grades()`) and `scripts/sync-cloudflare-gradebook.R`, which files each row under its offering's course. **Verification:** `Rscript tests/critical-worker-grade-sync.R`, `tests/critical-enrollments.R`. The script was parsed but not run: it needs the live Worker and its token.

- **2026-11-28** — Offerings and enrollments tables (phase 1 of `ENROLLMENT_ID_DESIGN.md`; Kyle: start on them, leave the Worker's code where it is). **Must remain unchanged:** everything. No existing table is altered and nothing reads the new tables. **New:** `course_offerings` (ID like `econ342-2026-fall`) and `enrollments` (one row per student per offering, with section and status), filled from the roster at every startup by `sync_enrollments()`. Existing students go into the fall 2026 offering of each of their courses. An enrollment's ID never changes: a section change or a return from the archive updates the same row, and a student already enrolled in a course is never moved to a later term. A student new to a course is enrolled in the offering for the term in the app-wide setting `current_term` (default `2026-fall`). Instructors and demo accounts are not enrolled. **To do before spring rosters are loaded:** set the current term to `2027-spring` (Settings → Data & tools → Current term). **Verification:** `Rscript tests/critical-enrollments.R`.

- **2026-11-28** — Enrollment IDs (Kyle): each term's teaching of a course is its own offering; one token balance per course; the Worker's student ID is the sign-in email from now on; ECON 102 and perhaps one other course use the Cloudflare sync in spring, so the offerings and enrollments tables and the item-key sync come before the feature freeze, and exam question funds are built on them afterwards. Detail in `ENROLLMENT_ID_DESIGN.md`. Nothing built.

- **2026-11-27** — A grade belongs to a course and a student (Kyle: "ID should be course-user specific"). **Must remain unchanged:** every grade already recorded and every computed grade for a student in one course. **New behavior:** `student_grades` has a `course`; a grade is unique per course, student and item. At startup existing grades are given the student's home course (`assign_grade_courses()`); a row written with no course is read as the home course until then. Uploads, manual and inline edits, the Worker sync and policy-rubric releases file a grade under the course in the banner (the home course outside a session). Reading a grade, the Grades page table, the gradebook download, and the Account page's graded-problem-set check use that course only. "Clear All" and "delete assignment names" now remove only the banner course's grades; before, they removed them for every course. **Not changed, and still by student alone:** tokens, reweight requests, exam drops, sync overrides (see Questions for Kyle). **Known consequence:** a student already active in two courses keeps all earlier grades under the home course. **Verification:** `Rscript tests/critical-gradebook-per-course.R` (a student in two courses with a same-named item has separate grades and separate course grades; clearing or deleting in one course leaves the other).

- **2026-11-27** — One gradebook per course (Kyle). **Contract.** *Must remain unchanged:* every student's computed grade at the moment of migration; category names, weights, items, item weights, drop-lowest and participation settings; approved reweights, exam drops and policy-rubric links (all keyed by name); grades already recorded; the Grades settings page and its controls. *New behavior:* `gradebook_categories` has a `course`. At startup every course that has students gets its own copy of the shared gradebook (`migrate_gradebooks_per_course()`), and from then on reading, adding, editing, renaming and deleting on Settings → Grades touch only the course in the banner; all sections of a course share it. A course with no categories of its own (one created after startup) follows the shared gradebook until its Grades page is opened or a category is added, when it gets its own copy. The shared rows stay as the starting point for new courses. Renaming an item in a course's gradebook renames grades, drops, reweights, sync overrides, assessment imports and rubric links only for that course. A student's grade uses the course of the session viewing it, or the student's home course outside a session. *Not changed:* grades are still stored by student and item name (see Questions for Kyle); the sandbox database, which follows the shared gradebook if its table has no `course` column. **Verification:** `Rscript tests/critical-gradebook-per-course.R` (a shared-gradebook database with two courses and three sections: grades identical after migration and after a second run; a weight change, an item rename and a new category in one course leave the other course's items, grades and exam drop alone; a later course follows the shared gradebook and gets a copy on first edit), with `critical-grade-reweighting`, `critical-gradebook-ux`, `critical-price-formula` and the smoke test. Not staged and not looked at in a browser.

- **2026-11-27** — The price formula counts the answered exam questions as part of the exam, not all of it (Kyle: they are half the exam, five points each when ten are answered, ten each when five are). New fact `question_share`, 50 by default: a question is worth exam weight x share / questions answered. **Effect:** question prices from the formula are half what they were (first reveal for 25 students: 32, was 63). Nothing changes for a class until Apply is pressed in Economy settings; a schedule already applied keeps its prices. **Verification:** `Rscript tests/critical-price-formula.R`; `analysis/price_schedule.R` updated to match.

- **2026-11-27** — Exam question funds: Kyle's answers to the draft contract. (1) The gradebook is meant to be per course; the code has one for the whole app, so this is now a requirement, not a description (see Questions for Kyle). (2) A question is course-wide unless Kyle marks it for one section. (3) Prices are exam-specific and Kyle can change them; a price moves as more questions are bought. The final is 25% of the grade and the 10 of 12 answered questions are 50 points of it. (4) Every price count is within one exam, within the course or the course and section. This applies to every class, not spring only; prices already locked stay as they are. Nothing built yet.

- **2026-11-27** — A fair try pays half the wage, including for the last two weeks of fall (Kyle). This supersedes the entry below that made a set whole number the default. **History:** a try paid half the wage, rounded to a whole token, until commit `4f7a4d5` on 2026-09-09 made it a flat 1 (see the 2026-09-09 entry); Kyle says a flat 1 was never the planned rule. **Changes existing behavior, at Kyle's direction:** from the next promotion a fall try pays half the job's wage, the same amount as before at a wage of 2 and different at any other wage (10 instead of 1 on a job won at 20, 0.5 instead of 1 at a wage of 1). Nothing already paid changes. **Alternative per class:** `try_pay_rule = lowest` (Economy settings, "A fair try pays") pays the lowest wage a random-wage draw can produce, 0.5 or the wage floor, never more than the job's wage. The set-whole-number option is removed: any flat amount above the lowest draw lets a try pay more than completing the job. Both remaining rules keep a truthful bid optimal. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`, `tests/critical-bid-anchor-volunteer-cap.R`, `tests/critical-practice-dates.R`.

- **2026-11-27** — A fair try pays a set whole number of points or half the wage, chosen per class (Kyle). This supersedes the entry below that made half pay the only rule. **Unchanged from before this week:** the default is 1 point for a try whatever the job's wage, so the fall class is paid as it was on 2026-11-11 with no setting touched. **New:** `try_pay_points` (Settings → Tokens & spending → Economy settings, "Points for a fair try") takes any whole number; 0 means half of what the completed work would have paid. It is read for the class in force and can differ by section. One rule, `try_pay()`, still covers assigned jobs, voluntary contributions, cold-call fill-ins, the bulk job import, and end-of-term practice pay. Asking a question on a random-wage date still pays its one token for a success or a try. **Known consequence:** with a set number, a try can pay more than completing a job whose wage is below that number (a random-wage draw starts at 0.5). **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R` (default, another number, half, a section's own rule), `tests/critical-bid-anchor-volunteer-cap.R`, `tests/critical-practice-dates.R`.

- **2026-11-27** — A job's cold-call kind comes from its exact name, not from part of it (Kyle). **Unchanged:** the standard jobs resolve as before: "Cold call: answer a question" and "Volunteer: answer a question" are answers, "Cold call: graph/answer on board" and "Volunteer: graph/answer on board" are board work, "Volunteer: ask a question" is a question. Letter case and outer spaces are ignored. **New behavior:** a job with any other name has no kind. Recording an Answer or Board cold call when no job has the exact name pays the first cold-call job's wage, as before for unrecognized names; on a random-wage date a volunteer job with another name is paid as a question (one token), not as a fill-in. A renamed job must be added to `COLD_CALL_JOB_KINDS` in `apps/class-job-market/app.R`. **Verification:** `Rscript tests/critical-cold-call-bidders-and-wage-floor.R` (exact names, case and spaces, near-miss names such as "Cold call: board task" and "Task: answer a question", and the fallback).

- **2026-11-27** — A fair try pays half; asking a question pays one token (Kyle). This supersedes the two entries below on a drawn question wage and on a fair try paying in full. **Changes existing behavior, at Kyle's direction:** a try used to pay a flat 1 token everywhere (in the code since at least 2026-11-03). It now pays half of what the completed work would have paid, through one rule, `try_pay()`: assigned jobs, voluntary contributions, cold-call fill-ins, the bulk job import, and end-of-term practice pay. For the fall class this is the same amount whenever the wage is 2 (most of its jobs), 0.75 instead of 1 at a wage of 1.5, and 0.5 instead of 1 at a wage of 1; it applies from the next promotion and does not change anything already paid. **Asking a question:** on a random-wage date it pays one token, once per class, whether scored as a success or a try (a class may set another amount in Economy settings); no wage is drawn for it and nobody bids on it. The question-draw top setting was removed. **Unchanged:** a stepped-in answer is a cold-call fill-in at the cold call's drawn wage, not limited to once per class. Students are not shown that wage. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`, `tests/critical-practice-dates.R`, `tests/critical-bid-anchor-volunteer-cap.R`.

- **2026-11-27** — Every answer is paid if right or a fair try; questions cannot be used to farm points (Kyle). **Must remain unchanged:** non-random dates; scoring of assigned jobs (a try still pays 1). **New behavior:** (1) on a random-wage date a fair try at a stepped-in answer or board problem pays the cold call's drawn wage in full, as a recorded cold-call answer already does; a miss pays nothing. (2) `question_wage_top` (per section, in Economy settings) is the top of the draw for asking a question, separate from the job limit. A student can ask every class at no risk, so with the job range a question a class would exceed full credit on its own (simulated: everyone at 100%). With a top of 3 on a threshold of 100, asking every class adds at most about a quarter of full credit. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`.

- **2026-11-27** — Asking a question gets its own randomly drawn wage (Kyle). The workflow for every bid job is unchanged: a wage is drawn for the day, everyone whose bid is at or below it is in the pool, and one is picked at random. Asking a question sits outside that, so on a random-wage date it has its own wage drawn for the date, paid to a student who asks, at most once per class. Nobody bids on it: a bid cannot commit a student who chooses when to speak, so it would carry no information. **Must remain unchanged:** non-random dates; a class that sets a volunteer wage still pays that set wage. **New behavior:** `freeze_class_wages()` draws a wage for each unprompted volunteer job on a random-wage date (same range as the other jobs); with the no-anchor switch on, students see "Drawn each class" instead of the number. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`.

- **2026-11-27** — Volunteering means asking a question; a stepped-in answer is a cold-call fill-in (Kyle). **Must remain unchanged:** practice dates and every date without the random-wage rule: all voluntary contributions follow the set volunteer wage and the one-paid-per-class limit as before. **New behavior:** on a random-wage date, a voluntary contribution on a job named for answering or board work (and not for asking) is a fill-in for a cold call no bid cleared: it pays that cold-call job's drawn wage, ignores the set volunteer wage, and neither counts toward nor is blocked by the one-paid-contribution limit. Asking a question, and any other volunteer job, keep the set wage and the limit. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`. Not yet decided: the wage for asking a question (a small set wage, or recorded only), and how many answers per class are paid.

- **2026-11-26** — One panel sets a class's economy (Kyle: agrees with limit 10 / threshold 30, volunteer wage 1, and the price rate, and wants a simple way to adjust them). **Must remain unchanged:** a class that has not pressed Apply; a box left at 0 keeps the earlier behaviour (each job's own wage as the top of its draw, the gradebook's participation maximum, the class's volunteer wage). **New behavior:** Settings → Tokens & spending → Economy settings holds, per section: `wage_upper_limit` (one top for every job's random-wage draw, replacing each job's own wage), `participation_full_credit` (earned points for full participation credit, read for the student's own section through `participation_full_credit_for()`), `volunteer_flat_wage`, and the price rate as one number (points per percentage point of course grade). Course facts and exam assumptions are folded under a disclosure. The volunteer-wage box was removed from Class day so the number has one home. **Verification:** `tests/critical-price-formula.R`.

- **2026-11-26** — Spring decisions (Kyle). A blank bid means not entering the market for that job and is treated as above the limit. Data Science practice work is paid from that section's own average wage for the job. Adds and drops stay in the sample; adds happen within the practice period. Policy news runs every week and students bid on it; discussion leader is dropped; one-off roles are posted as a generic "Odd job". No purchase windows or deadlines for perks. Reweighting stays in the app with its pricing toggle. Registration: AEA RCT Registry or OSF, by the week before the semester. The IRB form will be updated. Two freeze dates: a feature freeze and a full freeze. Treated as accepted, because they were listed and not objected to: upper wage limit 10 for every job, full credit at 30 points, volunteer wage 1, price rate 10 points per grade point.

- **2026-11-26** — Reweighting is priced per student, and the exam-question fund can be pooled by section or by course (Kyle). **Must remain unchanged:** with both switches at their defaults, reweight prices follow the schedule alone and each section has its own question pool, as before. **New behavior:** (1) `reweight_price_by_gain` (per section, in the Price formula panel): a reweight costs the larger of the schedule price and rate x the student's own grade gain from that request, computed from recorded grades with the same code that previews the reweight; the schedule price is the floor, so a request made before the relevant grades exist is never cheaper than standard. (2) `flex_pool_level` (stored for the course): "course" pools contributions and reveals across all sections under one key and prices each question for the whole course's enrolment; contributions already made stay with the pool they were made in. Both are set in the Price formula panel and saved by Apply. The exam-question prices already follow the panel's parameters. **Verification:** `tests/critical-price-formula.R`.

- **2026-11-26** — One formula sets the perk prices (Kyle: "a simple formula with the parameters I set that determines everything"; final exam is 25% of the grade). price = rate x percentage points of course grade the perk is worth; rate = points a typical student has to spend / grade points those should buy. **Must remain unchanged:** every class's prices until its instructor presses Apply; how a purchase is charged. **New behavior:** Settings → Tokens & spending → Price formula holds the parameters, previews the prices, and on Apply writes the three settings the app already charges from: extension pricing (now allowed to be proportional to hours, exponent 1), the exam-question cost formula for the section, and the reweight cost formula. Extension and reweight prices are stored at the level Settings is saving to; the question formula and the parameters are stored for the section. Reweighting uses an assumed score gap, not each student's own. **Verification:** `tests/critical-price-formula.R`.

- **2026-11-26** — Prompted and unprompted participation are paid differently (Kyle). A cold call is prompted and paid the bid-based wage for its job. A voluntary contribution is paid a set wage. **Must remain unchanged:** classes that set no volunteer wage (default 0) pay volunteers the class's volunteer wage as before; the one-paid-contribution-per-class limit. **New behavior:** `volunteer_flat_wage` (per section, Settings → Class day → Wage and bidding rules) fixes the pay for a successful voluntary contribution; a try pays the smaller of 1 and that wage; the student-facing volunteer wage list shows it. **Verification:** `tests/critical-cold-call-bidders-and-wage-floor.R`. **Perk pricing principle (Kyle, not built):** extension and exam-question prices are set so a point buys the same expected course-grade gain through either. Problem sets: 15% of the grade, six sets of 100 points, 2 points off per hour late, so an hour of extension is worth 0.05 percentage points on every set. Final: answer 10 of 12 five-point questions; 24 candidate questions posted for purchase; a revealed question's chance of appearing falls as more are revealed.

- **2026-11-25** — Practice dates run like any other date; the practice lottery is removed. **Decision (Kyle):** no separate lottery, schedule, seed, or fixed arms. On a practice date everybody is in the pool, there is no token wage, and students get feedback. This supersedes the 5/10/10 arms and the lottery entry below. **Must remain unchanged:** paid dates (draws still use bids), and every class with no practice dates. **New behavior:** on a practice date `run_job_draw()` draws each job at random from the whole class and ignores bids, while the date keeps its bid form for baseline bids; redraws and single-job draws on a practice date also come from the whole class; cold calls on a practice date are open to everyone even with the bidders-only switch on. The research table's `practice_assigned` and `practice_jobs_n` are derived from who was drawn (or answered a cold call) on practice dates. Removed: `practice_arms` / `practice_turns` tables, the generator, its Settings panel, the schedule download, and the practice-turn steps on the run sheet. Kept: the run sheet and the deviations log. **Why it is still a valid experiment:** the draw is random and unrelated to bids, so being drawn for a job is the random assignment. **Verification cases:** `tests/critical-practice-draw-and-run-sheet.R`, `tests/critical-research-tables.R`, `tests/student-lite.R`.

- **2026-11-25** — Practice lottery, run sheet, and deviations log. **Decision (Kyle):** build them, so the spring routine is hard to run sloppily and departures are recorded. **Must remain unchanged:** every class with no practice schedule: draws, redraws, scoring, and exports behave as before (the research table gains two blank columns). **New behavior:** (1) `generate_practice_schedule()` writes a section's lottery once from a seed (no-practice group of 5, the rest split between one and two jobs, jobs balanced, each job's turns spread over the practice meetings) and reports a SHA-256 hash; it refuses to regenerate. (2) On a practice date of a class with a schedule, `assign_practice_turns()` gives due turns to their students as zero-wage assignments; a full draw is refused; a practice job cannot be passed or redrawn; Absent records the absence without a replacement; missed and absent turns carry to the next practice meeting. (3) `class_run_sheet()` derives each step's status from recorded data and is shown at the top of the fast tracker. (4) `log_deviation()` records departures; a logged deviation marks its step as excused. (5) Exports: practice schedule, class deviations, and `practice_arm` / `practice_assigned` columns in the student × job × date table, which is the treatment variable for H1. **Verification cases:** `tests/critical-practice-lottery-run-sheet.R`, `tests/student-lite.R`.

- **2026-11-25** — Spring catalog, practice arms, and cold-call draws (Kyle). **Catalog:** five core jobs (note taker, prior lecture summary, reading summary, cold call: answer, cold call: board work); policy news registered as a short in-class presentation; discussion leader registered as a rare job; skeptic dropped. Only the core five are in the practice lottery and the primary analysis. **Practice:** three weeks; per section 5 students get no practice job, 10 get one, 10 get two (30 turns, one per core job per meeting). **Cold calls:** answering and board work are separate jobs; the kind is chosen before the draw and only students whose bid cleared that job's wage are drawn or paid (`cold_call_eligible(..., kind)`), in both trackers, when `cold_call_bidders_only` is on. With the switch off the single Draw button and the full pool are unchanged. **No anchor:** no wage is shown before bidding; each job's wage field is the undisclosed top of the random draw. The wage-floor setting stays, unset. Preregistration §6.1a and Appendix B, the design note, and the student explanation were updated to match.

- **2026-11-24** — Random-wage dates pay the drawn wage, with an optional floor; paid cold calls come from bidders. **Decision (Kyle):** paying the winner's own bid is not incentive compatible, so the drawn wage stays the pay; a floor on the draw keeps the wage from being trivially low. Cold calls pick among students whose bid on a cold-call job is at or below that job's drawn wage; volunteering is always open. **Must remain unchanged:** every class that sets neither switch (both default off): the draw range and the cold-call pool are as before. **New behavior:** `random_wage_floor` (per section/course/app) removes wages below it from the draw grid; `cold_call_bidders_only` restricts the cold-call pool through `cold_call_eligible()`, in both trackers, using the bids recorded at the date's first draw when they exist. On dates without the random-wage rule any bid on a cold-call job counts. Both are set under Settings → Class day → Wage and bidding rules. **Verification cases:** `tests/critical-cold-call-bidders-and-wage-floor.R`. This closes the open pay-rule question below.

- **2026-11-24** — Spring design decisions (Kyle). (1) Perk prices follow the perk's marginal benefit: later-assignment extensions cost more, and an exam-question contribution costs more the likelier the question is to appear. Not built; the schedule must be a fixed, announced formula before it can be registered. (2) The Data Science section is in the experiment from the start, as planned. (3) Paid cold calls are drawn only from students who bid on the cold-call job; volunteering stays open to everyone. Not built: the cold-call draw currently picks from every present student. (4) Open, see Questions for Kyle: whether a random-wage winner is paid the drawn wage (as built) or their own bid.

- **2026-11-24** — The Live Tracker's "N students assigned" line reports the per-section reveal state, not the retired app-wide flag. **Decision (Kyle).** **Scope:** display text only, in the Job Assignments panel of the main Live Tracker. Out of scope: who can see what, the Reveal/Hide button and its handlers, the reveal table, the fast tracker, and every student page. **Must remain unchanged:** `assignment_is_revealed`, `toggle_section_reveal`, and the rows they read and write; the button's label and the group it acts on; draws, redraws, and commits. **New behavior:** for the sections in the instructor's current scope the line reads "Visible to students" (start and end groups both shown), "Visible to students (start of class)" or "(end of class)" (one group shown), or "Hidden from students". When the sections in scope differ, each is named, e.g. "01: visible (start of class) · 02: hidden". The line always describes both groups; the button still describes only the group picked in "Reveal group". **Dependency check:** the text comes from one new function, `section_reveal_status_text`, which calls `assignment_is_revealed` on the reveal rows the tracker already loads (`td$section_reveals`), so it cannot disagree with what students are shown. `td$revealed` had one reader, this line; the local variable stays in place, commented as retired, because `tests/critical-live-score-audit.R` pins it. **Verification cases:** after the instructor clicks Reveal for section 01's start group the line reads "Visible to students (start of class)" and the button "Hide"; section 02 still reads hidden; showing the end group gives "Visible to students"; hiding everything returns "Hidden from students"; rendering the tracker writes nothing to the reveal table; setting the old flag to 1 does not change the text.

- **2026-11-24** — Draw or redraw one job at a time; show students their job on the fast page; keep tracker rows on one line. **Decision (Kyle).** **Must remain unchanged:** the full draw, Pass, and Absent; what the main app's Today page shows; who can see a job before it is shown. **New behavior:** (1) `run_job_draw(..., post_id=)` fills only that job's open slots, leaves every other assignment alone, and skips students marked absent today or who already held that job; a full job is refused with a pointer to Redraw. (2) `redraw_job(..., reason="redrawn")` hands a job on with status `redrawn`: no absence and no pass is recorded against the student. Both are buttons in the main Live Tracker ("Draw one job", "Redraw") and on the fast tracker. (3) The fast student page lists the student's own jobs for the class date with instructions and wage (no wage on practice dates), only after the instructor shows that group to their section, by `assignment_is_revealed`; before that only a count is sent. (4) Live Tracker tables and buttons no longer wrap; on a narrow screen a table scrolls sideways. **Verification cases:** single draw changes no other assignment; absent student not picked; plain redraw records no absence; a hidden job's name is not sent to the student.

- **2026-11-24** — Build the student-page preservation tests and build out the fast tracker. **Decision (Kyle).** **Must remain unchanged:** every draw, redraw, reveal, and commit outcome in the main Live Tracker; what students see and can do on every page; the fall class's settings. **New behavior:** (1) `tests/critical-student-page-preservation.R` covers the seven checks the Frozen Navigation Consolidation Plan requires. It pins content and actions, not tab names, so the reorganization can change two constants (`TABS`, `STUDENT_OUTPUTS`) and must leave the rest passing. (2) The fast tracker (`/student-lite/tracker`) can now run a whole class: draw jobs (all / start / during / end), show or hide them for the section, Pass or Absent on an assigned job, Undo last, and Commit. (3) The rules behind those buttons moved, unchanged, out of the session function into shared functions (`run_job_draw`, `redraw_job`, `toggle_section_reveal`, `commit_pending_scores`, with `compute_draw_pairs`, `.apply_tiebreak`, `filter_posts_for_draw_timing`, `.commit_live_score_event`, `token_credit`, `round_is_practice`); the main handlers call them and report the result. (4) The Account page's "Assignments" link jumped to a tab that does not exist and did nothing; it now reads "Policy Brief" and opens that tab. **Verification cases:** main-app draw, random-wage, saved-draw, practice-date, audit, and offer suites unchanged; fast-tracker actions refused for students and for instructors of other sections; a commit pays exactly the waiting amounts; Pass moves the job within the section and records no absence; admin actions sent from a student session change no data.

- **2026-11-24** — Settings has seven pages instead of eleven sections. **Decision (Kyle):** every page is crowded, and some Settings sections are redundant or useless as their own page. **Must remain unchanged:** every control, its input id, its handler, and what it saves; student-facing navigation (frozen plan below); programmatic jumps to `policy_rubrics`; the gradebook poll gate. **New behavior:** pages are Class day (`round_setup`: date, allocation and bidding, bid lock, plus wage and bidding rules from Jobs, the Today announcement from App Settings, and Game Controls), Jobs (posts, types, templates), People (`students` roster and admin access), Tokens & spending (`token_admin` tools as collapsible groups, plus Spending Options), Grades, Policy project (rubrics plus policy group assignments from Students), Data & tools (exports plus app name and other-app links). Settings opens on Class day. The old ids `spending`, `game_controls`, `app_settings`, `sandbox_demo` still resolve through `settings_page_for()`. **Verification cases:** each moved block appears on exactly one page; no input id repeats on a page; old addresses render; all other suites unchanged.

- **2026-11-24** — Tidy the instructor screens and add a fast in-class tracker. **Decision (Kyle):** Settings is crowded, Live Tracker is clunky, and the tracker should respond like the students' fast bid page. **Must remain unchanged:** every control, input id, handler, and rule on the Live Tracker and Settings; what a cold call, voluntary contribution, or scored job is worth; the audit and commit step. **New behavior:** (1) Settings → Jobs is four collapsible groups (jobs for the date, job types, wage and bidding rules, templates) and the setting-level selector folds away; open groups are remembered in the browser across redraws. (2) On the Live Tracker the draw filter sits beside Draw Jobs and keeps its value, and Add Assignment by hand and the repair button are folded or toned down. (3) The scoring rules moved out of the Live Tracker's handlers into `cold_call_wage_for`, `queue_cold_call`, `queue_volunteer_event`, and `queue_assignment_score`, which the handlers now call. (4) The Student Lite service serves `/tracker`, an instructor page for cold calls, volunteers, and scoring today's jobs, which calls the same functions and queues into the same audit. **Verification cases:** the existing Live Tracker suites pass unchanged apart from one source-text locator; the tracker refuses students and other instructors' sections; a draw freezes wages, closes bidding, and skips absent students; recorded amounts equal the hub's; the paid-volunteer limit applies; an insured pass is refused; a job is scored once and only for its own section; nothing is paid before the audit is committed.

- **2026-11-24** — Settings have three levels: section, course, and app-wide. **Decision (Kyle).** **Must remain unchanged:** every setting's value and where it is saved, for anyone who does not choose a level; the older per-scope keys (`key::<course>::<sections>`) keep working. **New behavior:** a setting is read for the session's section first, then the course, then app-wide (`key@section:<course>/<section>`, `key@course:<course>`, `key`), with the older per-scope form read between section and course for settings that were kept that way. Settings has **Save settings for:** with four choices: each setting's usual place (the default), only this section, the whole course, or every course. Whatever form is saved next is stored at that level. A section or course stores a value only where it differs from what it would follow anyway, and saving a value equal to the level above removes the stored one, so saving a whole form for one section pins only the fields that changed. The same panel lists what is saved for the course and its sections, with a Remove button each. App bookkeeping (`active_round_id`, the export salt, migration markers and similar) is never per course. Fourteen handlers that wrote the settings table directly now go through this layer. **Also:** a draw now locks bidding for its own course/section instead of for every class. **Verification cases:** resolution order with and without a session; pooled sections fall to the course value; several sections saved at once; app bookkeeping unaffected by the chosen level; default saves stay app-wide; section and course saves through the real Settings form reach only the right students, including through helpers such as the bid lock schedule; an unchanged form re-saved for a section stores nothing new; removing a value restores the level above, and another course's value cannot be removed; a draw in one section does not lock another section or course.

- **2026-11-24** — The sandbox is entirely its own. **Decision (Kyle).** **Must remain unchanged:** everything a real session does. **New behavior:** any database call made while a session is running, from any function in the app, goes to that session's own database (`session_database()` reads the handle each session registers in `session$userData`). A sandbox session therefore keeps its own settings, wage freezes, bid records, score events, offers, and sign-in tokens, with no per-function wiring to forget. `main_con()` is the app's own connection, used at startup, by the change loop, and outside any session. This supersedes the narrower per-helper binding made earlier the same day. **Verification cases:** with identical ids on both sides, a sandbox draw, cold calls, an offer, settings saved through the Settings form and through app-level helpers, and a stored sign-in token leave the real database's settings, tokens, wages, bids, assignments, and events unchanged; sandbox sign-in works in a browser for student and instructor, survives a reload, and does not sign the browser in to the real app.

- **2026-11-24** — The sandbox must not touch the real class's records. **Requirement (Kyle):** the demo sandbox and all courses are completely separate. **Finding:** a sandbox session uses its own database for its own queries, but several app-wide helpers defaulted to the main database: the wage freeze, wage snapshots, clearing wages, the overdue-job list, and every handler that opened its own transaction. Because the sandbox copies class dates and jobs with the same ids, a sandbox draw could freeze the real date's wages, and after 2026-11-24 also lock the real date's bids. **Must remain unchanged:** all behavior for real sessions. **New behavior:** inside a session those helpers and `get_con` are bound to the session's own database (`demo_server_init` now also returns `get_con`), and the shared change loop watches the main and sandbox databases as separate signals, each heard only by its own sessions. **Verification cases:** with identical ids on both sides, a sandbox draw, an answered cold call, a passed cold call, and an offer leave the real database's wage snapshots, bid locks, assignments, score events, offers, and bids unchanged; the test fails if either the helper binding or the connection binding is removed; a sandbox commit signals sandbox sessions only and a main commit signals main sessions only. **Still shared, not changed here:** settings (`labor_settings`, `arcade_config`) and sign-in tokens live in the main database for every session, so a setting saved in the sandbox is saved for real; and courses share one database, separated by course/section scope.

- **2026-11-24** — Merge `feature/student-lite-demo` and `feature/shared-polling` into `main`. **Decision (Kyle).** **Effect on deploy:** shared polling and the split Job Market tab are on by default and change how every Class Job Market page refreshes; `SHARED_POLLING=0` in the Shiny service's environment restores the previous timers, but the split tab and the export page's Refresh button stay. The Student Lite service does not run unless started. Its nginx route and the login relay's extra return path take effect only when the server pulls `nginx.conf` and the demo-kit image is redeployed; until then everything else works and only `/student-lite/` is unavailable.

- **2026-11-24** — One export per unit of analysis. **Decision (Kyle):** everything recorded at the same key goes in one table. **Must remain unchanged:** the existing per-topic exports and their columns. **New behavior:** Settings → Exports → Research Tables has two downloads, both honouring identity masking. (1) **Student × job × class date** (key `user_id, round_id, job_post_id`): every student in the course/section crossed with every job post on every class date, with date settings, absence, posted and frozen wage, the bid as it stood at the draw and the latest bid, lottery eligibility on random-wage dates, the assignment, outcome and tokens, voluntary contributions on that job, and offer responses for that job. (2) **Offers and cold calls × student** (key `event_type, event_id, user_id`): one row per student present for each offer to the class and one row for the student called in each cold call, with the job, the wage, the bid at the time, and the response. A pass or firing is attributed to the answer job and flagged `job_inferred`. This replaces the separate Job Offers download added earlier the same day. **Supporting change:** `job_wage_bid_locks` records each bid at the first wage freeze for a date. On random-wage dates a re-run of the draw, and the absent/pass redraw, now use those recorded bids, because the wage is known once winners are revealed and a later bid could be aimed at it. **Verification cases:** complete grid with unique keys and no other-section students; a date with no activity present and empty; bid at draw versus later edit; eligibility, assignment, volunteer fill, outcome, voluntary and offer counts in the right cells; cold-call answer and pass rows; masked versions; a bid lowered after the draw never wins a re-run.

- **2026-11-24** — Log every offer of an unfilled job to the class. **Decision (Kyle).** **Must remain unchanged:** the draw, the drawn wage, Add Assignment Back, and all other dates. **New behavior:** on a random-wage date, Live Tracker → Job Assignments has **Offer A Job To The Class**: pick the job, who took it (or nobody), and optionally who else volunteered, then Record offer. `job_offers` stores the job, drawn wage, taker, and linked assignment; `job_offer_audience` stores one row per student present in the section (not marked absent) with their bid at that moment and a response of `took`, `volunteered`, or `passed`. A taker is assigned at the drawn wage, marked `volunteer_fill` when their bid was above it or missing. Settings → Exports has a **Job Offers** download, one row per offer per student, which honours identity masking. **Verification cases:** refused on other dates and before the draw; taker, volunteer, and passers recorded with bids; absent and other-section students excluded; a later bid change does not rewrite the record; no double take; an untaken offer is still recorded; masked and unmasked exports.

- **2026-11-24** — On random-wage dates a volunteer can fill a slot at the drawn wage, even below their own bid. **Decision (Kyle).** **Must remain unchanged:** Add Assignment Back on every other date (posted wage, mode `manual`), the lottery, and the fixed drawn wage. **New behavior:** on a random-wage date, Live Tracker → Add Assignment Back pays the added student the wage drawn for that job instead of the posted maximum. If the student's bid is above that wage, or they did not bid, the assignment is recorded with mode `volunteer_fill`; an eligible student added back is `manual`. It is refused until the date's draw has been saved, because no wage exists before then. **Verification cases:** refused before the draw; a 5,000 bidder and a non-bidder are both paid the drawn wage and marked `volunteer_fill`; the lottery winner is unaffected; an eligible student added back is `manual` at the drawn wage; a pay-as-bid date still uses the posted wage.

- **2026-11-24** (branch `feature/shared-polling`) — The Job Market bid form no longer loses what a student has typed. **Decision (Kyle):** instructor actions must not wipe unsaved bids, and a new class date must keep prior bids. **Must remain unchanged:** what the Job Market tab shows, the bid rules and locks, saved bids carrying forward to a new class date, and a classmate's bid save not affecting other students. **New behavior:** the tab is a fixed shell with three independent parts (summary, bid form, history), so a draw, score, reveal, or redraw redraws the summary only. The bid form rebuilds only when the class date or its bidding settings, the job list, or the student's own saved bids change. When it does rebuild, a number typed but not saved is carried into the new form, matched by job, so it also survives a new class date, where each job is a fresh copy with a new box. The same applies to ticket boxes. **Verification cases:** an assignment, a score, and a classmate's bid leave the form unbuilt; a job added twice in a row keeps two unsaved numbers; a new class date made by the instructor in a second process keeps the saved bid and the unsaved numbers; saving stores what is on screen.

- **2026-11-24** (branch `feature/shared-polling`) — Replace per-session polling in Class Job Market with one app-wide change loop, and stop the export page rebuilding on a timer. **Decision (Kyle):** try shared polling; the export page only needs to update on demand. **Must remain unchanged:** every page still reflects changes made by any session or process; tab gating; all existing poll contents and intervals when `SHARED_POLLING=0`. **New behavior:** one loop reads two SQLite change counters each second and tells sessions to run their existing checks only when something changed (at most once per three seconds, never dropping the last change), plus a round once a minute for clock-driven changes; a session re-checks at once after its own write or a tab switch; the export page has a Refresh button instead of a five-second rebuild. Details and measurements are in `POLLING_AUDIT.md`. **Verification cases:** no session queries while nothing changes; a change by another session, and by another process, reaches the page; the last change in a burst is delivered; an unrelated student's ledger entry does not rebuild this student's wallet; a tab switch refreshes at once; the session count returns to zero; fallback mode passes the existing suites. Not for `main` until staged in a browser with a real class date.

- **2026-11-23** — The saved wage-bidding draw can apply the class date's settings, behind a switch that is off. **Decision (Kyle):** build the fix now so it can be demoed, but keep it off so the fall class is not repriced. **Must remain unchanged (switch off, the default):** Draw Jobs pays each winner their own bid and allows multiple jobs whatever the date's settings say, as it always has; random-wage dates apply their settings as before; Preview is untouched. **New behavior (switch on):** Draw Jobs passes the date's `allow_multiple_jobs` and `wage_pricing_rule` to the draw for every rule, so it matches Preview: a uniform-second-price date pays every winner the lowest losing bid and a one-job-per-student date gives no student two jobs. The switch is per course/section (`draw_uses_date_settings`), in Settings → Jobs → Volunteer Clearing Wage block, saved with that block's Save button. **Note for the descriptive paper:** fall wages were pay-as-bid in practice on every non-random-wage date, including any date set to uniform second price. **Verification cases:** `tests/critical-saved-draw-date-settings.R` drives `run_draw_btn` with the switch off (all four rule/multiple-job combinations give the historical draw), on (uniform pays 3 on bids 1, 2, 3; no duplicate students on one-job dates; pay-as-bid with multiple jobs unchanged), and off again.

- **2026-11-23** (branch `feature/student-lite-demo`) — Student Lite uses the hub's Google sign-in. **Reason (Kyle):** students sign in with Google, so a password-only page is not usable. **Approach:** no second OAuth flow. The existing login relay already stores a token in `arcade_sessions` and sets the site-wide `arcade_token` cookie; Student Lite validates that cookie with the hub's own `lookup_token`, so one sign-in covers both. Password login now issues the same token, and sign-out deletes it. **Changes outside `student-lite/` on this branch:** `apps/demo-kit-site/lib/shiny-oauth.js` allows `/student-lite/` as a login return path (other return-path rules unchanged, with tests), and `nginx.conf` routes `/student-lite/` on the shiny domain to the service.

- **2026-11-23** — Trial a faster student page on a separate branch (`feature/student-lite-demo`). **Decision (Kyle).** **Approach:** `student-lite/` is a small HTTP service plus one static page for points and wage bids. It reads and writes the same SQLite database and sources `apps/class-job-market/app.R`, so bid-window, bid-lock, biddable-job, no-anchor, and password rules are the hub's own functions and there is no second datastore, in line with `CLOUDFLARE_MIGRATION_AUDIT.md`. Nothing under `apps/` changes on this branch. **Out of scope:** Google sign-in, assignments and reveals, spending, grades, and all instructor workflows. Not for merge to `main` until a classroom demo and an explicit decision.

- **2026-11-23** — Exports can mask student identities. **Decision (Kyle):** add a masked-ID download to the export page using a hash of the student user ID. **Must remain unchanged:** every existing export's columns and contents when masking is off. **New behavior:** Settings → Exports has a **Mask student identities** checkbox. When ticked, each of the ten CSV exports replaces names and user IDs with `masked_id`, a 12-hex-digit prefix of SHA-256 over a secret salt plus the lower-cased user ID. The salt is generated once and stored in `labor_settings` (`export_mask_salt`), so IDs are stable across files, sessions, and terms on this database but cannot be recovered by hashing a list of email addresses. Free-text `note` columns are omitted from masked files because they can contain names. A separate **ID key (private)** download lists user ID, name, course, and section beside each masked ID. **Verification cases:** unmasked files have their previous columns and no internal ID; no masked file contains a student's name or email; IDs agree across all files, the key, and a later session; IDs ignore case and surrounding spaces; an unsalted hash of the email does not match.

- **2026-11-23** — Assigned jobs get a **Pass** action beside the absent redraw. **Decision (Kyle):** a student who passes on an assigned job stays in the pool for other jobs. **Must remain unchanged:** the absent redraw (records the absence, redraws, keeps the original unpaid), cold-call Pass & Redraw and its Pass Insurance claim, and unassign. **New behavior:** in Live Tracker → Job Assignments the old "Redraw" button is labelled "Absent" and a "Pass" button sits next to it. Pass keeps the original assignment unpaid with status `passed_redrawn` (shown as "Passed / redrawn"), redraws the job under the same rules as the absent redraw (on random-wage dates only among students who bid at or below the drawn wage, otherwise the slot stays empty), and does not write a class absence, so the student remains eligible for cold calls and other jobs but cannot be redrawn into the job they passed on. Passing on an assigned job does not pay a Pass Insurance claim. **Verification cases:** pass redraws and records no absence; a repeat click does nothing; the passer is still drawn for cold calls; with nobody eligible on a random-wage date the slot stays empty; the absent redraw still records the absence.

- **2026-11-23** — Kyle will demo the random-wage rule in the current term, on class dates he selects. This supersedes "wait for spring" for this one rule only; every other experiment switch stays off for fall unless he turns it on. **Must remain unchanged:** all dates not set to random wage. **New behavior for the demo:** on a random-wage date the absent-student redraw picks a replacement only among students who bid at or below the drawn wage and pays the same drawn wage; with no such student the absence is recorded and the slot stays empty. On other dates the redraw is unchanged. Staging on an immutable image is still required before production.

- **2026-11-23** — The experiment uses a random-wage draw, and unfilled slots are acceptable. **Decision (Kyle).** **Must remain unchanged:** pay-as-bid and uniform-second-price dates, the bid form, bid locks, cold-call and volunteer logging, and every existing class date. **New behavior:** class-date pricing has a third option, `random_wage` (Settings → Job Market Controls → wage pricing). On the first saved draw for the date each non-voluntary job's wage is drawn uniformly from the 0.5-step grid up to the job's posted wage, stored in `class_wage_snapshots` with source `random_draw`, and never redrawn. Students who bid at or below it are eligible, winners are chosen by lottery up to the slots, all are paid the drawn wage, and a slot with no eligible bidder stays empty. Cold-call and volunteer pay inherit the drawn cold-call wage. Preview uses a throwaway wage. No bid ceiling is needed under this rule. **Verification cases:** drawn wage always on the grid and at most the posted wage; winners always have bids at or below it and are paid exactly it; opt-out bidders and non-bidders are never chosen; re-running the draw keeps the wage; all-high bids fill nothing; a pay-as-bid date still gives the lowest bidders their own bids.

- **2026-11-23** — Consolidate all instructor policy-project evaluation under Settings → Policy Rubrics. **Scope:** Assignments → Policy Brief is a read-only team project view for instructors, matching the student-facing topic, question, membership, milestones, status, instructor note, and progress-report context without instructor edit controls. Settings provides one team selector and one component selector for Topic & guiding question, Presentation, Progress report / revision memo, and Written policy brief; the selected component shows the relevant stored submission beside its feedback/rubric controls. **Invariants:** existing topic review state, rubric draft/release, gradebook write-back, student editing, and course isolation are preserved. **Out of scope:** storing presentation or written-brief files; those components state explicitly when no app-managed artifact exists. **Acceptance:** an instructor can select a team, see its members, switch among all four components, read every app-stored response for that component, and save or release feedback from the same workspace.

- **2026-11-23** — Show student policy-project work inside the instructor's grading workflow. **Scope:** the selected team's proposed topic/question and all five saved progress-report responses appear in both Assignments → Policy Brief review and Settings → Policy Rubrics, with draft/submitted status and the relevant timestamp. Final-brief file ingestion is out of scope. **Invariants:** student editing/submission, instructor topic approval, rubric draft/release, gradebook write-back, and course/section isolation remain unchanged. **Acceptance:** an authorized instructor selects a team and can read its question plus feedback, importance, diagnosis, revision plan, and uncertainty responses before assigning rubric scores. **Dependency check:** reuse `policy_group_assignments` and `policy_progress_reports`; do not duplicate or migrate submission state. **Verification:** exercise both production Shiny render paths with a realistic scoped SQLite fixture, then run the related grading regression, Class Job Market smoke test, parser/diff checks, and immutable-image staging before production promotion.

- **2026-11-23** — Practice lottery arms. **Decision (Kyle):** in each Intro section 5 students are drawn into a no-practice arm and every other student is assigned exactly two distinct practice jobs at random. The no-practice arm supports secondary level and spillover comparisons; the primary test is unchanged. Wage bidding stays the allocation rule; application tickets are not used for the experiment because ticket choices depend on beliefs about other students' tickets and do not give a wage in points.

- **2026-11-23** — Practice work is paid from the other section's wages. **Decision (Kyle).** Practice-Date Pay has a third rule, now the default: a completed practice job earns that job's average wage on ordinary dates in the other section(s) of the same course (scopes with the same course and no section in common), falling back to those sections' all-job average for a job not run there. A student's own bids cannot move it. With no other-section wages a completed job is shown as unpriced and is not payable. The two same-section rules remain available. This requires the two Intro sections to be run as separate course/section scopes, not pooled.

- **2026-11-23** — Practice dates pay nothing at the time and are paid at the end of the term at the average wage from the rest of the semester. **Decision (Kyle).** **Must remain unchanged:** scoring, audit, commit, token release, the zero-token repair, and pay on every class date that is not flagged. **New behavior:** (1) Settings → Job Market Controls has a per-date **Practice date: no points** checkbox (`weekly_rounds.practice_no_points`, default 0, not copied to new dates). While it is on, database triggers store every assignment wage and score-event token for that date as zero whichever workflow wrote it, and the audit commit pays nothing, including the usual 1 token for a try. It cannot be switched on for a date that has already paid someone; switching it off does not re-price the date. (2) Settings → Tokens has **Practice-Date Pay**: a preview and a confirmed payment that credits each completed practice job at either that job's own average wage or one average across all jobs, taken from ordinary dates in the same course/section, with 1 token for a try. A job with no later wage uses the all-job average. Each piece of work is paid at most once (`practice_pay_job` / `practice_pay_event` ledger rows keyed by assignment or event id) and counts as earned participation tokens. **Verification cases:** existing and new assignments, re-priced assignments, imported or live score events, volunteer and cold-call contributions all store zero on a practice date; commit writes no ledger rows; the repair button pays nothing; an ordinary date pays in full; a paid date cannot be flagged; both pay rules give the expected amounts; a repeat click or a rule switch pays nothing more.

- **2026-11-23** — Tentatively no bid ceiling, and baseline bids need no new code. **Decisions (Kyle):** open to no ceiling; baseline bids are taken on the existing form. **How:** practice dates are set to wage-bidding mode so the Job Market form accepts bids, the lowest-bid draw is not run on those dates, and practice jobs are assigned from the registered lottery schedule (for example through the bulk job import). Random mode itself still forces bidding closed. Very high bids are handled by a registered trimming rule in the analysis instead of a form limit.

- **2026-11-23** — Experiment-related app changes take effect in spring, not in the current term. **Decision (Kyle):** nothing built for the experiment may change the fall class. **Consequence:** the no-anchor bid form, added earlier the same day as an unconditional change, is now a per-course/section switch, `bid_no_anchor`, off by default (Settings → Jobs → Volunteer Clearing Wage block). With it off the bid boxes are pre-filled with the posted wage and the fallback volunteer wage is shown, exactly as before. Every experiment feature is now opt-in or history-preserving: spending-option switches default on, Pass Insurance stays on where a market exists, and the volunteer pay limit defaults off. **Also decided:** baseline bids will be collected, on the same bid form, alongside a baseline survey; the bid ceiling will be a fraction of the full-credit threshold, fraction not yet fixed (T/4 proposed, checked against pilot bids).

- **2026-11-23** — No wage anchor on bids, and one paid voluntary contribution per student per class. **Decisions (Kyle):** students must not see an instructor wage before bidding; the first two weeks pay no points for the same reason; each student is paid for one voluntary contribution per class and later ones are free; a bid ceiling is undecided. **Must remain unchanged:** saved bids, carry-forward, bid locks, the wage draw, volunteer and cold-call wage rules, live scoring and audit, and unlimited paid volunteering in any course/section that does not switch the limit on. **New behavior:** (1) Job Market bid boxes are empty until the student saves their own bid (previously pre-filled with the post's default wage, so pressing Save recorded the default as a bid); (2) "Volunteer Wages For This Class" shows "Set by bids" instead of the fallback wage until a market wage exists; (3) Settings → Jobs → Volunteer Clearing Wage has a per-course/section switch, `volunteer_paid_cap`, off by default, under which a student's second and later voluntary contributions on a class date are recorded with their outcome at zero tokens, in both live logging and the offline import. **Verification cases:** empty boxes and no fallback wage shown before any bid; an untouched form saves no bids; a saved bid is shown back; switch off pays every contribution; switch on pays the first paid contribution only, a miss does not use it up, a new class date pays again, and switching off restores the old rule.

- **2026-11-23** — Every student spending option has its own on/off switch. **Decision (Kyle):** an option that is off must not appear on the student Spend menu. **Must remain unchanged:** the master spending switch; checkout, refunds, approvals, and history for extensions, grade reweights, question funding, and Pass Insurance when their switch is on; extensions, reweights, and question funding stay on by default. **New behavior:** Settings → Spending Options → Overview & availability lists Pass Insurance, Assignment Extension, Grade Reweight, and Candidate Question Fund as separate switches saved per course/section. Off hides the card, rejects opening the form and submitting a purchase server-side, and hides the Today question-fund progress for that option. Purchases already made keep their effect. This replaces the Pass Insurance checkbox added earlier the same day inside the Pass Insurance panel; the stored key and the off-by-default rule for insurance are unchanged. **Verification cases:** all four cards show by default once insurance is on; switching one off hides only that card, leaves the other three, blocks open and submit with no ledger write, and switches back on; all off shows an empty-menu notice.

- **2026-11-23** — Pass Insurance becomes an optional, per-course/section feature and is off for the class-job experiment. **Decision (Kyle):** drop Pass Insurance from the experiment but keep it available behind a switch; participation is 15% of the Intro grade; the study is IRB-exempt with about 25 students in each of two Intro sections meeting twice a week. **Must remain unchanged:** purchases, claims on Pass & Redraw and Recession — Fire & Redraw, settlement, dividends, repricing, and all historical insurance records in any course/section that already has an insurance market. **New behavior:** Settings → Spending Options → Pass Insurance has an **Offer Pass Insurance in this course / section** switch stored as `pass_insurance_enabled::<scope>`. With no saved choice it is on only where an insurance market already exists, so new courses start off and the deployment does not change a class mid-sequence. Off hides the student Spend card and blocks opening sales and buying; it never blocks claims, closing, or settlement, so sold coverage is not stranded. **Verification cases:** fresh scope cannot open sales and students see no card; switching on restores the full existing workflow; switching off with a policy outstanding blocks a new purchase and a contract rewrite, still pays the insured pass, and still settles; the setting does not leak to another section.

- **2026-11-23** — The spring class-job study is a randomized experiment, not a descriptive market study. **Decision (Kyle):** the confirmatory question is whether randomly assigned job practice in the no-stakes training weeks changes a student's later minimum-wage bid for that same job; the descriptive market paper will be written from the fall pilot instead. **Consequences:** `CLASS_JOB_PREREGISTRATION_DRAFT.md` now has one primary hypothesis (assigned practice and the first sealed bid, student-by-job model with student fixed effects and randomization inference), a required baseline survey, a seeded and hashed exposure schedule, and an initial bid sheet at market opening as the primary outcome. The earlier market hypotheses are retained as descriptive analyses. No app code or course policy changed.

- **2026-11-11** — Calculate automatic participation grades from positive earning ledger entries in Student Grades and Account, even before any uploaded grades. Use the configured category target and weight. With a target of 25 gross tokens and a 15% weight, verify that 10 tokens earn 6 percentage points, that later earnings update the grade, and that spending and non-earning credits do not change it. Preserve manual grades, grade adjustments, and roster scope.

- **2026-11-11** — Repair gradebook item editing, approved grade reweights, and policy-project dates. **Scope:** make gradebook item name/weight controls deliver a durable non-submit event; apply approved category and assignment reweight requests to each student’s displayed grade calculation; add scoped instructor controls for the progress-report and final-brief dates with ECON 342 defaults matching `PubEcon/course-data/fall2026.yml` (November 23 and December 15, 2026). Live synchronization with a course page/GitHub repository is future integration work, not part of this repair. **Invariants:** pending and rejected requests do not affect grades; pricing, cumulative caps, token debits/refunds, reveal gates, exam drops, stored raw grades, rubric scores, team presentation dates, and course/section isolation remain unchanged. **Acceptance:** an instructor renames/reweights a policy-project item, the saved values persist, and saving one subitem leaves the open category and sibling inputs in place; approving a category or individual-assignment request immediately changes that student’s effective weights and grade while another student’s grade is unchanged; an instructor can save scoped policy dates and students/admins see the same milestones, including the November 23 progress report before the Zoom meeting. **Dependency check:** preserve `gradebook_categories`, `gradebook_item_names`, `grade_reweight_requests`, `compute_student_grade()`, assessment reveal exclusions, policy team assignments, and the existing rubric workflow. **Verification:** `Rscript --vanilla tests/critical-grade-reweighting.R`, parser/diff checks, Class Job Market smoke tests, and the full Docker build; manually verify instructor Grades & Gradebook/Policy Rubrics and student Account/Assignments in the staged immutable image before production promotion.

- **2026-11-10** — Add a recession firing action to the existing Class Job Market cold-call draw. **Scope:** an instructor may fire the currently drawn student from either Live Tracker or the slide panel; the action records a zero-token recession firing, pays that student's existing one-time Pass Insurance benefit when eligible, and redraws. Creating another insurance product, changing premiums/benefits, or removing the existing pass/answer/board/absence actions is out of scope. **Invariants:** only an authorized, non-impersonating instructor can record the firing; the selected course/section and class date remain authoritative; uninsured firings pay zero; a policy pays at most once across passes and recession firings; insurance cashflows remain non-earning; existing cold-call and settlement workflows remain unchanged. **Acceptance:** after drawing a student, the instructor selects **Recession — Fire & Redraw**; an insured student receives one benefit and a persisted firing event, an uninsured student receives no benefit, the fired student is excluded from the immediate redraw, and repeated insured events cannot duplicate the claim. **Dependency check:** preserve the existing `cold_call_draw`, `cold_call_last`, `issue_insurance_claim`, Pass Insurance tables, and both instructor control surfaces. **Verification:** extend `tests/critical-insurance-market.R` through the production Shiny observer, run that focused regression, the Class Job Market smoke test, parser checks, and the Docker publication build; manually verify both instructor controls in an immutable staged image before production promotion.

- **2026-11-09** — Limit Pass Insurance checkout to the next scheduled class in the student’s course and section market. Include today until settlement, allow purchases during class while sales are open, and keep purchase eligibility independent of the instructor’s selected lecture. Keep one purchase per student per class and reject attempts to buy a farther-out or stale offer before debiting tokens. Verify the current class, an intervening class without an offer, and the next offer after settlement.

- **2026-11-09** — Limit Pass Insurance to the class period associated with the purchased offer, including existing purchases. Keep open and closed sales eligible for redemption in the original period, end coverage at settlement, and preserve prior purchase, payout, and dividend history. New settlements distribute any positive profit after paid claims. Verify same-period redemption, rejected redemption in a different period and after settlement, and atomic payout rollback through Shiny and SQLite.

- **2026-11-09** — Carry unused Pass Insurance across class dates in the same market. Keep existing sales and purchase limits, scoped balances, the purchased benefit, and the live pass and redraw workflow. A saved pass survives closing or settling its offer and pays at most once, from the oldest unused purchase. Reserve full outstanding payouts before distributing dividends. Verify a purchase, settlement, date switch with no new offer, first redemption, repeat pass, and a failed payout through the real Shiny observers and SQLite.

- **2026-11-09** — Repair Pass Insurance checkout in Class Job Market. Preserve scoped eligibility, existing coverage, one policy per student and class date, and non-earning premiums. Allow purchases during class until the instructor closes sales or settles the market. The first insured live pass can pay while sales are still open, including for legacy offers with stored deadlines. A purchase and its debit must be saved together, with a retry available after a database failure. Verify through the real Spend panel and Buy policy observer against SQLite, including a rejected debit, repeat purchase, claims, and settlement.
- **2026-11-09** — Put Risk & Insurance student-view controls inside the instructor-only **Settings** tab. **Scope:** relocate the existing scoped impersonation selector and stop action; round mechanics, results, authentication, and persistence are out of scope. **Invariants:** only authorized instructors can impersonate; the target must remain an active student in the selected course/section; impersonation never changes authentication or stored game state; Play continues to show the selected student's experience; Results remains anonymous; and round lifecycle controls remain unavailable while impersonating. **Acceptance:** an instructor opens Settings, starts a student view, sees that student's Play surface, returns to Settings, and stops the student view; a student never sees Settings or the controls. **Dependency check:** preserve the existing `risk_impersonate_*`, `player_user`, `player_name`, and `impersonating` boundaries and update both Settings-tab visibility and the former title-card consumer. **Verification:** extend `tests/risk-insurance-game.R` to render Settings before, during, and after impersonation; run the focused test and parser check, with Docker build and manual browser smoke required before deployment.
- **2026-11-09** — Cloudflare assignment timing is authoritative for mapped extension products. Scope: an instructor-controlled refresh reads the existing authenticated Worker assignment list and updates only the local deadline display/approval metadata for mapped products. Invariants: no app startup request depends on Cloudflare availability; purchases, mappings, active flags, and Worker schedules are never changed by this refresh; submission products use Worker `dueAt`, while corrections products use `gradingDueAt`. Verification: pure PS4/PS5 mapping fixture, parser, existing extension checkout/product/refund tests, smoke, and Docker publication build.
- **2026-11-09** — Problem-set extension checkout is one atomic local transaction: the token debit and `extension_purchases` row both commit or both roll back. Scope: extension purchases only. Invariants: a failed local save never sends a Worker sync and never leaves a student charged without a refundable purchase record; original-submission and corrections products remain separate. Corrections products target `self_grading`, which extends only the corrections deadline; original problem-set products target `submission`. Verification: a focused SQLite fixture exercises a PS4 save plus an intentionally rejected insert/rollback, alongside parser, extension-product/refund, smoke, and container-build checks.
- **2026-11-09** — Extension refunds use an explicit claim → remote revoke when needed → ledger credit → finalize state machine. **Scope:** student pre-deadline refunds, instructor approval of requested refunds, retry after a failed revoke, and recovery of the prior build’s already-credited `processing` rows. **Invariants:** a remote entitlement is revoked before a synced purchase is refunded; ledger credit is never duplicated; an uncredited in-flight processing row is never auto-refunded. **Acceptance:** an instructor can approve a student’s requested refund, a direct student refund ends as refunded rather than processing, a failed revoke is retryable, and only a processing row with a matching immutable `extension_refund` ledger entry is recovered at startup. **Verification:** scratch-SQLite transition fixture, parser, Class Job Market smoke, Docker publication gate.

- **2026-11-09** — Assignment extensions are one Worker target per product. **Scope:** startup now supplies separate submission and self-grading/corrections products for PS4–PS6, preserving any existing assignment record and its dates. **Invariants:** no existing product, deadline, Worker mapping, purchase, or approval state is overwritten; a student sees only active products; a correction extension is sent as `self_grading`, never as a submission extension. **Acceptance:** PS4 and PS5 each expose both purchase types with their verified Worker IDs; PS4’s corrections product inherits its existing solutions date; rerunning startup does not duplicate rows; PS6 is visible to administrators but inactive until its Worker route exists, so students cannot buy an extension that would fail. **Verification:** scratch-SQLite migration fixture, parser, Class Job Market smoke test, and Docker publication gate.

- **2026-11-07** — Declutter the student **Account** tab into obvious native accordion sections and make assignment reminders reflect assignment-portal completion rather than waiting for a grade import. **Scope:** an open **Needs your attention** section plus separate **Jobs**, **Tokens**, **Grades & feedback**, and **Profile** sections; problem-set reminders become vertical task cards and refresh from the existing private Worker review API when Account opens. A verified PDF advances the reminder to self-grading; a final submitted self-grade removes it. **Out of scope:** assignment deadlines/policies, assignment-portal submission behavior, grade calculations/reveal gates, job state, token balances, profile persistence, and the five top-level tabs. **Invariants:** all existing Account outputs and actions remain available exactly once; Worker credentials stay server-only; course/section and impersonation behavior remain unchanged; unresolved jobs and unrevealed grades remain visible; a Worker outage falls back to the current grade-record test and never hides pending work. **Acceptance:** a student can identify each Account area from a clickable summary; a never-submitted problem set shows the problem-set deadline, a PDF-only submission shows the self-grading step, a final Worker submission disappears immediately after Account status refresh, and a matching recorded grade still suppresses the reminder when Worker status is unavailable. **Dependency check:** preserve the existing output IDs and save-name handler, update every consumer of the pending-problem-set query, and reuse `assignment_review_assignments()` plus `assignment_review_gradebook_export()` without exposing their payloads. **Verification:** pure status-filter cases, a realistic SQLite/student Account workflow with mocked Worker responses, existing gradebook/navigation/Class Job Market smoke tests, full Docker build, and an immutable-image student staging smoke before production promotion.

- **2026-11-06** — Replace the legacy in-memory Clubs & Insurance prototype at `/club-insurance-game/` with a persistent **Risk & Insurance** activity using Class Job Market identity, environments, and participation-token balances. **Scope:** instructor-configured rounds with either a proportional balance loss or fixed token loss, a posted full-insurance premium, a student maximum-premium choice that determines purchase, independent loss draws, optional real-token settlement, and revealed aggregate analytics by starting-endowment band. **Out of scope:** Pass Insurance pricing and claims, job bids/wages, grades, Bonus Pot, private health-risk types, and automatic activation of any class environment. **Invariants:** admins are not players unless impersonating; course/section data remain isolated; choices are replaceable only while open; settlement and every ledger write are idempotent; names and individual WTP/parameters stay instructor-only; public results use aggregates; token losses and premiums never count as earnings. **Acceptance:** the instructor can run one percent-loss and one fixed-loss round; a student sees their snapshotted balance, loss, expected loss, premium, and resulting purchase before submitting; settlement applies the configured stakes once; revealed results report purchase rates by endowment range, an asset-ignoring risk-premium rank, and implied CARA/CRRA parameters with undefined cases labeled rather than fabricated. **Dependency check:** preserve the existing route and catalog ID, update the shared-login return allowlist and active-slot embed, and replace every consumer of the retired in-memory state. **Verification:** pure risk-math tests, seeded SQLite round/choice/settlement regression, route/navigation contract, parser and startup checks, full Docker build, isolated instructor/student staging smoke, and rendered social-insurance slides before production promotion.

- **2026-11-06** — Student-entered token contributions use 0.01-token precision. **Scope:** Candidate Question Fund contributions in Class Job Market and Shared Pot/Club Choice contributions in Bonus Pot. **Out of scope:** wages and bids, grade points, instructor-defined prices/caps, insurance pricing, and the existing 0.5-token payout rounding. **Invariants:** balances remain private where already private; contributions retain the same scope, persistence, replacement, close, debit, and payout behavior; neither app creates a new token ledger. **Acceptance:** a student with 0.37 tokens can type and spend 0.37, the saved contribution is 0.37, and the displayed balance/contribution preserves that precision without changing fixed-price products. **Dependency check:** all consumers of the Flex and Bonus Pot contribution inputs were updated, including reset and saved-state messaging; payout rounding remains separate. **Verification:** focused precision contract, parser checks, relevant Bonus Pot regressions, Class Job Market smoke tests, Docker image build, then a staged student smoke before production promotion.

- **2026-11-06** — Add Pass Insurance as a dated purchase inside the existing Class Job Market. **Scope:** one pooled contract per course/section scope and selected class-date round, advance student purchase, one benefit on an insured live pass, experience-based pooled repricing, and equal distribution of positive realized profit. A separate existing poll may be used for the later adverse-selection vote. **Out of scope:** altering bids, job draws, cold-call clearing wages, ordinary answer/board awards, absences, the option to pass, or building a new game/app. **Invariants:** all existing instructor and student job-market paths remain available; course/section isolation is preserved; premium, claim, and dividend cashflows change spendable balances but not gross participation earnings; duplicate purchases, claims, settlements, and dividends are idempotent. **Acceptance:** an instructor opens sales for a selected date; a student buys once before the deadline; an uninsured pass pays zero; an insured pass records the zero-token pass, pays once, and redraws; settlement freezes the audit, returns positive profit equally to all active scoped students, and suggests the next premium as cumulative claims cost per policy rounded to the configured increment. **Dependency check:** the feature reuses the existing token ledger, active round, scoped roster, Spend tab, Live Tracker, slide cold-call panel, and spending enablement; none is renamed or removed. **Verification:** focused helper and SQLite workflow tests, startup schema assertions, parser check, existing Class Job Market smoke, Live Score Audit, assignment-wage, and game-navigation tests, then immutable-image staging and manual instructor/student smoke before production promotion.


- **2026-11-04** — Grade-reweight caps are cumulative per student: pending and approved requests share one percentage-point allowance across category-level and individual-assignment reallocations; rejected requests do not consume it. Class-job assignment visibility is independently controlled by its stored class date, section, and start/end timing; selecting **All assignments** is the only action that reveals both groups.

- **2026-11-03** — Add Club Choice as a Bonus Pot round structure, not a new app. It preserves `shared_pot` as the default and snapshots Club Choice multipliers, membership cost, minimum contribution, and exit rule at close. Commitment membership cost is included in that club's pooled contribution. Student balances stay private; revealed results are aggregate by club. Scope excludes Price War and does not alter existing shared-pot payout semantics.

- **2026-11-03** — Price War is a clean-slate standalone game. Its rounds, submissions, and payout idempotency are stored only in `price_war_rounds`, `price_war_submissions`, and `price_war_payouts`, each keyed by course, section, and round. Bonus Pot remains on its existing persistence model and is out of scope for this change. Class Job Market retains only scoped activation and links to Price War's dedicated setup. Acceptance: a Price War setup or payout cannot overwrite Bonus Pot settings; two course/section pairs may retain separate rounds with the same round number; students directly visiting Price War only submit to the active scoped round.

- **2026-11-03** — Finish the coordination-game split with two player routes: `/bonus-pot/` is exclusively the contribution public-good game and `/price-war/` is exclusively the High/Low-price Prisoner's-Dilemma variant. Scope: game catalog, direct routes, shared-login return allowlists, active-slot embeds, standalone player-mode guards, and regression coverage. Invariants: both games retain the shared Class Job Market database/session and scoped active-game state; activating a game still controls the shared live round; inactive `either` cards remain safely openable and never accept a mismatched live-game submission. Acceptance: a student can open either game from Games & Demos without activation; an activated Bonus Pot or Price War appears in Active Now and its own route; Google/password/shared-cookie login returns to the chosen game. Verification: parser checks plus focused navigation and existing Bonus Pot payout/unification fixtures.

- **2026-11-03** — Rename the deployed Bonus Pot route from `/coordination-games/` to `/bonus-pot/` before extracting Price War as its own application. Scope: route, OAuth/login return allowlists, Class Job Market embedding, demo links, Docker parse gates, tests, and active lecture/QR links. The legacy `/coordination-games/` route remains a redirect only, so existing QR codes and bookmarks reach Bonus Pot; it owns no authentication or game state. Invariants: Bonus Pot continues to use the shared Class Job Market session and records; all maintained links use `/bonus-pot/`; neither persistent data nor the separate-game data-model migration changes in this step. Acceptance: a direct `/bonus-pot/` visit, a Class Job Market iframe, and OAuth return all land on Bonus Pot; a direct legacy-route visit redirects there. Verification: focused Bonus Pot/return-path checks, R parser checks, and a rendered Public Economics deck.

- **2026-11-02** — Bonus Pot now has an explicit third denominator mode, **submits at least**. It saves a nonnegative token threshold and divides the multiplied pot only among submitters at or above that threshold. Scope: this changes Bonus Pot denominator selection only; Price War, contribution debiting, section scoping, and token-ledger idempotence are out of scope. Invariants: enrolled-section mode still pays every active non-admin, non-demo student in the selected section; contributor mode still pays every submitter; the threshold is ignored unless its third mode is selected. Acceptance: an instructor selects the third option and threshold, a student can still submit below it, and only qualifying submitters receive the share on payout. Dependency check: both Class Job Market and standalone Coordination Games controls, student messaging, schema migration, and payout paths use the same persisted mode. Verification: `Rscript --vanilla tests/bonus-pot-public-good.R`, the two focused critical Bonus Pot fixtures, parser checks, and `Rscript --vanilla tests/smoke-class-job-market.R` pass. Staging completed with published image `1ff91feb0f5ded8353ec388bfdb20dd39f96b15a`: HTTP health, published-image payout regression, and SQLite schema migration passed. Production promotion is blocked only by Reclaim SSH public-key access.

- **2026-11-02** — Standalone Coordination Games authorizes instructor configuration against the explicit course/section pair selected in its admin form, not against hidden prior session state. Scope: this repairs selection and authorization UX only; it does not broaden role grants or alter game/payout persistence. Invariants: super-admins retain access to all active non-demo course/section environments; scoped admins see only their assigned environments; an unauthorized pair is still rejected. Acceptance: an authorized admin can choose any managed course, sees only that course’s managed sections, saves a permitted pair, and the saved pair becomes the active session environment. Verification: the focused Bonus Pot regression includes the selector/handler contract; `Rscript --vanilla tests/bonus-pot-public-good.R`, `Rscript --vanilla tests/admin-roles.R`, and an R parser check pass. Published image `2192943bdf0760dce7a9dc8d090e392c65600f65` was staged healthy with HTTP 200, in-container parse, a seeded database, and the focused regression passing.
- **2026-10-26** — Adopt a non-regression protocol for Class Job Market changes: identify preserved and new behavior before coding; add a workflow-level regression fixture for every production bug; test historical dates and selected course/section scope where relevant; stage the immutable image; and report the exact verification evidence before calling a change resolved. Pending assignments and pending Live Score Audit events must remain visible and actionable until committed, returned, or deleted.

- **2026-10-27** — Administrator status means management access, not automatic student-game eligibility. Across Class Job Market, default student rosters, class-size denominators, draws, and collective-action games exclude `is_admin=1`; a future instructor control may explicitly include administrators for the rare intentional case.

- **2026-10-27** — Replace the global boolean-admin assumption with auditable role assignments: `super_admin` may manage every course, `course_admin` may manage all sections of one course, and `section_admin` may manage explicitly assigned sections. The legacy `is_admin` field remains synchronized as a compatibility flag, while new authorization derives from `admin_assignments`. Existing admins and `ADMIN_EMAILS` bootstrap identities become `super_admin`s; roster imports may only grant roles when performed by a super-admin and never overwrite an existing super-admin account.


- **2026-10-26** — Use each Flex Question’s existing Exam tag as a persistent batch control. Instructors may activate/deactivate one question or every question under an exam tag; inactive questions stay visible for administration and retain their funding history, but are excluded from the active student funding sequence.

- **2026-10-25** — Use Class Job Market as the universal authentication gateway for protected course apps. A protected app validates the existing shared `arcade_token`; otherwise it sends the browser to Class Job Market with an allowlisted local return path. The OAuth relay retains that path through Google sign-in, and password/cookie sign-in in Class Job Market returns to it as well. New protected games join this pipeline by adding an explicit return-path allowlist entry rather than creating an app-specific login.

- **2026-10-25** — Keep local staging independent of the deployment `.env`: the staging overlay treats that file as optional and uses its own mounted SQLite data. Production compose continues to require the deployment environment file, so a workbench test cannot silently become a production configuration.

- **2026-10-23** — Treat Class Job Market as the single authentication authority for Review Quiz. Review Quiz validates the existing shared `arcade_token` session when available; if deployment routing prevents that cookie from arriving, its fallback checks the same shared Class Job Market account rather than trapping students in a redirect loop. Review Quiz does not issue or maintain a second persistent session.

- **2026-10-23** — Make Review Quiz token awards an explicit instructor release for each quiz session: the instructor chooses the earned-tokens-per-correct rate, previews every student award, and commits it once to the shared ledger as an `earning=1` event. This preserves the distinction between gross grade-relevant token earnings and later spending or policy charges.

- **2026-10-16** — Treat an unrevealed assessment as absent from the student-facing grade calculation, rather than suppressing the whole Gradebook. The student continues to see a coherent current grade based on revealed work; revealing the assessment adds its linked item and recalculates that visible grade.

- **2026-10-16** — Let instructors repair or change an assessment’s linked gradebook item after import. This association is display metadata only: it tells the student-facing reveal gate which weighted grade effect to withhold, without reuploading data or rewriting score rows.

- **2026-10-16** — Assessment-display choices remain editable after import. Instructors can switch a scoped assessment between immediate display and explicit student reveal without reuploading or rewriting grades; turning the gate on clears past acknowledgements so it takes effect uniformly.

- **2026-10-16** — Make assessment-grade disclosure an import-level instructor choice. When enabled, students must explicitly reveal the assessment; its score/details and any linked weighted-gradebook impact remain hidden until then. Persist that reveal per student and import so it is a one-time acknowledgement rather than a per-session hurdle.

- **2026-10-16** — Require an explicit assessment-summary target for weighted-gradebook write-back: match the assessment name, choose an existing item, skip gradebook write-back, or deliberately add a new item to a selected manual category. This prevents an uploaded assessment label from silently overwriting a weighted course-grade component while keeping the intended Midterm workflow one step.

- **2026-10-16** — Treat a mapped `overall_exam_note` as a per-student text field, distinct from the assessment-wide and cap-adjustment notes. It appears in the student’s assessment overview and is not coerced to a score or buried in the numeric subpart table.

- **2026-10-16** — Store uploaded exam/assessment summaries separately from the weighted course-grade rows. A summary import is scoped to the active class and selected sections, maps a stable student identifier plus instructor-chosen columns, and retains the source labels so students can see a concise final-grade overview and opt into subpart detail. Assessment-wide notes and cap-adjustment notes are entered outside the spreadsheet and persist with the import.

- **2026-10-14** — Treat slide-embedded class-job controls as a top-level OAuth entry point. Google OAuth cannot run inside the Reveal iframe; preserve only the validated class-job-market return path and optional `view=cold-call-slide` state through the login callback.

- **2026-10-07** — Grade policy-project criteria with five editable point anchors
  rather than wide score bands: Excellent = full credit, Proficient = 85%,
  Developing = 70%, Incomplete = 50%, and Missing = 0. Zero is a separate
  missing-work state, not part of the Incomplete band.
- **2026-10-07** — Keep one private draft and one released snapshot per
  course/team/component. Saving a draft does not change student-visible
  feedback; releasing publishes the shared rubric to all team members and may
  write its score to an existing gradebook item.

- **2026-10-05** - Represent the ECON 342 midterm bank as twelve candidates in three four-question pools. Pool A contributes 3 questions (75% each), Pool B contributes 2 (50% each), and Pool C contributes 1 (25% each); every pool spans the same four topic strands.

- **2026-10-02** - Treat one course plus one explicitly selected section set as the operational scope. One section is the default; choosing several intentionally pools their roster, job-market round and controls, tracker eligibility, and Flex funding, while choosing all sections must be explicit. Question-bank text may be course-wide, but prices, contributions, and unlocks are scope-specific.

- **2026-10-02** — Make exam-candidate questions a class-wide provision-point
  public good, separate from the exam bonus pot. Students contribute any whole
  number of tokens to the next locked question; reaching its threshold reveals
  it to everyone. Thresholds may be entered as an explicit list or as a formula
  using zero-indexed public-question count q and active class size N; the active
  threshold is snapshotted when its first contribution arrives.

- **2026-10-01** — Keep the class-job-market app authoritative for extension
  purchases and the Cloudflare assignment service authoritative for assignment
  timing. Sync purchases server-to-server with the existing admin bearer token,
  persistent student ids, and purchase ids for idempotency. A submission
  extension shifts the due date, solution release, and self-grading close;
  a corrections extension shifts only the self-grading close.

- **2026-09-29** — Make regular-job multiplicity and wage-auction pricing
  lecture-level controls. When multiple jobs are disabled, posts clear in the
  editable clearing order and each winner leaves the remaining regular-job
  pool; cold calls stay independently eligible. Wage bidding can use either
  pay-as-bid or a uniform reverse-second-price rule: the lowest bidders win and
  receive the next losing bid, falling back to the posted wage when every bid
  wins.

- **2026-09-29** — Allow a student to hold multiple distinct class jobs in one
  lecture. Jobs clear independently in an instructor-controlled order; the same
  student/job pair remains unique. The default order is Last class recap,
  Materials summary, Note taker, Critic/skeptic, Policy/example scout, then
  instructor-added jobs.

- **2026-09-29** — Treat cold calls as repeatable participation events, not
  exclusive class-job assignments. Students remain eligible for cold calls even
  when they hold a materials summary or another regular job; only absences and
  duplicate selection within the same cold-call batch constrain eligibility.

- **2026-09-29** — Store an explicit active lecture ID instead of treating
  the newest database row as current. Switching lectures preserves posts,
  assignments, bids, and history; all live operational views follow the selected
  lecture, while creating a new lecture makes it active automatically.


- **2026-10-02** — Treat every revealed, unfinished, non-volunteer assignment whose indexed class date is before today as overdue. Today shows the full reveal-aware backlog in **Last Class Jobs Still Pending**, sorted by and labeled with its original class date; it is no longer limited to one preceding session.

- **2026-09-28** — Store wage bids per individual active job post, including
  regular class roles, volunteer jobs, and cold-call jobs. Retain old
  category-level bids only as a read-compatible migration fallback; draws and
  clearing wages use post-specific bids whenever they exist.

- **2026-09-28** — Reconcile every job-market column required by the current
  sandbox before seeding fake jobs. Copying `CREATE TABLE IF NOT EXISTS` from
  production is insufficient for older demo tables and must not be treated as
  a schema migration.

- **2026-09-28** — Seed the demo database once with a synthetic DEMO 101 point-
  bidding round instead of repeatedly mirroring the live job catalog. Later
  demo sessions preserve rehearsal bids and edits; resetting the disposable
  demo database recreates the fake market.

- **2026-09-28** — Give each round three explicit bidding states: **Open now**,
  **Open on schedule**, and **Closed**. Open now is an instructor override and
  must bypass both stored hours and the recurring class-time lock. Scheduled
  mode enforces both; auto-created next rounds begin closed.

- **2026-09-28** — Keep one global class announcement in App Settings and show
  it near the top of Today for every signed-in student. Saving a blank message
  hides the card; open sessions poll for changes so no restart is required.

- **2026-09-25** — Point/ticket bids are accepted only for the active point-bidding
  round and open bid window, must be non-negative whole numbers within budget,
  and apply only to categories with a non-during drawable post. Allocation reads
  bids only from the instructor's selected course/section roster.

- **2026-09-24** — Route server-funded Demo Kit generations to GPT-6 Luna
  and user-funded OpenAI generations and exports to GPT-6 Sol. Use the
  Responses API for direct OpenAI traffic, retain Chat Completions for
  OpenRouter, and keep GPT-6 Astra configurable as an escalation model.

- **2026-09-24** — Treat each student-assignment grade as current state, not
  attempt history. Reimports and manual corrections overwrite the prior value;
  legacy duplicates collapse to the newest record.

- **2026-09-23** — Grade-upload templates use the same long-form schema as
  the importer: one row per student and assignment, keyed by persistent
  `user_id`. Display names and sections are reference-only; grading may use
  either `score` plus `max_score` or a 0–100 `grade_pct`.

- **2026-09-23** — Keep the Live Tracker's chosen class and section stable
  across polling re-renders. Reveal/Hide always targets the selected timing
  group; when no section is active, Reveal opens a non-demo section picker and
  applies the reveal immediately.

- **2026-09-23** — Put student job status first on Account, keep grade details
  below the account/profile content, and reserve Today for start/end jobs.
  During-class cold calls remain in their dedicated live workflow.

- **2026-09-23** — Preserve assigned jobs as student-visible history across
  later class draws. Derive display state from committed and pending outcomes:
  unscored is Outstanding, complete is Completed, tried is Tried, missed is Not
  completed, and absent redraws remain explicit rather than disappearing.

- **2026-09-21** — Never split short control labels character by character.
  Wrap buttons only between words, keep native file-picker buttons on one line,
  and allocate grid width according to the control rather than leaving unused
  columns. Compact repeated scoring actions may use keyed single-letter labels.


- **2026-09-21** — Allow class-job-market browser clients to reconnect to a new
  Shiny session after a network interruption or mobile background suspension.
  Authentication already survives through the persistent session cookie, and
  live scores are database-backed, so automatic reconnection is safer and less
  disruptive than requiring an instructor to reload during class.

- **2026-09-21** — Let enlarged controls reflow instead of shrinking their text.
  Widen the desktop class-job-market canvas to 1100px, minimize phone edge
  gutters, wrap button groups and modal actions, and stack dense launch cards
  on phones. Use shorter labels where the surrounding panel already supplies
  the context, while retaining explanatory tooltips for ambiguous controls.

- **2026-09-21** — Use a 110% readable default and persistent 90–140% text
  control for the class-job-market app. Keep primary controls at least 44px
  tall, increase phone targets to 48px where space permits, and expose the text
  control on mobile instead of hiding it. Projector-specific layouts remain
  separately sized.

- **2026-09-21** — Price assignment extensions with one instructor-configured
  convex power curve instead of discrete duration products. Students choose
  hours directly within configured limits; the recorded purchase retains the
  exact hours and charged token cost. Treat extension targets as editable
  assignments with CSV upsert support.

- **2026-09-21** — Treat sandbox credentials as canonical disposable test
  state. Reapply demo usernames, password hashes, roles, sections, and active
  flags on every sandbox bootstrap instead of preserving stale user rows.
  Reconcile older sandbox user schemas before credential reset so live-only
  columns cannot make authentication fail as an apparent bad password.

- **2026-09-21** — Treat Today as an unfinished-work view. An assignment rolls
  off as soon as an outcome enters Audit, and manual Add Back records are
  hidden from Today by default unless explicitly marked visible for their
  scheduled date.

- **2026-09-17** — Provide contextual, collapsible tutorial notes rather than
  a blocking guided tour. A single header switch controls all help notes and
  remembers the browser's preference locally.

- **2026-09-14** — Draw cold calls uniformly with replacement from the active
  course/section roster. Track absence per round and exclude marked-absent
  students immediately; prior call counts do not change draw eligibility.

- **2026-09-14** — Store concise instructions on individual job posts and
  templates, copy template instructions into each new round, and expose them
  through collapsed details so job lists remain compact.

- **2026-09-14** — Use one section-scoped reveal toggle with Start, End, and
  All scopes. The timing rows are authoritative; retire the legacy global
  override that could reveal assignments outside the selected group.

- **2026-09-14** — Treat assignment timing as a reveal/workflow distinction,
  not a lecture-index shift. End-of-class jobs such as note taking belong to
  the lecture that just ended; creating the next lecture remains an explicit
  Round Setup action.

- **2026-09-13** — Use static JavaScript for deterministic browser-only
  visualizers and Cloudflare Durable Objects for anonymous shared classroom
  rooms. Keep Reclaim as the authoritative home for the roster, token ledger,
  longitudinal student records, and Google integrations; do not add
  bidirectional synchronization merely to reduce Shiny memory.

- **2026-09-13** — Audited all 17 apps in
  `CLOUDFLARE_MIGRATION_AUDIT.md` and built `live-wordcloud` as the first
  Worker/Durable Object pilot. The old Shiny route remains available until the
  replacement survives a two-phone classroom test.

- **2026-09-13** — Treat every explicit Submit click as a visible word-cloud
  response. Use a browser/session/click submission key only for idempotence;
  do not silently replace an earlier response from the same browser.

- **2026-09-13** — Refresh only cloud results on the three-second poll timer;
  keep question metadata and the response form stable so active typing is never
  replaced. Put response clearing on the poll page behind password confirmation.

- **2026-09-13** — Separate live-poll participation from projection: stable
  poll URLs show the response form on student phones, while `display=1` iframe
  URLs show only the continuously refreshed word cloud and response count.

- **2026-09-13** — Store live-poll questions as SQLite data and address each
  one through a stable poll URL key. Instructors create, edit, open, close,
  and clear questions in the password-protected app screen; slide sources only
  need the generated embed URL.

- **2026-09-09** — Enforce one assigned job per student per round, but allow
  unlimited cold-call and voluntary score events. Each repeatable event has its
  own audit row, ledger source ID, commit state, and delayed-credit state.

- **2026-09-09** — Treat an assignment wage as live until its audit event is
  committed. Pending displays and Complete outcomes use the job post's current
  effective wage; commit snapshots that wage into `job_assignments` and the
  ledger permanently.

- **2026-09-09** — Use a fixed outcome scale for all jobs: Complete earns the
  job wage, Tried earns exactly 1 token, and Missed earns 0. Do not round a
  fractional wage for Tried.

- **2026-09-09** — Store Live Tracker assignments under `user_id`. Bulk input
  may identify a student by exact display name or user ID for convenience;
  `user_id` wins when both CSV columns are populated, and unmatched or
  ambiguous names must be reported rather than guessed.

- **2026-09-09** — Use one round-trip CSV as the Live Tracker outage
  fallback: download the scoped roster and job reference before class, record
  jobs and optional outcomes offline, then bulk-import it into the normal
  Pending and Audit lifecycle when service returns.

- **2026-09-08** — Store final ECON 342 policy-team assignments in the app's
  SQLite database and update them through an instructor-only CSV import or
  per-student manual editor. Raw preferences and blackout dates remain outside
  the Shiny app.

- **2026-09-08** — Treat Live Tracker rows as an exclusive lifecycle: an
  assignment is pending until an outcome moves it to audit, audit can return it
  to pending, and committing removes it from the live workflow. Start- and
  end-of-class reveal states are independent per section.

- **2026-09-02** — Record slide-panel cold calls as standalone live-score
  events against the existing Cold Call category, with `answer` or `board` as
  the outcome; never create per-round job posts from the cold-call control.

- **2026-08-26** — Job catalog simplified to 4 categories / 11 templates matching the actual class routine. Categories represent contribution types (the bidding level); cold-call vs volunteer is a post-level mechanism flag, so "Cold call: answer" and "Volunteer: answer" share one category and one bid.
- **2026-08-26** — Volunteer pay in wage-bidding rounds is a uniform clearing wage (no per-student pay, no rationing — anyone may volunteer at the going wage). Three switchable rules (lowest bid / k = post slots / k = posted per-class demand) so Kyle can experiment during the semester; students always bid their reservation wage regardless of rule.
- **2026-08-26** — Bid lock is a recurring schedule (lock before class, reopen that evening) layered on top of optional per-round bid open/close dates, matching the Mon/Wed 12pm teaching schedule.
- **2026-08-26** — Some-session jobs (discussion lead, cold calls) are seeded as templates with Auto-copy OFF rather than deleted or always-on; the instructor toggles them per round.

## Work Log

- **2026-12-23** — Verified the Bonus Pot instructor and Student Lite student paths on scratch SQLite. Regressions cover course ownership, closed rounds, reset, threshold payouts, Club Choice, and reveal visibility. Staged nginx and Chromium verified two students per game, with the instructor opening and settling Bonus Pot and Prisoner's Dilemma in Shiny. The student's browser used HTTP throughout. The Course Hub, Bonus Pot and Price War focused suites passed.

- **2026-12-23** — Verified Risk & Insurance choices, retries, course and section isolation, write failure rollback, and the reveal gate in the R regressions. Phone-sized Chromium verified two simultaneous players, a choice saved in Student Lite appearing in Shiny, Airplanes typing and CSV recovery, and Tax Incidence controls. A local 12-student Risk & Insurance run measured 185 MiB and 2.0% of one core for Student Lite, and 208 MiB and 8.4% for standalone Shiny over 20 idle seconds. The 22 image-build suites passed. The staged browser walkthrough used image `shiny-apps-student-lite-games:local` (`630a5763717a`) with matching Student Lite files mounted behind nginx. The instructor used Shiny on desktop and the student played on a phone-sized viewport.

- **2026-12-15** — Added Optimize reweighting to Shiny and Student Lite and a scoped bulk preview in Grades & Gradebook. The grade-reweight and Student Lite regression suites passed. Chromium verified the student preview and submission and applied two in-scope revisions while retaining the pending student request and the other section's weights. Staging image `class-job-market-reweight-optimizer:local` (`dc5bc789167d`).

- **2026-12-14** — Fixed a silent submission block in View as Student and moved review actions out of the raw-grade section. Chromium verified instructor submission, inline validation, a numbered receipt, a separate open review queue updating and approving, and Student Lite submission and rejection feedback. Staging image `class-job-market-reweight-receipts:local` (`6ff6e3ec836d`).

- **2026-12-14** — Added grade-reweight revisions to Shiny Spend, Student Lite, and the instructor's gradebook review queue. Added coverage for replacing a paid midterm-to-final move, returning the weight to the midterm, moving final exam weight to Problem Sets, and keeping one debit through approval, decline, and retry.

- **2026-12-08** — Chromium on isolated image `b373551f5387` showed the active Final and hid a deactivated Midterm with a recorded reveal. The Student Lite HTTP tests cover both the question and price endpoints, and a real SQLite trigger verifies rollback. The exam funding, rich content, Settings, and Class Job Market smoke suites passed. On the same image, Chromium verified dragging, archiving a previously pledged prompt, adding it back, and 12 rows at under 36 pixels each.

- **2026-12-08** — On isolated image `5c590a271c9b`, Chromium displayed 12 compact rows and moved the pledge after a per-row deactivation and a local position edit. The exam funding regression covers exact swaps, held pledges, export positions, reveal receipts, and preserving a public prompt. The rich content, Settings, and Class Job Market smoke suites passed.

- **2026-12-08** — On local staging image `42dfb87cb4ca`, an instructor switched Review Quiz on and off twice while a separate student browser session watched the Active Now card appear and disappear. The activation regression covers both instructor controls, section isolation, and an injected write failure. The game navigation and Class Job Market smoke tests passed.

- **2026-12-08** — Moved the Candidate Question Fund upload actions above pricing, added the version column and filter, and tested append, scoped replacement, zero-match protection, rollback, bulk selection, and restoration with SQLite fixtures. Local staging image `5d070baa9992` archived the old upload through the instructor button, and the student view showed one candidate after activation. The follow-up image `172910ea6b2a` serves archive actions from the same state as the question table. The regression verifies restoration; the browser archive walkthrough remains unverified. Production was not updated.

- **2026-12-07** — Verified the actual Sync selected button and the scheduled importer with an enrolled student absent from the Cloudflare export. The regression covers the deadline, an approved extension, later clearing an automatic zero, an existing grade, and course scope. The worker grade sync, gradebook UX, per-course gradebook, and enrollment suites passed.

- **2026-12-07** — The grade sync regression covers automatic missing-PDF zeros, repeated syncs, existing and excused grades, exclusions, a late verified PDF under the 50/50 policy, and clearing the zero under final-score policy. The manual and scheduled sync use the same SQLite write rules.

- **2026-12-07 (Codex)** — The production Shiny log identified a separate post-draw error in the job-offer picker. Format each drawn wage individually and exercise the picker with two wage snapshots after a single-job draw.

- **2026-12-07 (Codex)** — Reproduced a single-job draw that saved successfully before the Live Tracker crashed on a legacy date. Added a safe date display and a regression through the actual button. On staging image `80b3535f71a7`, the browser displayed the new assignment and the existing job after the draw. The production error log is still needed to identify the reported incident.

- **2026-12-07 (Codex)** — Added quiz and instructor slide links to the Review Quiz Active Now card. Games-page activation, game navigation, and Review Quiz smoke tests passed. The activation test checks the links for both instructor and student sessions.

- **2026-12-07** — Added embedded previous, next, and reveal controls and verified instructor permissions, vote visibility, and navigation with `tests/smoke-review-quiz-payout.R`.

- **2026-12-07 (Codex)** — Repaired the shared extension Edit dialog and added the PS6 activation upgrade. The default-product, schedule/editor, checkout, refund, and Class Job Market smoke tests passed. On staging image `8bc799bcb0a1`, both products appeared in the student Spend tab after startup against the prior release's database. The instructor opened all six Edit dialogs and saved changes to the corrections product without losing its deadline time.

- **2026-12-07 (Codex)** — Added team PDF submission, receipts, instructor download, and the Drive folder link. The focused policy-submission regression and all 22 Docker build suites passed. A browser walkthrough on local image `4277c762c1b1` verified submission, teammate visibility, instructor download, the simulated Drive folder link, and release of rubric feedback to a teammate. Production promotion remains pending.

- **2026-12-06** — Put Select and Skip radio buttons on each Exam questions row. Bulk actions still accept multiple selected rows, and reordering follows selection order.

- **2026-12-06** — Reproduced a skipped instructor grade through the Sync selected button with a renamed problem set and a temporary SQLite roster. `Rscript tests/critical-worker-grade-sync.R` verifies 100% and 0% overrides, ordinary drafts, selection, and protection for a Classroom Economy manual grade. Also passed the gradebook UX, per-course gradebook, and enrollments suites. In local staging image `sha256:c05ddf949f39f16b6602b5825188c4f5745338f87a5fd42d7f5512db4626593c`, synced an override against a mock Worker as an instructor and confirmed 100% in the student's Account page. The scheduled script applied the same correction from the fixture. Production verification is pending.

- **2026-12-06** — Added scoped replacement uploads and bulk selection, ordering, activation, deactivation, removal, and restoration to Exam questions. Removed rows are recoverable and funding history protects questions from removal. Verified the Shiny handlers with `Rscript tests/critical-exam-question-rich-content.R`.

- **2026-12-03** (Claude Code) — Review Quiz app: leaderboard leaves out the open question until the reveal.

- **2026-12-03** (Claude Code) — Review Quiz playable on the fast page's Quiz tab; its rules moved to `apps/_shared/review_quiz.R`, shared with the Review Quiz app.

- **2026-12-03** (Claude Code) — Price War playable on the fast page; its tables and student moves moved to `apps/_shared/price_war.R`, shared with the Price War app.

- **2026-12-03** (Claude Code) — Fast page: Games view showing the live game and links. The games are still Shiny apps.

- **2026-12-03** (Claude Code) — Fast page: buy, refund and request a refund for an assignment extension. Extension rules moved out of the Shiny server unchanged.

- **2026-12-03** (Claude Code) — Fast page: grade reweight form, price check and request. Reweight checkout moved out of the Shiny server unchanged.

- **2026-12-03** (Claude Code) — Fast page: Exam questions view, Pass Insurance purchase, display name. Insurance checkout and name rule moved out of the Shiny server unchanged.

- **2026-12-03** (Claude Code) — Fast page: reveal a grade and question fund contribution; `fund_contribute` moved out of the Shiny server and made one transaction. All 55 suites pass.

- **2026-12-03** (Claude Code) — Added the one-second change check to the fast Today page and tracker.

- **2026-12-03** (Claude Code) — Fast read-only pages refresh when the student returns to them; Today's timer no longer runs while another tab is showing.

- **2026-12-03** (Claude Code) — Built the fast Assignments view; the tab row now wraps on a phone. All suites pass. Not run against the real assignment portal.

- **2026-12-03** (Claude Code) — Built the fast Prices view and moved the question-fund readers, spending switches, insurance offer and price lists out of the Shiny server (same behaviour, checked on the masked production copy). All 55 suites pass.

- **2026-12-03** (Claude Code) — Built the fast Grades and account view (`student-lite/server.R`, `student-lite/public/index.html`) and `tests/student-lite-pages.R`. No change to `apps/class-job-market`. Seen in a phone-sized browser with test data.

- **2026-12-03** (Claude Code) — Drafted `RULES_EXTRACTION_PLAN.md`: moving the rules out of `app.R` into a file both Shiny and the fast pages load. A draft for Kyle; nothing built. Measured: the rules file saves the fast service about 20 MB; the real memory and processor saving is students not holding Shiny sessions (about 17 MB and 1% of a core each).

- **2026-12-03** (Claude Code) — Added `scripts/reclaim.sh release [tag]`: `promote`, then `lite`, stopping before `lite` if the promote fails (Kyle: one option that promotes and sets lite). No app change. Checked with a stand-in `docker`: the commands run in order, and a failed pull restores `.env` and leaves the fast pages alone. Not run on Reclaim.

- **2026-12-02** (Claude Code) — Added the "cumulative or not" line to each Spend page price list. Wording only. All 54 suites pass. Not seen in a browser.

- **2026-12-02** (Claude Code) — Added the "Prices" section to the student Spend page (`spend_price_schedules` in `apps/class-job-market/app.R`) and `tests/critical-spend-price-schedules.R`. Display only. All 54 suites pass. Not seen in a browser.

- **2026-12-02 (Codex)** — Replaced Voting Lab's exact player-count inputs with percentage shares, added projected roster-rounded counts and validation, isolated reactive feedback so editing no longer rebuilds the form, and fixed the setup label fallback that could crash with settings present. Wired Voting Lab into the app's shared database-change polling with separate game/round/count signals: simultaneous submissions update only the live instructor count, while open/close/reveal transitions refresh the appropriate panels. Added pure rounding, instructor setup/publish, and simulated simultaneous-session regressions; the latter verifies the parent UI remains byte-stable on another player's submission. Focused and neighboring Games/Settings regressions pass; all 22 image suites pass in 100 seconds (`shiny-apps-voting-multiplayer:test`, image `64e7994eb886`). The earlier production-masked copy documented on 2026-11-30 is no longer present in the workspace, so a fresh disposable copy was generated from the current staging database with `scripts/mask-database.R`; Voting Lab initialization, 34/33/33 assignment, two-connection ballot submission, close, reveal, and integrity checks passed, with all 80 pre-existing application tables unchanged.

- **2026-12-01 (Codex)** — Added instructor-defined Voting Lab group names tied to stable A/B/C preference orders, displayed them to students and in instructor/strategic summaries, documented the workflow, and repaired the existing strategic-card condition so revealed replay comparisons render. Existing games retain Type A/B/C defaults. Focused and surrounding Games/Settings regressions pass; the full image passes all 22 build suites (`shiny-apps-voting-labels:test`, image `c5312ab332dc`). Added a narrow `.dockerignore` rule for unused `node_modules` trees after the local build context exhausted Docker disk while packaging an ignored frontend dependency directory.

- **2026-12-01 (Codex)** — Repaired the failed deploy build: commit `441005a` made the Dockerfile call `tests/run-all.sh` with `tests/build-suites.txt`, but neither that manifest nor `tests/suites.txt` was committed, so the runner exited with status 2 before starting a suite. Added both manifests, exactly covering all 53 supported top-level suites and the prior 21 image gates plus Voting Lab. The host-side build command passed all 22 image suites. The next workflow then exposed one checkout-only path in `critical-voting-lab.R`; the test now resolves both `apps/class-job-market` in a checkout and `class-job-market` in the image. A full Docker build passes all 22 suites in 130 seconds with four workers (image `bfe13134e03a`).

- **2026-12-01** (Claude Code) — Added `tests/run-all.sh`, `tests/suites.txt` and `tests/build-suites.txt`; pointed the Dockerfile at them; removed the empty-date warning; rewrote four functions without loops. All 52 suites pass through the runner; balances, grades and enrollments on the masked production copy are unchanged.

- **2026-11-30** (Claude Code) — The instructor's exam question table now shows only the exam batch chosen in the dropdown ("All exams" shows everything; "Questions with no exam" appears when some have none). The table is its own output, so choosing a batch redraws it alone. Covered in `tests/critical-exam-question-funds.R`. Not seen in a browser.

- **2026-11-30** (Claude Code) — Merged `main` (Codex: rich exam-question ZIP import into the Candidate Question Fund) into the working branch; one conflict, in this file, kept both entries. Reviewed the import: paths, sizes and SVG content are checked, answers and rubrics are shown only in instructor settings. Notes for Kyle: prompts are stored as Markdown but shown as plain text; ZIP questions carry a `tier` but no draw count or pool size, so students see "draw probability not specified". Added the new answer, rubric and exhibit columns to what `scripts/mask-database.R` blanks. Fixed the sandbox schema drift found during the review.

- **2026-11-30** (Claude Code) — Promoted to production by Kyle (previous pin `9bee407`). Added the try-pay choice to Wage and bidding rules, "Charged now" lines to the Economy preview, and took exam questions out of the Economy panel. Not seen in a browser.
- **2026-12-01 (Codex)** — Built the scoped, no-stakes Voting Lab as an embedded Class Job Market game, including instructor setup and role balancing, private revisable ballots, explicit open/closed/revealed state, seven voting methods, cycle and sequential-agenda demonstrations, strategic aggregate comparison, projector dashboard, recoverable archive/reset, instructor guide, and static preview. Added `tests/critical-voting-lab.R`, which also snapshots protected non-voting tables; Games regressions, Class Job Market smoke, parser checks, and the Docker image build pass. Corrected the settings-organization regression's stale expected heading from “Flex Questions” to the production heading “Exam questions · Candidate Question Fund”; production behavior was not changed. Not staged or deployed; the interactive instructor/student browser walkthrough remains to do.

- **2026-11-30** (Claude Code) — Ran production-like code (the commit before 2026-11-25's deviations log, which the production schema matches), `main`, and the branch against a masked copy of the production database (`scripts/mask-database.R`; the copy is not in the repository). **Result:** for all 64 accounts, balance, points earned and course grade are identical under all three, both outside a session and as each student's own course would see them. Grades, ledger, reweights, exam drop, manual-grade marks, and question-fund state and contributions are row-for-row identical. The only tables that grow are the gradebook's (one copy each for Econ 342, ECON 160 and DEMO 101). **Found in the data:** (1) ECON 160 (27 students, 4 class dates, no grades yet) shares Econ 342's gradebook and problem-set list today; after migration it has its own copy of the gradebook, still Econ 342's structure, to be edited. (2) Every class date is pay-as-bid; no random-wage or practice date exists. (3) Assigned wages are 1, 1.5 or 2, never higher, so half pay for a try changes a try from 1 to 0.5 or 0.75 at most. Six job tries and twelve volunteer tries have been scored all term. (4) "Cold call: ask a question" (24 dates) and five one-off job names were not on the exact-name list; added. (5) All 14 exam questions are inactive and tagged "Fall 2026 Midterm", which is not a gradebook item, so they show as unlinked. (6) The course name "Econ 342" gives the offering `econ342-2026-fall`, the Worker's course ID. Gradebook item keys ps1 to ps6 match the Worker's keys. (7) No student is in two courses.

- **2026-11-28** (Claude Code) — Put tokens, reweights, exam drops and manual-grade marks on course and student, with `tests/critical-records-per-course.R`; updated two fixtures that build the ledger by hand. Suites pass; unit tests fail on the same lines as before. Not staged or seen in a browser.

- **2026-11-28** (Claude Code) — Built exam question funds by exam with `tests/critical-exam-question-funds.R`. Checked GitHub for new Codex commits first: none on `main` or any branch since 2026-11-23; read Codex's earlier question-fund decisions (2026-10-02, 10-05, 10-26, 11-06) and kept them. Suites pass; unit tests fail on the same lines as before.

- **2026-11-28** (Claude Code) — Built item keys and the offering-based gradebook sync with `tests/critical-worker-grade-sync.R`; changed offering IDs to the Worker's form; added the Current term box. Suites pass; unit tests fail on the same lines as before. Not staged, not seen in a browser, and not run against the live Worker.

- **2026-11-28** (Claude Code) — Built the offerings and enrollments tables and their roster sync with `tests/critical-enrollments.R`. Read the assignments Worker in the private PubEcon repository and recorded what it already sends in `ENROLLMENT_ID_DESIGN.md`; its code stays in PubEcon for now (Kyle).

- **2026-11-28** (Claude Code) — Merged the per-course gradebook, per-course grades and price-formula fix to `main` at Kyle's request, and drafted `ENROLLMENT_ID_DESIGN.md`. No code changed for the design.

- **2026-11-27** (Claude Code) — Stored grades by course and student, scoped "Clear All" and assignment deletion to the course, and extended `tests/critical-gradebook-per-course.R`. Suites pass; unit tests fail on the same lines as before. Not staged or seen in a browser. Not on `main`: on branch `claude/friendly-hawking-74ud45`.

- **2026-11-27** (Claude Code) — Built the per-course gradebook with its migration and `tests/critical-gradebook-per-course.R`, scoped item renames to the course, and added the questions' share of the exam to the price formula. The suites in `HANDOFF.md` plus the new one pass. Not staged; the Grades page was not looked at in a browser. Exam question funds by exam are still unbuilt.

- **2026-11-27** (Claude Code) — Wrote the draft change contract for exam question funds by exam (section below the non-regression protocol) and four questions for Kyle. No code changed.

- **2026-11-27** (Claude Code) — Replaced the try-pay number with a two-way rule: half the wage (default) or the lowest draw. The 37 suites in `HANDOFF.md` pass. The Economy settings box was not looked at in a browser.

- **2026-11-27** (Claude Code) — Made try pay a per-class setting with 1 point as the default and 0 meaning half, and added the box to Economy settings. Three tests updated. The 37 suites in `HANDOFF.md` pass. The Economy settings box was not looked at in a browser. `docs/class-job-market/INSTRUCTOR_GUIDE.md` and `STUDENT_FAQ.md`, named in `HANDOFF.md`, are not in the repository, so they were not updated.

- **2026-11-27** (Claude Code) — Compared `main` at `f1f10fb` with `bbac33d` (2026-11-11, the last commit before this week's work) at Kyle's request, by reading the app diff and running the 11-11 tests against today's app. Differences that apply with no setting changed: a fair try pays half the wage instead of 1; the tracker's old "Redraw" (marks absent) is now labelled "Absent" and "Redraw" is a new action; pages refresh on database change; a draw locks bidding for its own class only; Settings pages moved. Then replaced substring matching of cold-call job names with exact names (see Decision Log). The 37 suites in `HANDOFF.md` pass. `tests/run-unit-tests.R` fails in the cloud container on both commits, on mostly the same lines, and was not investigated. Nothing checked in a browser.

- **2026-11-27** (Claude Code) — Wrote `HANDOFF.md` at Kyle's request so a new session can start without the long chat: how the class runs, settled and open decisions, what exists, what is unverified, and how to run the tests. Note for whoever picks this up: the preregistration, rehearsal plan, and app defaults still carry limit 10 / threshold 30 / rate 10, which Kyle has since moved away from (toward a threshold of 100 and a 40-point extension) without settling the wage limit.

- **2026-11-27** (Claude Code) — Built the half-pay rule and the one-token question; removed the question wage draw and its setting. Three tests updated for the new amounts. All suites pass. Not looked at in a browser.

- **2026-11-27** (Claude Code) — Built both rules with tests; all suites pass. Correction to yesterday's note that a drawn question wage "adds little": that held only if questions stayed as rare as in fall. Budget with every answer paid (about 14 a class, as in fall), threshold 100, question top 3, 30% asking each class: average participation grade 74% at a job limit of 12, 80% at 15, 83% at 18. The new Economy settings box was not looked at in a browser.

- **2026-11-27** (Claude Code) — Built the drawn wage for asking a question, with tests (drawn once per date, on the half-point grid, paid once per class, fill-ins unaffected). All suites pass. The student-facing "Drawn each class" label was not looked at in a browser.

- **2026-11-27** (Claude Code) — Built the fill-in rule above with tests. From the fall export: 145 volunteered answers against 17 questions asked, about 14 answers and 7 different students answering per active class. Budget runs with volunteering limited to questions (threshold 100): about 4 paid answers a class with a limit of 30, 8 with a limit of 20, or 12 with a limit of 15 each give an average participation grade near 72%; paying 1 point per question asked changes that by under a point. The budget treats bids as fixed, so its low tail (about 18% at the 10th percentile) is students whose bids are high, not bad luck.

- **2026-11-26** (Claude Code) — Documentation that does not live in chat (Kyle's request): `docs/class-job-market/INSTRUCTOR_GUIDE.md` (terms, pages, Economy settings, a class day, perks, data, server commands, and questions) and `docs/class-job-market/STUDENT_FAQ.md`, linked from the README. In the app: a one-line help under the selector on each of the seven Settings pages, a help line on the fast tracker, and a "How this works" note on the fast student page whose wage explanation is shown only on random-wage dates (the fall class uses another rule). Tests cover the Settings help lines and the wage-rule flag. Every student tab and the Live Tracker already had a help line.

- **2026-11-26** (Claude Code) — Built the Economy settings panel and extended `tests/critical-price-formula.R` (limit applies inside the class only; full credit of 30 for that class's students and the gradebook's number for another class; old saved parameters still give the same rate). Browser run: set limit 10, full credit 30, volunteer wage 1 and rate 12, saw the preview update, pressed Apply, and confirmed the four values were stored for the section. All suites pass.

- **2026-11-26** (Claude Code) — Wrote the decisions into the preregistration (primary-outcome rule for blank and above-limit bids, Data Science practice pay, adds and drops, job table, limit 10, threshold 30, perk price appendix). Added `SPRING_REHEARSAL_PLAN.md` and `scripts/backup.sh` (nightly copy made by the database, 30 days kept, optional off-server copy with rclone, and a restore check). Only the script's syntax and its database-copy step were checked here; it has not been run against Docker, cron, or rclone. The repo already has Drive backup code in another app, but it only runs while that app is open.

- **2026-11-26** (Claude Code) — Built per-student reweight pricing and the section-or-course question pool, with tests: a 30-point score gap prices a 5-point reweight at 15 against the standard 10; an even student and an unhelpful move pay 10; the student's own preview shows 15; the course pool uses one key and the whole course's enrolment. All suites pass. Not checked in a browser. Not checked: a student in a second section contributing to a course pool end to end.

- **2026-11-26** (Claude Code) — Built the price formula in the app (`price_formula()`, panel and Apply button) with `tests/critical-price-formula.R`; set the final exam weight to 25% in `analysis/price_schedule.R`. Browser run: defaults show a rate of 10, editing one number updates the preview, and Apply confirms. The exam-question appearance rule (6 / (11 + revealed)) is the instructor's to follow when building the exam; the app prices by it but does not build the exam.

- **2026-11-26** (Claude Code) — Added `analysis/price_schedule.R`: every perk price from one rule, price = rate x percentage points of course grade the perk is worth, with the rate set by how many grade points a typical student's term of points should buy. With Kyle's numbers and three assumed inputs (final exam 30% of the grade, a preview adds 20% of a question's credit, 4 grade points per term of points) it gives a rate of 10 points per grade point, 0.5 points per extension hour, the first exam question at 75 points for a section of 25 falling to 8 for the 24th, and reweighting at 10 points per point of weight per unit of score gap. Not wired into the app: the app's extension, question, and reweight prices are still set by hand.

- **2026-11-26** (Claude Code) — Recorded the IRB exempt determination (45 CFR 46.104(d)(1), confirmed 2026-11-15, no protocol number) in the preregistration. Ran the currency budget for Kyle's proposal of one upper limit of 10 for every job and a threshold of 30, with his weekly job counts: jobs and cold calls alone give about 5.4 paid turns and 31 points per student (half reach 30); paying volunteers the day's drawn wage roughly doubles that (mean 65, 94% reach 30). Open: how volunteers are paid on random-wage dates, and whether the threshold moves.

- **2026-11-25** (Claude Code) — Removed the practice lottery and made practice-date draws a plain random draw from the whole class. Over 120 test picks, students who had not bid were drawn as often as the two who bid lowest; nothing is paid; a paid date in the same test still draws only from bidders. A separate simulation of the daily-draw design gave the same power as the fixed arms (smallest detectable effect 0.29 against 0.28 with three sections). All suites pass. Not rerun in a browser after the removal.

- **2026-11-25** (Claude Code) — Simplified the practice lottery after Kyle asked why it needed a seed. The seed is now computed from the class and the date of its first practice meeting (`practice_auto_seed()`), and the number of practice meetings is the number of dates marked as practice, so the Settings panel is one button with the no-practice count and job names under Options. Decision (Kyle): the seed is automatic. An automatic seed also removes any choice of seed by the instructor. Test extended; checked in a browser that no seed field is shown and the draw completes.

- **2026-11-25** (Claude Code) — Built the practice lottery, run sheet, and deviations log with tests. Browser run: generated a schedule through Settings and saw the seed, counts, and hash; the fast tracker's run sheet showed the right step states on a phone-sized screen and logged a deviation, with no sideways scroll. Not exercised in a browser: a practice date end to end (covered by the tests only) and the two new downloads. The local Shiny page logged one script error, `datepicker is not a function`; not investigated, and it may be specific to this container's Shiny build.

- **2026-11-25** (Claude Code) — Added `analysis/power_simulation.R` and `analysis/currency_budget.R`; both run from the repo root with no data files (fall exports only informed the assumptions and are not in the repo). **Power** (5/10/10 arms, 5 core jobs, student and job-by-section fixed effects, 1,000 replications; false-positive rate 0.044): smallest effect detected 80% of the time is 0.28 total-SD with three sections and 0.34 with two when a student's own level is 40% of bid variance (range 0.16 to 0.40 across shares 0.8 to 0.2). With 25% of bids above the top of the draw, power at a 0.3 effect falls from 0.86 to 0.79. **Budget** (25 students, 18 paid meetings, upper limits 10/10/10 for the three jobs, 4 answer, 6 board, 40% volunteering per meeting): about 11 paid turns per student, typical paid turn about 3 points, so nine turns is a threshold of about 27; 56 to 71% of students reach full credit and the average participation grade is 85 to 93% depending on how high students bid. The share volunteering moves this most (average grade 74% at 20%, 97% at 60%). The budget treats volunteering as equally likely for every student, which fall contradicts, so the real spread across students will be wider.

- **2026-11-25** (Claude Code) — Two fixes found from Kyle's fall exports. (1) A cold call recorded as an answer was matched to the board-work job, because "Cold call: graph/answer on board" contains "answer" and was listed first: the research table attributed 21 of 22 fall answers to the board job, and `cold_call_wage_for("answer")` read the board job's wage. One rule, `cold_call_kind_of()` / `cold_call_post_for()`, now serves the wage, bidder eligibility, and the research table. No fall pay changes: on every fall date the cold-call jobs had the same frozen wage. Tested with the board job listed first. (2) The Participation Events export read only the old `participation_events` table and came out empty; it now also lists the Live Tracker's voluntary contributions and cold calls. Its existing test passes; a Live Tracker row in that file is not yet asserted by a test. Fall findings for the spring budget: per active meeting about 5 drawn jobs filled, 1 to 7 cold calls, and a median of 6 of 15 students volunteering; about 70 percent of points came from volunteering; two students held 32 of the 59 drawn jobs; half of bids were 20 or more and the rest sat at the posted wage of 2.

- **2026-11-25** (Claude Code) — Built kind-first cold-call draws and extended `tests/critical-cold-call-bidders-and-wage-floor.R` and `tests/student-lite.R` (right student per kind; wrong kind refused by the server). The main Live Tracker's two new draw buttons share the tested rule but were not themselves driven by a test or a browser. Updated the three experiment documents for the catalog and the 5/10/10 practice arms.

- **2026-11-25** (Claude Code) — Fixed a wage leak found while checking Kyle's no-anchor requirement: Today → Job Pools printed each job's instructor wage to students even with the no-anchor switch on. On random-wage dates that number is the top of the draw. It is now hidden from students when the switch is on (instructors still see it; classes with the switch off are unchanged). Covered in `tests/critical-bid-anchor-volunteer-cap.R`. Decision (Kyle): no wage is shown to students on random-wage dates; the job's wage field is only the undisclosed top of the draw.

- **2026-11-24** (Claude Code) — Built the random-wage floor and bidders-only cold calls as per-section settings, default off, with `tests/critical-cold-call-bidders-and-wage-floor.R`. All job-market suites and `student-lite` pass. Not checked in a browser; not deployed.

- **2026-11-24** (Claude Code) — Fixed the Live Tracker line that said "Hidden from students" after a section's jobs had been revealed. Added `tests/critical-tracker-reveal-status.R`, which clicks the real Reveal button as an instructor and reads the tracker text and button label; it fails on the previous code and passes now. All 42 scripts in `tests/` pass with `LC_ALL=C.UTF-8`, and `app.R` parses. Not done: Docker image build, staging, and the manual instructor check, so by the non-regression protocol this is tested but not yet resolved; not deployed. The test environment had no access to CRAN, so the suites ran against apt's R 4.3.3 packages with a local stand-in for `bcrypt` (password hashing is not touched by this change). Noted, not changed: (1) the Live Tracker fails to draw, with a `setNames` length error, when the scope contains no active students; (2) inside `testServer` the tracker does not reread the database after a click, so the new test reads the text in a fresh session.

- **2026-11-24** (Claude Code) — Built single-job draw, plain Redraw, the student's jobs on the fast page, and the no-wrap tracker layout; extended `tests/student-lite.R` for each. Browser run on a phone-sized screen: no job row wraps its buttons, no sideways page scroll, no script errors; main tracker tables have no multi-line rows at desktop width. Also made both fast pages show a reason instead of a blank page when loading fails. Noted, not changed: the main tracker's "Hidden from students" line reads the old app-wide reveal flag and can disagree with the per-section Reveal/Hide button beside it.

- **2026-11-24** (Claude Code) — Added `docker-compose.student-lite.prod.yml` and `scripts/reclaim.sh lite` / `lite-down` to run the fast pages beside production (same image and database, runs as the `shiny` user, no published port, reached through the existing `/student-lite/` nginx route). The compose files parse together and the script passes a syntax check; the service itself has not been started in Docker. The page code is read from the checkout and the app code from the image, so both must be at the same commit.

- **2026-11-24** (Claude Code) — Repaired `tests/critical-assignment-reveal-timing.R`. It was a source-text check that still looked for two inline comparisons (`sr_timing == ...`) that an earlier change had replaced with the shared `assignment_is_revealed()`; the app's behavior was not broken. The check now names the shared rule, and the test gained a behavior section: a student with a start job, an end job, and an "Any" assignment on an end-of-class job sees each only after its own group is shown to their own section, and loses it again when hidden. No app code changed. Every job-market suite and `student-lite` now pass (with a UTF-8 locale).

- **2026-11-24** (Claude Code) — Added `tests/critical-student-page-preservation.R` (tab set and admin-only rule; no jump to a missing tab; viewing pages changes no data or schema; bid form, saved bid, hidden-then-revealed job with instructions; balance, ledger, grades, job history; problem sets and policy brief; spend choices; twenty admin actions sent from a student session change nothing, each confirmed to change data when sent by an admin). It found the dead Account → "Assignments" link, now fixed; `tests/critical-account-accordion.R` had pinned the dead target and was updated. Built out the fast tracker and extended `tests/student-lite.R` for undo, commit, show/hide, Pass/Absent, and the job draw. `tests/critical-practice-dates.R` now calls the shared `round_is_practice`. All job-market suites and `student-lite` pass except `critical-assignment-reveal-timing` (source-text check, failing before this work). Browser run on a phone-sized screen: draw 9 jobs 202 ms, show 68 ms, score 57 ms, undo 66 ms, commit 132 ms, no errors or sideways scroll. Not staged or deployed.

- **2026-11-24** (Claude Code) — Reorganized Settings into seven pages (`SETTINGS_PAGES`, `settings_page_for`, `settings_section(top_act, want)` in `apps/class-job-market/app.R`) and rewrote `tests/critical-settings-organization.R` for it (page contents, single placement, no repeated ids, old addresses). In-app text that named old sections now names the new pages. All job-market suites and `student-lite` pass except `critical-assignment-reveal-timing`, a source-text check that was already failing. `critical-settings-organization` and `critical-games-page-activation` had only been failing in this container because of a non-UTF-8 locale; they pass with `LC_ALL=C.UTF-8`. Checked each page in a browser. Not staged or deployed. Student pages were not touched.

- **2026-11-24** (Claude Code) — Tidied Settings and Live Tracker (Settings → Jobs fell from about 4,200 px to 2,200 px tall on a desktop screen with the same 169 controls available) and built the fast instructor tracker in `student-lite/` with tests in `tests/student-lite.R`. All 26 job-market suites pass. Browser timings are in `student-lite/README.md`. `tests/critical-assignment-wage-award.R` now locates the scoring rule in its shared function. **Not staged or deployed;** the tracker needs the Student Lite service running and its nginx route.

- **2026-11-24** (Claude Code) — Built three-level settings with `tests/critical-setting-levels.R`, and taught Student Lite to read settings for the student's own section. A browser run as instructor showed one form save at section level storing four values when one had changed; fixed so only differing values are stored, and re-checked in the browser. All 29 suites pass (26 job-market, three Bonus Pot); idle load with 25 students is 0.5% of a core and 18% under a write every second, no worse than before. **Not staged or deployed.** The list of saved values shows internal setting names, not the labels used on the forms.

- **2026-11-24** (Claude Code) — Routed all in-session database calls to the session's own database and extended `tests/critical-sandbox-separation.R` to settings and sign-in tokens. All 25 job-market suites pass. Browser check of sandbox entry passed for both demo roles. **Not staged or deployed.**

- **2026-11-24** (Claude Code) — Closed the sandbox-to-main leaks on the draw, cold-call, offer, and transaction paths and split the change loop by database, with new `tests/critical-sandbox-separation.R`. It and 24 other job-market suites pass, plus the three Bonus Pot suites that share the session helper; a browser run on the changed build kept typed bids and delivered outside changes in about a second. **Not staged or deployed.**

- **2026-11-24** (Claude Code) — The shared change loop now also watches the sandbox database (`class-job-market-demo.sqlite`) through its own connection; before this a change made in one sandbox session reached another only on the once-a-minute heartbeat. Covered in `tests/critical-shared-polling.R`, which passes with `critical-bid-form-persistence`, `critical-account-accordion`, `smoke-class-job-market`, and `student-lite`. Also ran the class-date change in two real browsers on the merged build: an instructor changed the date while a student had one saved bid and two unsaved numbers typed; the student's page showed the new date in under a second, the saved bid was carried to the new date, and both typed numbers were still in their boxes. **Not staged or deployed.**

- **2026-11-24** (Claude Code) — Merged both feature branches into `main`; only this file conflicted. On the merged code, 24 R suites and the login relay tests pass, and a browser run kept typed bids through classmate and instructor activity, delivered an outside change in about one second, and idled at 0.4% of a core with 25 students. **Not staged or deployed.**

- **2026-11-24** (Claude Code, branch `feature/student-lite-demo`) — Checked the branch's `nginx.conf` with a local nginx. The config is valid and leaves every existing route untouched, but the `/student-lite/` route passed every request to the service as `/`, because nginx does not strip a location prefix when the upstream is a variable. Fixed with an explicit rewrite and confirmed that `/student-lite/api/state?x=1` reaches the service as `/api/state?x=1`. With the service absent the route fails over to the maintenance page and other routes still work. Merged `main` into the branch; `tests/student-lite.R` and the login relay tests pass against the current app.

- **2026-11-24** (Claude Code) — Built the two research tables and the bid-at-draw record, with `tests/critical-research-tables.R`. Writing that test showed that re-running a random-wage draw used current bids; fixed to use recorded bids and covered in `tests/critical-random-wage-draw.R`. Those two, `critical-job-offers`, `critical-masked-exports`, `critical-saved-draw-date-settings`, `critical-practice-dates`, `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, `admin-roles`, `critical-bid-anchor-volunteer-cap`, and `critical-account-accordion` pass. **Not staged or deployed.** Dates drawn before this change have no bid-at-draw record, so that column is empty for them.

- **2026-11-24** (Claude Code) — Built offer logging with `tests/critical-job-offers.R` and added the new download to `tests/critical-masked-exports.R`. Both pass, with `critical-random-wage-draw`, `critical-saved-draw-date-settings`, `critical-practice-dates`, `critical-insurance-market`, `critical-live-score-audit`, `smoke-class-job-market`, `admin-roles`, and `critical-bid-anchor-volunteer-cap`. **Not staged or deployed.**

- **2026-11-24** (Claude Code) — Added volunteer fill on random-wage dates and extended `tests/critical-random-wage-draw.R`. That test, `critical-saved-draw-date-settings`, `critical-practice-dates`, `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, and `admin-roles` pass. **Not staged or deployed.**

- **2026-11-24** (Claude Code, branch `feature/shared-polling`) — Split the Job Market tab into independent outputs and added unsaved-bid carry-over, with `tests/critical-bid-form-persistence.R`. Found by a browser test that instructor scoring wiped typed bids under both the shared loop (within a second) and the old timers (within eight seconds), because the whole tab was one output. After the change a browser run kept a typed bid through a classmate's saves, an instructor score, and a job-list change. `critical-bid-anchor-volunteer-cap` now reads the summary output. Eighteen job-market suites pass. **Not staged or deployed.**

- **2026-11-24** (Claude Code, branch `feature/shared-polling`) — Built the app-wide change loop and removed the export page timer. New `tests/critical-shared-polling.R` passes, counting queries at the database driver. `critical-account-accordion` was updated to step the loop where it previously advanced a timer, and passes in both modes. Seventeen other job-market suites pass; `critical-games-page-activation`, `critical-settings-organization`, and `critical-assignment-reveal-timing` fail identically on `main`. A first version with one light timer per session cut idle CPU only from 22.8% to 14.5% at 25 students, so it was replaced by a single loop: 0.4% idle at any class size, parity with the old timers under a write every second, and about one second for an outside change to reach an open page in a running app. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Added the off-by-default `draw_uses_date_settings` switch so the saved draw can apply a date's pricing rule and one-job-per-student setting, with new `tests/critical-saved-draw-date-settings.R` (fails when the switch is disconnected from the draw). That test, `critical-random-wage-draw`, `critical-assignment-wage-award`, `smoke-class-job-market`, and `critical-bid-anchor-volunteer-cap` pass. `critical-settings-organization` fails with and without this change ("Students panel is missing: 2 on hand · 3 gross"). **Not staged or deployed.**

- **2026-11-23** (Claude Code, branch `feature/student-lite-demo`) — Aligned Student Lite with Google sign-in through the shared session token. `Rscript tests/student-lite.R` and `node --test apps/demo-kit-site/tests/shiny-oauth.test.js` pass. In a browser behind a `/student-lite/` path: the Google button points at `/auth/login?return_to=/student-lite/`, a relay-style session opens the page with no further sign-in, bids save, and sign-out clears the shared cookie. Not verified: a real Google round trip, nginx, and Docker.

- **2026-11-23** (Claude Code, branch `feature/student-lite-demo`) — Built the Student Lite demo (`student-lite/server.R`, `student-lite/public/index.html`, `tests/student-lite.R`). `Rscript tests/student-lite.R` passes: login rules, forged and expired sessions, section isolation, bid saving and upsert, server-side closed-bidding refusal, and the no-anchor switch. Ran it in phone-sized Chromium beside the Shiny app on one scratch database: sign-in, empty bid boxes, save, and reload all worked with no console errors; measurements are in `student-lite/README.md`. The test caught that a section with no selected date could fall back to another section's date; fixed in the service. The compose overlay is an untested sketch.

- **2026-11-23** (Claude Code) — Added masked exports and the private ID key, with `tests/critical-masked-exports.R` reading every export file in both modes. That test, `smoke-class-job-market`, `admin-roles`, `critical-insurance-market`, and `critical-random-wage-draw` pass. **Not staged or deployed.** The gradebook downloads are not covered by masking.

- **2026-11-23** (Claude Code) — Added Pass for assigned jobs, sharing one function with the absent redraw, and extended `tests/critical-random-wage-draw.R` to cover it. That test, `critical-practice-dates`, `critical-bid-anchor-volunteer-cap`, `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, `admin-roles`, `critical-account-accordion`, and `critical-policy-submission-review` pass. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Made the absent-student redraw respect the random-wage rule and extended `tests/critical-random-wage-draw.R` (eligible replacement at the drawn wage; empty slot when nobody is eligible; pay-as-bid redraw unchanged). That test, `smoke-class-job-market`, `critical-insurance-market`, and `critical-live-score-audit` pass. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Built the random-wage pricing rule with `tests/critical-random-wage-draw.R` (pure rule plus fifteen saved draws through the instructor control). It passes with `critical-practice-dates`, `critical-bid-anchor-volunteer-cap`, `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, `admin-roles`, `critical-account-accordion`, `critical-extension-checkout`, `critical-grade-reweighting`, and `critical-token-spend-precision`. **Not staged or deployed.** Not changed under this rule: the absent-student redraw still picks a replacement from all students, and cold calls still draw from all present students. **Found while reading the draw code and confirmed by a one-off run:** the saved draw (`run_draw_btn`) calls `compute_draw_pairs` without the date's pricing rule or one-job-per-student setting, so every saved wage-bidding draw pays each winner their own bid and allows multiple jobs, whatever the date's settings say; only Preview applies them. Left as it is.

- **2026-11-23** (Codex) — Consolidated policy-project evaluation into Settings → Policy Rubrics. The instructor assignment tab is now read-only project context; Settings selects a team and one of four components, shows team members and the component-specific stored submission, and keeps question feedback or rubric scoring beside that work. Presentation and written-brief views explicitly say when the app stores no file. Added 17 focused render/write assertions and made the regression a Docker publication gate. The focused policy regression, grade-reweighting/policy-date regression, Class Job Market smoke suite, parser, and diff checks pass. The broad startup file still stops on six pre-existing failures before later tests; no image has been built or deployed for this redesign.

- **2026-11-23** (Codex) — Repaired policy-project grading context. The instructor's Policy Brief review and Policy Rubrics grader now render a scoped, read-only Student submission card with the team's proposed topic/question, progress-report status/timestamp, and all five response fields. Added a focused production-render regression for both instructor surfaces and expanded the rubric draft/release fixture. The focused visibility regression, related grade-reweighting/policy-date regression, Class Job Market smoke test, and parser/diff checks pass. The broad startup file still has its documented unrelated failures; immutable-image build and browser staging remain required before production promotion.

- **2026-11-23** (Claude Code) — Read Kyle's fall wage-bid export (12 students, 14 class dates, 11 jobs; not committed to the repository). Findings: nine of twelve students bid 2,000 or more on every job for the first market date, six of them within three minutes on the evening of 8 October; the share of such bids fell from 60% to 34% by 26 October and then held, with four students at 5,000 or more on every job through 18 November and four others using very high bids on one to three jobs as opt-outs; about 45% of late bids equal the pre-filled wage of 2; volunteer-job rows share one timestamp across students and look system-seeded. Consequences for spring: an unlimited bid under lowest-losing-bid pricing can be pushed up by coordination, so the earlier tentative "no ceiling" is withdrawn pending Kyle's choice between a ceiling and a random-wage draw; the fall bids cannot calibrate the power simulation on their own.

- **2026-11-23** (Claude Code) — Added the other-section practice-pay rule and extended `tests/critical-practice-dates.R` with a two-section course: unpriced when the other section has no wages, priced from the other section only once it does, and never from the student's own section. That test, `critical-bid-anchor-volunteer-cap`, `critical-insurance-market`, `critical-live-score-audit`, `smoke-class-job-market`, `admin-roles`, and `critical-assignment-wage-award` pass. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Built practice (no-points) class dates and end-of-term practice pay in Class Job Market, with `tests/critical-practice-dates.R` driving the per-date control, live volunteer and cold-call logging, the audit commit, the repair button, and the pay preview and payment. That test passes, as do `critical-bid-anchor-volunteer-cap`, `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, `admin-roles`, `critical-account-accordion`, `critical-extension-checkout`, `critical-grade-reweighting`, and `critical-token-spend-precision`. **Not staged or deployed;** the experiment features are for spring. Untested here: the bulk job import and the draw on a practice date in a browser, and how student pages word a zero wage.

- **2026-11-23** (Claude Code) — Gated the no-anchor bid form behind an off-by-default course/section switch and extended `tests/critical-bid-anchor-volunteer-cap.R` to assert the unchanged default first. That test, `critical-insurance-market`, `smoke-class-job-market`, `critical-live-score-audit`, and `admin-roles` pass. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Removed the default-wage pre-fill and the pre-bid fallback wage display from the student Job Market, and added the optional one-paid-volunteer rule. New regression test `Rscript tests/critical-bid-anchor-volunteer-cap.R` passes; `critical-insurance-market`, `critical-live-score-audit`, `critical-assignment-wage-award`, `smoke-class-job-market`, `admin-roles`, `critical-account-accordion`, `critical-extension-checkout`, `critical-grade-reweighting`, and `critical-token-spend-precision` pass. `critical-settings-organization` and `critical-assignment-reveal-timing` fail identically with and without this change. Updated the preregistration, design note, and student explanation to match. **Not staged or deployed.** Known limit: if the paid contribution is removed in audit, later unpaid ones that day are not re-paid automatically.

- **2026-11-23** (Claude Code) — Extended the availability switch to all four student spending options and moved the control to Spending Options → Overview & availability. `Rscript tests/critical-insurance-market.R` passes and fails when the menu guard is removed; `admin-roles`, `smoke-class-job-market`, the three extension suites, `critical-token-spend-precision`, `critical-grade-reweighting`, and `critical-live-score-audit` pass. `critical-settings-organization` still fails on its pre-existing Students-panel check. The extension and reweight purchase rejections are covered by the guard contract and a no-ledger-write check, not by full purchase fixtures. **Not staged or deployed.**

- **2026-11-23** (Claude Code) — Added the Pass Insurance availability switch to Class Job Market (`apps/class-job-market/app.R`, `insurance.R`) with regression coverage in `tests/critical-insurance-market.R`, and recorded Kyle's setting decisions in the preregistration draft and student explanation. `Rscript tests/critical-insurance-market.R` passes, and fails as intended when the purchase guard is removed; `smoke-class-job-market`, `critical-extension-checkout`, `critical-token-spend-precision`, `critical-grade-reweighting`, and `critical-live-score-audit` pass. `critical-settings-organization` fails on "Students panel is missing: 2 on hand · 3 gross" both before and after this change. Tests ran with a local stand-in for `bcrypt` because CRAN was unreachable from the session. **Not staged or deployed:** the immutable-image staging check of the instructor and student insurance workflow is still required before production promotion.

- **2026-11-23** (Claude Code) — Revised `CLASS_JOB_PREREGISTRATION_DRAFT.md` around the causal exposure test after Kyle chose it over the descriptive market study, and aligned `CLASS_JOB_EXPERIMENT_DESIGN.md` and `CLASS_JOB_STUDENT_EXPLANATION.md` with it. Documents only; nothing to build or render, and no app change.

- **2026-11-11** (Codex) — Connected the automatic Participation category to gross token earnings in Student Grades and Account. Verified live updates, a 25-token target at 15% in the test fixture, and the cap at full credit. Production’s Participation weight and the Fall 2026 syllabus both list 10%.
- **2026-11-11** (Codex) — Made gradebook subitem saves non-disruptive: saving one item name or weight persists the change and linked-reference migration without invalidating and rebuilding the entire Settings panel, so the category remains open and sibling inputs stay in place. Category structural edits still refresh normally. The production-observer regression now asserts the gradebook render counter is unchanged by an item save; focused gradebook tests and all 35 Docker publication gates pass in local image `4727c9f233de`. No staging or production environment was changed.

- **2026-11-11** (Codex) — Repaired Class Job Market grade weighting and policy-project dates. Approved category and assignment reweight requests now feed the affected student grade calculation, while pending and rejected requests remain inert. Gradebook item Save controls now emit durable non-submit events; renames migrate stored grades and linked gradebook references, and item weights persist. Added scoped policy milestone controls with ECON 342 defaults of November 23, 2026 for the progress report before the Zoom meeting and December 15, 2026 for the final brief. The production-observer regression, gradebook/settings regressions, smoke suite, parser/diff checks, and all 35 Docker publication steps pass in local image `eef2732b22c2`. No staging or production environment was changed. The longer-term course-page/GitHub `course_data` integration remains a planned follow-up.

- **2026-11-10** (Codex) — Added **Recession — Fire & Redraw** to both Class Job Market instructor cold-call surfaces. The action records a committed zero-token recession firing, pays the currently drawn student's existing one-time Pass Insurance benefit when eligible, and immediately redraws without that student; uninsured firings receive no payment, and the policy's existing uniqueness boundary prevents a second claim across passes and firings. Updated student/instructor copy and the classroom rehearsal. The focused production-observer regression covers insured and uninsured firings, redraw exclusion, persistence, non-earning cashflows, idempotent settlement, and section isolation; the Class Job Market smoke suite and all 34 Docker publication steps pass in local image `db8f78bbbb53`. No staging or production environment was changed.

- **2026-11-09** (Codex) — Restricted Pass Insurance sales to the earliest upcoming scheduled class in the student’s market, including the current class before settlement. Spend shows the purchase date separately from the selected lecture. Checkout validates the exact offer before debiting. The regression covers a farther offer, an intervening class without an offer, and purchase for the next class after settlement.

- **2026-11-09** (Codex) — Limited all Pass Insurance purchases to the original class period. Closing sales preserves coverage for that period and settlement ends it. Settlement and dividend payouts now commit together with the settled status. Extended the Shiny regression to check both pass buttons, class-period and settlement boundaries, and payout and dividend rollback.

- **2026-11-09** (Codex) — Added a Pass Insurance balance to Account and Spend. An unused purchase survives class-date changes and settlement in its class market. The live pass and any payout commit together. Settlement records full reserves for unused passes before calculating dividends. The workflow regression covers redemption from a settled offer on a later date, payout rollback, and one-time use.

- **2026-11-09** (Codex) — Fixed a Pass Insurance crash caused by parsing a blank sales deadline. Sales now follow the market status, including for older offers with a stored deadline. The policy and token debit commit together. Expanded the SQLite workflow regression to render the student form, retry a rejected debit, pay the first live pass while sales are open, and verify duplicate protection and settlement. Run the manual staging rehearsal before production promotion.
- **2026-11-09** (Codex) — Moved Risk & Insurance's instructor **View as student** selector and stop action from the always-visible title card into **Settings**. Settings remains available to the authenticated instructor during student view, opens the selected student's Play surface, and locks round lifecycle controls until the instructor stops viewing. The existing course/section validation and player identity boundary are unchanged. The focused Risk & Insurance workflow regression now renders Settings before, during, and after impersonation; parser, focused regression, and all 34 Docker publication steps pass in local image `cc00ffa88f63`. No staging or production environment was changed.
- **2026-11-09** (Codex) — Added **Refresh dates from assignment portal** to Settings → Spending Options → Assignment Extensions. It imports PS4/PS5 (and future mapped assignments) from the Worker’s due/solutions/self-grading schedule instead of requiring manual dates, without making a risky remote request at app startup.
- **2026-11-09** (Codex) — Made extension checkout atomic: token debit and local purchase are now one SQLite transaction, so an insert failure rolls back the debit and is surfaced to the student. Added a focused PS4/PS5 rollback regression to Docker publication gates. Startup now repairs only numbered products named “Corrections” to `self_grading`; the original PS1–PS3 problem-set products remain `submission`.
- **2026-11-09** (Codex) — Repaired extension-refund persistence. The old direct-refund handler moved a purchase to `processing` and then checked for its old status, so it could leave an already credited refund permanently stranded. Instructor approval likewise rejected the valid `requested` state. Refunds now claim eligible states atomically, finalize only from `processing`, treat revoked remote entitlements as refunded, retry safe failed revocations, and recover only old processing rows backed by a matching immutable token-ledger refund. Added a scratch-SQLite workflow regression and Docker gate.

- **2026-11-09** (Codex) — Added idempotent default extension products for PS4–PS6: each has a submission product and a separate corrections/self-grading product, preserving existing dates and Worker mappings. Verified the deployed Worker routes `econ342-2026-ps04` and `econ342-2026-ps05`; PS6 currently returns 404, so its two preconfigured products remain inactive until the matching Worker assignment is published and the instructor enables them. Added a scratch-SQLite migration regression to the Docker publication gate. Parser, focused migration test, and Class Job Market smoke test pass; Docker build remains the final local publication check.

- **2026-11-07** (Codex) — Decluttered the student Account tab into five obvious native accordions: **Needs your attention** (open by default), **Jobs**, **Tokens**, **Grades & feedback**, and **Profile**. Replaced the horizontal problem-set deadline/solutions table with vertical task cards backed by the assignment portal’s actual PDF and final self-grading states: PDF receipt advances the card to **Finish self-grading**, and final submission removes it without waiting for a grade import. A server-only refresh reuses the private Worker review API; outages retain the conservative recorded-grade fallback and never hide unresolved work. Added a direct Account-to-Assignments link, preserved every prior output/action exactly once, and made fractional token history amounts visible. The focused regression exercises helpers plus the exact rendered student workflow against disposable SQLite and mocked Worker responses. Local image `8bcf808ef995` passed all 28 Docker publication gates; the exact image returned HTTP 200 on isolated localhost staging and passed the in-container student Account workflow with clean application logs. No production containers or data were changed.

- **2026-11-06** (Codex) — Replaced the legacy in-memory Clubs & Insurance prototype with the persistent **Risk & Insurance** activity at the existing `/club-insurance-game/` route. Instructors can run proportional-balance-loss and fixed-token-loss rounds, post full-insurance premiums, settle independent bad-state draws against real tokens, and reveal aggregate purchase rates by endowment band, an asset-ignoring risk-premium rank, and implied CARA/CRRA parameters; individual choices and estimates remain instructor-only. Integrated the activity with Class Job Market identity, environments, active-game navigation, and deep links, and added a seeded end-to-end instructor/student settlement regression. Local image `3da5aa5e62e3` passed all 27 Docker publication gates; the exact image returned HTTP 200 for both the hub and game on isolated localhost staging, and its in-container open/purchase/close/settle/reveal test passed against a disposable shared database. No production containers or data were changed.

- **2026-11-06** (Codex) — Allowed student-entered Candidate Question Fund, Shared Pot, and Club Choice contributions in 0.01-token increments, including exact spend-down of fractional balances. Kept wages, fixed prices, instructor controls, and Bonus Pot payout rounding unchanged. Added a focused source-and-helper regression and Docker build gate. Local image `45ead85f1e7e` passed every publication gate and an isolated shared-database staging smoke returned HTTP 200 for both Class Job Market and Bonus Pot; the in-container precision contract passed.

- **2026-11-06** (Codex) — Added dated Pass Insurance to Class Job Market without changing the standing job-bid, assignment, cold-call wage, answer, board-work, absence, or live-pass routines. Students may buy one policy before class; an insured live pass pays once and redraws; settlement returns positive realized profit equally to the active scoped student roster and proposes the next pooled zero-profit premium from cumulative claim cost per policy. Premiums, claims, and dividends remain non-earning ledger entries. Added a four-class instructor run sheet, focused pricing tests, an in-memory purchase/claim/dividend workflow regression, startup schema assertions, and an immutable-image build gate. Focused insurance tests, app parsing, the Class Job Market smoke suite, Live Score Audit, assignment-wage, and game-navigation regressions pass; the broad startup suite reaches the new schema assertions but retains its documented unrelated failures. Local image `b7ed5781c124` passes every Docker publication gate.


- **2026-11-04** — Grade reweight requests are now limited to one pending request per student with both server-side validation and a SQLite trigger to stop concurrent submissions. Instructor rejection requires a student-visible note and records an idempotent token refund; Settings also now has an explicit **Turn off active game** button that clears only the selected environment’s active-game slot.

- **2026-11-04** — Sealed unrevealed game diagnostics from student/projector Results: Price War pair counts and Bonus Pot submission totals/contributions now appear only in each game’s administrator Settings diagnostic. Public results remain blank until the instructor marks the round revealed.

- **2026-11-04** — Repaired stale demo-sandbox compatibility for Bonus Pot Club Choice: bootstrap now migrates the shared game tables and columns used by submissions and snapshots. The Club Choice projector also renders a stable empty-results table instead of failing when a revealed round has no recorded entries.

- **2026-11-04** (Codex) — Removed the retired Prisoner’s Dilemma scale and payoff-matrix controls from Bonus Pot Settings. Its parameter save now updates only the Bonus Pot multiplier and contribution cap; legacy PD columns remain untouched for historical compatibility.

- **2026-11-04** (Codex) — Fixed the revealed Club Choice projector failure: its aggregate-results helper treated multi-student submission columns as scalar values, causing the revealed-only render error. It now normalizes full vectors for club, contribution, and entry-cost fields; the focused Bonus Pot regression covers Open, Commitment, and Exit entries in the same revealed round.

- **2026-11-04** (Codex) — Replaced the URL-based sandbox switch with a normal **DEMO 101** course and S01/S02 demo roster. Existing super-admins select it in the ordinary Class / section picker; `demo-instructor` / `admin123` is a course admin for **DEMO 101 only**, while demo students use their own accounts. This preserves ordinary course-scoped interactions without granting the demo instructor access to any live course.

- **2026-11-04** (Codex) — Repaired the isolated sandbox platform: bootstrap now gives the sandbox instructor its required super-admin role and assigns every sandbox account to the Demo course/section environments, so selecting **DEMO 101** exposes the normal instructor Settings workflow. The container entrypoint now forwards `DEMO_MODE` into Shiny’s R environment, ensuring the dedicated demo service routes Class Job Market and game apps to `*-demo.sqlite`, never the live database. The sandbox bootstrap regression verifies the role and all Demo environments.

- **2026-11-04** (Codex) — Clarified Club Choice labels in Bonus Pot: each club radio option now states its current multiplier, including the Commitment Club multiplier beside its membership cost; Exit now reads **“no loss, no gain.”**

- **2026-11-04** (Codex) — Price War’s student surface now uses explicit **High**, **Low**, and **Withdraw** buttons. It displays the authenticated player’s saved choice (or that they have not yet played), permits changing or withdrawing only while the scoped round is open, and keeps that player-specific refresh independent of classmates’ simultaneous submissions. The scratch-SQLite workflow regression now verifies saved-choice status and withdrawal.

- **2026-11-04** (Codex) — Embedded Price War now takes its selected course/section from Class Job Market and suppresses its standalone banner/switcher there. The active-panel iframe forwards the existing admin impersonation target as a validated student-player context. Settings now shows an instructor-only, pre-reveal diagnostic with each saved entry, HH/HL/LH/LL counts, and unpaired-entry count; the workflow regression asserts that diagnostic after two student submissions.

- **2026-11-04** (Codex) — Rebuilt Price War’s reactive boundaries to match Bonus Pot: the Play form listens only to round/status changes, Results alone polls submissions, and Settings is a separate admin surface. Added a scratch-SQLite workflow fixture covering two simultaneous student submissions plus an instructor setting update.

- **2026-11-04** (Codex) — Added the Classroom Economy header to Price War, with the authenticated user and a scoped class/section picker matching the Bonus Pot pattern. The picker exposes only environments authorized for that user and refreshes the selected game state.

- **2026-11-04** (Codex) — Enforced the Grade Reweight percentage cap as a cumulative allowance across pending and approved category/assignment requests, with remaining allowance shown to students and server-side validation for stale forms. Centralized class-job reveal filtering by class date, section, and start/end timing so selected Start, End, and All reveal groups are independent. Extended the Class Job Market SQLite smoke fixture for both regressions; smoke test and parser check pass.

- **2026-11-04** (Codex) — Preserved the selected Price War tab across its live refreshes, so instructors can remain on Results or Settings while submission and status polling continues.

- **2026-11-04** (Codex) — Added an executable Price War pair-count regression for HH, HL, LH, and LL results, including an unpaired submission that must be excluded until matched.

- **2026-11-04** (Codex) — Restored Price War’s classroom layout: all users have separate Play and aggregate Results tabs, while the round configuration and payout controls are behind an admin-only Settings tab. Results report completed HH, HL, LH, and LL pair counts without exposing student identities.

- **2026-11-04** (Codex) — Made direct Price War entry use the shared Bonus Pot/Class Job Market login contract: Google sign-in returns to Price War, password sign-in creates the same 14-day `arcade_token` session cookie, and either route makes the user signed in across the classroom apps.

- **2026-11-04** (Codex) — Restored Price War’s Class Job Market single sign-on: the standalone app now sends the shared `arcade_token` cookie to its server and validates it as `auth_cookie`, matching the Bonus Pot contract. Its round-save handler now persists to the selected environment instead of nonexistent form fields.

- **2026-11-04** (Codex) — Updated the critical Bonus Pot regression fixture after the control-surface consolidation: it now requires Settings to direct instructors to `/bonus-pot/` and rejects the retired duplicate lifecycle form. This restores the Docker/GitHub build gate while retaining the single-source setup design.

- **2026-11-03** (Codex) — Consolidated Bonus Pot administration into its game panel. Class Job Market Settings now retains only the active-game selector and links instructors to Bonus Pot for round setup, lifecycle, and Club Choice rules, preventing the formerly divergent duplicate forms from overwriting each other.

- **2026-11-03** (Codex) — Repaired Price War startup: its SQLite wrappers passed an empty parameter list to statements with no placeholders, which made initialization exit before the UI rendered. The wrappers now omit parameters when none are supplied; direct local app startup and the focused navigation regression pass.

- **2026-11-03** (Codex) — Added the Club Choice Bonus Pot mode: open/commitment/exit selection, private balance validation, optional commitment minimum, contribution-plus-membership debit, close-time rule snapshots, separate club pooling/payouts, and an aggregate revealed comparison. Existing shared-pot tests continue to pass.

- **2026-11-03** (Codex) — Fully detached Price War from the unused Bonus Pot/legacy coordination state. `/price-war/` now owns course-section-round keyed round, submission, and payout tables, including per-student payout idempotency; it keeps the shared authentication and token ledger only. Class Job Market no longer changes `olig_settings` when activating Price War and directs setup/tracking to the standalone route. Focused navigation, parser, Bonus Pot-unification, and public-good payout checks pass.

- **2026-11-03** (Codex) — Completed the coordination-game split. Added a deployable `/price-war/` entry point that runs the shared player in Price War mode, while `/bonus-pot/` is constrained to Bonus Pot. Games & Demos now provides direct **Open game** links for inactive `Either/or` cards; activation remains only for projecting/running the shared live round in Active Now. Added Price War to the strict Class Job Market post-login allowlist, replaced the duplicate standalone Prisoner's Dilemma catalog card with Price War, and made the active slot iframe the new route. Added `tests/critical-game-navigation.R`, updated the existing mode-aware login assertion, and made Docker parse/test the new app. Parser checks plus focused navigation, Bonus Pot unification, and public-good payout tests pass; local image `sha256:0d42e906ea1eda728df739bfadebc786d094ee2133a5c3f84d83d843325def40` builds successfully. Production/staging remains a separate deployment step.

- **2026-11-03** (Codex) — Renamed the live Bonus Pot module to `/bonus-pot/` and updated the Class Job Market iframe, shared-login return allowlists, demo links, Docker parse gates, focused tests, documentation, and Public Economics/Religion lecture sources. `/coordination-games/` is now a compatibility-only redirect to `/bonus-pot/`; it does not own state. Focused R payout/privacy/reset/unification tests, all three app parser checks, and the Demo Kit OAuth return-path test pass. Public Economics lecture rendering is verified. Immutable image `4232dccc80a7ab76546601c800b4fe17917cb350` was staged successfully: root and `/bonus-pot/` returned HTTP 200, `/coordination-games/` served the redirect script, both route apps parsed in-container, and the published-image Bonus Pot payout/unification fixtures passed.

- **2026-11-02** (Codex) — Fixed standalone Coordination Games admin environment switching. The form now shows an explicit Active Course selector, restricts Active Section to authorized sections in that course, validates the selected pair rather than stale hidden session state, and activates that pair only after a successful save. Added a regression guard to the focused Bonus Pot test. Focused Bonus Pot and admin-role tests plus an app parser check pass. Published image `2192943bdf0760dce7a9dc8d090e392c65600f65` was staged successfully: healthy container, HTTP 200, seeded database, in-container app parse, and focused Bonus Pot regression all pass.
- **2026-11-02** (Codex) — Corrected the standalone Coordination Games denominator radio label: the first choice now renders the actual section-size label (for example, `Section class size (24 enrolled)`) rather than the internal variable name `cs_radio_lbl`. Added a regression assertion. The published image `6a3b44b6a13be96d614c9d1dd19ef5c7c4b6f0cd` was staged successfully: healthy container, HTTP 200, Bonus Pot payout fixture, and label-source verification all pass.

- **2026-11-02** (Codex) — Added an opt-in Bonus Pot denominator mode, **submits at least**, with an instructor-entered token threshold. Only qualifying submitters receive the divided multiplied pot; below-threshold submissions remain valid and still contribute to the pot. The legacy enrolled-section and all-submitter modes retain their prior payout rules. Added idempotent SQLite migration fields, synchronized both instructor control surfaces, and extended `tests/bonus-pot-public-good.R` to verify threshold payout and the unchanged enrolled-section result. Focused fixtures, app parsing, and the Class Job Market smoke test pass. The published SHA was staged in an isolated container, with HTTP 200, healthy container state, the published-image payout fixture, and migration-column verification all passing. Production promotion awaits Reclaim SSH public-key access.

- **2026-10-27** — Aligned Bonus Pot with the public-good game used in ECON 160: when the enrolled-section denominator is selected, the multiplied pot is now paid to every active, non-admin, non-demo student in that section—including zero contributors. The fallback remains submitter-only when no enrolled roster is available. Added `tests/bonus-pot-public-good.R`, which verifies that one contributor and two zero-contributors each receive the same (1.5\times2/3=1) token share; the Docker build runs it.

- **2026-10-27** — Replaced boolean-only administrator state in Class Job Market with durable role assignments. Legacy and `ADMIN_EMAILS` administrators migrate to `super_admin`; `course_admin` and `section_admin` assignments limit the signed-in administrator’s course/section picker and roster workflows. Super-admins can grant roles in Settings → Students or import `admin_role` in a CSV; imports never overwrite an existing super-admin account. Added `tests/admin-roles.R`, which verifies legacy migration, scoped grants, compatibility synchronization, multiple roles, and protection of the final super-admin. That fixture, app parsing, and the collective-action fixture pass. The broader Job Market smoke fixture currently has a pre-existing mismatch at its volunteer-clearing-wage assertion: the current implementation deliberately returns the frozen cold-call wage/default instead of the older category-bid rule; this role-only diff does not touch that code path.

- **2026-10-27** — Confirmed that existing student rosters, draws, game denominators, Flex funding, and bulk awards already filter `is_admin=0`. Closed the legacy embedded-game loophole: admins now see a management message and server-side submission handlers reject their Bonus Pot, Prisoner’s Dilemma, and Price War choices. The new Collective Action engine freezes a course/section roster from the same active/non-demo/non-admin predicate by default; its focused SQLite fixture verifies that an instructor and an outside-course student are excluded.

- **2026-10-27** — Added a Collective Action prototype engine beside the legacy Bonus Pot. It creates course/section-scoped sessions and rounds, freezes a round roster, supports linear and threshold mechanisms, uses one UPSERT-backed choice per student, and settles immutable outcomes and roster-wide payouts. `tests/collective-action-prototype.R` covers revised choices, a linear payout, a threshold unlock, and post-lock rejection. The prototype has no student/instructor UI or deployment approval yet.


- **2026-10-26** — Added `tests/critical-live-score-audit.R`, a SQLite fixture with unresolved Oct. 7 and Oct. 12 assignment scores in a selected section, plus a committed control event and an out-of-scope record. The Dockerfile now runs it during image build, so a bad cross-date audit query blocks GHCR publication.

- **2026-10-26** — Diagnosed Live Score Audit visibility across dates. The audit query had removed its round placeholder but still passed an empty parameter list, which the DB helper swallowed as an empty result. Restored a no-parameter query and aligned Commit all/Clear pending with the displayed cross-date, selected-scope queue. Added a source-level regression assertion; broader fixture coverage is now required by the non-regression protocol.

- **2026-10-26** (Codex) - Added individual Activate/Deactivate controls and Exam-tag batch Activate all/Deactivate all controls to Flex Questions. The admin table now includes inactive questions for restoration and editing, while student funding continues to use only active candidates. R parsing, diff checks, and a disposable SQLite activation test pass.
- **2026-10-25** (Codex) - Repaired the Review Quiz Admin empty-session state: before any student submits an answer, the Review Sprint payout summary now displays zero correct responses instead of attempting to total an empty vector and failing the Admin render.

- **2026-10-25** (Codex) - Made Review Quiz use the Class Job Market gateway rather than a second credential screen. Expanded the OAuth relay’s strict return-path allowlist to include Review Quiz, while retaining the existing cold-call route and rejection of external/unrecognized paths. Added return handling for Google, password, and shared-cookie Job Market sign-in, and covered the allowlist with the demo-kit test suite.

- **2026-10-25** (Codex) - Started the immutable `661d153` image on the isolated staging port, seeded its separate database, confirmed HTTP health and app parsing, confirmed the Review Quiz auth handoff is served as executable JavaScript, and ran the payout/session regression against the staged database.

- **2026-10-23** (Codex) - Replaced the Review Quiz credential form with Class Job Market single sign-on: a valid existing shared session logs the student into the quiz automatically, while an unauthenticated student is sent to Class Job Market to sign in. Added an isolated lookup regression to the Review Sprint payout smoke test.

- **2026-10-23** (Codex) - Made Token Admin individual adjustments accept quarter-token increments and display fractional awards accurately. Added a selected-student earned-token award, so a verified three-person Learning Under Noise Taboo crew can be credited in one action rather than three.

- **2026-10-23** (Codex) - Added the Review Sprint payout bridge to `apps/review-quiz`: persistent quiz-session keys, a preview-and-confirm instructor release, auditable payout rows, and shared-wallet credits for correct responses. A session cannot be paid twice, and reset/new-bank actions advance to a fresh session. Added an isolated SQLite smoke test covering score calculation, ledger write-back, zero-score audit rows, and duplicate-release prevention; made the release transaction use the sandbox database in demo mode.

- **2026-10-19** (Codex, `feature/lightweight-js-apps`) - Implemented the
  first isolated lightweight static pilots: browser-only Tax Incidence and
  Airplane Production tools, a minimal Cloudflare Worker asset scaffold and
  health route, pure-logic/state/CSV/page tests, and a local Worker smoke
  check. The preview has no production hostname or Cloudflare deployment, and
  does not access the Shiny database or course records.

- **2026-10-19** (Codex, `feature/lightweight-js-apps`) - Created an isolated
  lightweight-apps planning branch and added `LIGHTWEIGHT_APPS_PLAN.md`. The
  plan follows the existing Cloudflare audit: plain JavaScript/TypeScript for
  deterministic browser tools, Durable Objects for anonymous temporary rooms,
  and no migration or synchronization of the authoritative Shiny course
  database until separately decided.

- **2026-10-16** (Codex) - Changed assessment reveal behavior so student Gradebook remains visible: unrevealed linked items are excluded from the displayed calculation until revealed. Also made Account → Pending assignments exclude active problem sets once the student has a recorded grade for the matching gradebook item. App parsing and diff checks pass.
- **2026-10-16** (Codex) - Added a per-import post-upload gradebook-item selector and Save link control in Assessment display settings. It repairs legacy imports that lack a stored link, enabling the reveal gate to withhold the appropriate overall-grade effect without touching grades. App parsing and diff checks pass.
- **2026-10-16** (Codex) - Added post-import Assessment display settings in the Gradebook panel. Each import in the active class/section scope can now toggle between immediate display and required reveal without altering summary values or gradebook rows; enabling the gate resets prior reveals. App parsing and diff checks pass.
- **2026-10-16** (Codex) - Added the per-assessment “students must click Reveal grade” import option. A locked assessment shows only a Reveal button; its linked course-grade breakdown is also withheld until the student reveals it. Reveals persist per student and assessment. R parsing and a disposable SQLite reveal-flow check pass.
- **2026-10-16** (Codex) - Put each student’s final assessment grade behind a closed “Reveal grade” control; score-detail expansion remains a separate action.
- **2026-10-16** (Codex) - Restyled the student assessment-detail disclosure as a bordered “Show score details” control so its clickability is obvious.
- **2026-10-16** (Codex) - Added assessment-summary final-grade write-back controls: an explicit item dropdown, exact-name matching, and a deliberate new-item path. The importer now writes mapped final scores, maximums, and percentages to the selected gradebook item and protects them as manual imports.
- **2026-10-16** (Codex) - Made `overall_exam_note` a first-class text mapping in the assessment-summary importer. It auto-selects the matching column in a midterm summary and appears as individual feedback on the corresponding student Account card.
- **2026-10-16** (Codex) - Added an optional assessment-wide note field to the mapped summary importer. It is independent of the cap-adjustment note and appears to students before the collapsed score-detail table.
- **2026-10-16** (Codex) - Added a section-scoped mapped assessment-summary importer to Class Job Market. It accepts CSV/XLSX, auto-suggests midterm-summary columns, supports arbitrary additional subpart columns, safely skips unmatched roster rows, persists an optional cap-adjustment note, and shows each student’s final grade at a glance with details collapsed in Account. App parsing and diff checks pass; existing smoke/startup suites retain unrelated pre-existing failures.
- **2026-10-14** (Codex) - Repaired the slide-embedded cold-call login after the Google OAuth migration: the sign-in button now leaves the iframe, nginx forwards the requested return path, the relay stores a validated return path and restores the compact `view=cold-call-slide` panel after authentication, and roster matching is case-insensitive.
- **2026-10-14** (Codex) - Removed username interpolation from class-job-market tiebreak SQL: all user-id lists now use bound SQLite placeholders. Added Shiny proxy request-size and browser-response protections that preserve normal Shiny WebSockets and slide embeds. The app parses cleanly; the existing smoke test still stops at its volunteer-clearing-wage assertion.
- **2026-10-07** (Codex) - Fixed the first-load Policy Rubrics panel crash:
  an ungraded team now supplies an explicit empty score data frame before the
  criterion cards render. Expanded the server test to render the real Settings
  panel before exercising draft, release, and gradebook write-back.

- **2026-10-07** (Codex) - Added interactive instructor grading for the policy
  presentation, progress/revision report, and written brief. Rubrics support
  editable five-level anchors, criterion and overall feedback, private drafts,
  released team snapshots, student Account delivery, and optional gradebook
  write-back. Added startup/scoring assertions, a server-level
  draft/release/write-back test, and a manual QA script. The container run
  passed all new coverage; two unrelated pre-existing startup expectations
  remain failing.

- **2026-10-05** (Codex) - Added topic and draw-probability metadata to Flex Questions, exposed 75/50/25 percent chances to students and admins, and extended private CSV import validation and startup schema tests. The question text remains in the private PubEcon repository rather than the public app repository.

- **2026-10-02** (Codex) - Added persistent course/section scopes with one-, many-, and explicit-all selection; per-scope active job rounds; scoped tracker/draw/redraw/audit rosters; scoped roster, token, gradebook, public-good, coordination-game tracker, and export defaults; course-specific Flex banks; and scope-specific Flex formulas, contributions, thresholds, and reveals. Legacy blank scope settings now select the first actual course and section instead of silently including everyone.

- **2026-10-02** (Codex) - Rebuilt Flex Questions as the Candidate Question
  Fund: added shared contribution and unlock state, class-wide progress/reveals,
  token-ledger debits, instructor contribution exports, and immediate refreshes.
  Settings now accepts either comma-separated thresholds or formulas in q and N,
  with an eight-question live preview. Added schema and pricing regression
  assertions; base-R checks confirmed the convex example produces 20, 25, 40,
  and 65 tokens at N=20.

- **2026-10-02** (Codex) - Made assignment-time wages authoritative in random and point-allocation modes, keeping clearing prices exclusive to wage bidding. Changed Add Assignment Back into a normal selected-date repair that always refreshes Today and job-pool counts. Expanded Last Class Jobs Still Pending from one prior session to every revealed overdue assignment and added its indexed class date to the table.

- **2026-10-01** (Codex) - Connected extension purchases to the generic
  Cloudflare assignment API. Added per-problem-set Cloudflare assignment and
  extension-target mapping, persisted sync status/errors, automatic sync after
  purchase, an admin purchases table with student/user ids and retry controls,
  CSV round-tripping for the new fields, server-only credential handling, and
  focused unit/startup coverage. Failed or unconfigured syncs do not reverse or
  duplicate the token purchase and remain visible for safe retry.

- **2026-09-30** (Codex) - Replaced instructor-facing rounds with date-based Job Market Controls. Selecting a new class date carries job posts and standing bids forward while preserving dated history. Added immutable draw-time wage snapshots for every active post, including volunteer and cold-call wages; both main-job and cold-call Draw close bidding until the configured reopen time (or manual reopen), while Open now remains an explicit override.

- **2026-09-30** (Codex) - Scoped Job Market bid polling to the logged-in student so one student saving wage bids cannot rebuild classmates' dynamic forms and replace their unsaved entries with defaults or zeroes.

- **2026-09-30** (Codex) - Made the Active Lecture selector switch immediately instead of requiring a separate, easily missed button. Random assignment now forces bidding closed on create, update, and startup reconciliation while preserving existing bids for a later switch back. Fixed Live Tracker cache invalidation so changes to a lecture's assignment mode immediately replace its prior wage- or point-bidding display and drive the next draw. Reconciled browser-restored lecture selections on initialization so the selector and active lecture details cannot point at different lecture IDs.

- **2026-09-29** (Codex) - Added per-lecture controls for allowing multiple
  regular jobs and choosing pay-as-bid or uniform reverse-second-price wage
  allocation. Applied the multiplicity rule across wage, point, and random
  draws; kept cold calls independent; made auction-assigned wages authoritative
  through scoring; and carried both settings into newly created lectures.

- **2026-09-29** (Codex) - Migrated assignment uniqueness from one row
  per student/lecture to one row per student/job/lecture, updated random, wage,
  and point allocators plus imports/redraws/student views for multiple jobs, and
  added editable clearing order to current posts and reusable templates.

- **2026-09-29** (Codex) - Removed existing regular-job assignees from the
  timed-draw exclusion only for during-class cold calls, kept start/end job
  exclusivity, and added regression coverage for the timing-specific rule.

- **2026-09-29** (Codex) - Added an Active Lecture selector to Round Setup,
  routed Today, Job Market, Live Tracker, Jobs, draws, scoring, imports, and
  reveal actions through the selected lecture, and blocked switches while a
  draw preview or uncommitted live scores exist.


- **2026-09-28** (Codex) - Added a reveal-aware Last Class Jobs section
  to Today for unfinished non-volunteer assignments from the immediately prior
  round. Today now distinguishes the newest round from carryover work, while
  Live Tracker retains access to the pending assignment round.

- **2026-09-28** (Codex) - Fixed wage bidding to render and save one minimum-
  wage submission for every active job post, calculate draws and clearing wages
  from those post-specific bids, preserve legacy category bids as a fallback,
  and added fresh/legacy schema plus same-category per-job regression coverage.

- **2026-09-28** (Codex) - Replaced the misleading bid-open checkbox with
  Open now / Open on schedule / Closed states. Open now now bypasses expired or
  future hours and the recurring class lock in both rendered forms and
  server-side wage/point submission handlers; existing value `1` rounds map
  directly to the manual override.

- **2026-09-28** (Codex) - Repaired the deployed sandbox upgrade regression:
  legacy job tables now gain the current category, round, post, template, bid,
  and assignment columns before fake-job seeding. Added an old-schema
  reproduction that verifies fake jobs plus the actual Add Job Type and Add Job
  Post writes, without deleting existing sandbox records.

- **2026-09-28** (Codex) - Added a non-destructive, one-time demo job-market
  seed with four fake bidding categories/posts, an open ten-ticket practice
  round, DEMO 101 rosters, and regressions proving later sessions neither
  duplicate the round nor erase a submitted rehearsal bid.

- **2026-09-28** (Codex) - Added per-round manual bidding enable/pause controls
  and exact opening/closing hours, made wage and point saves enforce them,
  refreshed open student sessions after round edits, preserved legacy date-only
  windows, and added schema/time-window regressions.

- **2026-09-28** (Codex) - Added a persistent class-announcement editor to App
  Settings and a student-facing announcement card on Today, including blank-to-
  clear behavior, live polling, a length guard, and startup/source regressions.

- **2026-09-25** (Codex) - Launch-hardened point bidding: fixed cross-section
  assignments, removed volunteer/during-only categories from the point form,
  enforced mode/date/budget rules server-side, prevented failed draws from
  clearing prior assignments, repaired a missing catalog-seed SQL parameter,
  and made shared helpers testable in isolated app environments. Expanded the
  scratch-DB regression test; all 210 unit assertions and the market smoke test
  pass.

- **2026-09-24** (Codex) - Migrated Demo Kit direct OpenAI traffic to the
  Responses API with GPT-6 Luna/Sol workload routing, typed streaming and
  output parsing, environment overrides, updated UI copy, and Node contract
  tests. Migrated the secondary R generator to GPT-6 and retained OpenRouter
  on its existing Chat Completions contract.

- **2026-09-24** (Codex) - Added a case-insensitive unique grade key, startup
  cleanup that keeps the newest duplicate, CSV upserts, and a manual grade
  editor that loads and replaces an existing student-assignment grade.

- **2026-09-23** (Codex) - Replaced the incompatible wide blank gradebook
  download with an upload-ready long-form CSV containing prefilled user IDs,
  assignment names, and maximum scores. Added an on-screen column rubric and
  made imports ignore untouched rows, validate percentages, and honor the
  upload-panel week tag when a row leaves week_tag blank.

- **2026-09-23** (Codex) - Stabilized Live Tracker class/section selection,
  filtered demo identities from its pickers, restored a persistent
  start/end/all Reveal/Hide toggle, and added a section-selection prompt when
  Reveal is clicked without an active section.

- **2026-09-23** (Codex) - Moved Your Jobs to a prominent Account panel above
  balances and profile content, moved Grade Breakdown to the bottom, added the
  explicit "No assigned job." Today state, and removed during-class cold-call
  assignments from Today's job boxes.

- **2026-09-23** (Codex) - Expanded Account → Job History to 20 assignments
  with round/date context, status badges, pending-review states, and earned or
  potential token values. Connected Account to the assignment poll so new draws
  and scores appear automatically, and added status-model regression coverage.

- **2026-09-21** (Codex) - Removed arbitrary mid-word button wrapping, gave the
  Live Tracker Clear/Release slot the unused width beside Reveal/Hide, replaced
  repeated volunteer outcomes with large S/T/M buttons and a visible key,
  standardized file inputs on a nonbreaking Browse label, and restored spacing
  between checkbox controls and their labels. Updated responsive assertions.


- **2026-09-21** (Codex) - Enabled Shiny's supported automatic new-session
  reconnection for class-job-market. Phones can now recover after their browser
  suspends the WebSocket without a manual page reload; the existing login cookie
  restores the instructor account and persisted live-score records remain
  available. Added a startup regression assertion for reconnect enablement.

- **2026-09-21** (Codex) - Reflowed the enlarged class-job-market controls on a
  wider desktop canvas with tighter phone gutters, wrapping button groups and
  modal actions, stacked phone launch cards, and flexible bid inputs. Shortened
  crowded action labels while preserving context and tooltips, and added static
  regression assertions for the responsive width and wrapping rules.

- **2026-09-21** (Codex) - Increased the class-job-market default text scale,
  repaired and exposed the persistent text-size slider on phones, enlarged
  buttons and form fields to accessible touch targets, and increased dense
  mobile table text. Preserved compact projector styling and added static
  regression assertions for the accessibility rules.

- **2026-09-21** (Codex) - Added a prefilled manual policy-group editor to
  Settings → Students. Instructors can select one student and update the team,
  presentation date, course unit, interests, assigned rank, and allocation
  seed; the student Account profile refreshes immediately. Manual edits and CSV
  imports now share one tested upsert path.

- **2026-09-21** (Codex) - Replaced fixed extension options with a validated
  convex pricing formula, student hours slider, configurable shortcut buttons,
  and live balance preview. Added assignment edit controls, active-state and
  deadline/solutions-date maintenance, unlimited assignment visibility, and a
  downloadable CSV bulk upsert workflow with row-level validation. Added
  startup coverage for settings defaults and representative convex prices.

- **2026-09-21** (Codex) - Fixed locked demo logins by changing sandbox user
  seeding from insert-only to an idempotent credential reset, then repaired a
  deployed-only failure where an older sandbox `users` table lacked columns
  selected by the current login path. Bootstrap now migrates those columns
  before resetting and verifies Alice and instructor credentials.

- **2026-09-21** (Codex) - Made Today and job-pool fill counts show only
  unfinished assignments and refresh immediately when an outcome is queued.
  Added a work date and opt-in Today visibility to Add Assignment Back so
  historical corrections do not clutter the current class view.

- **2026-09-17** (Codex) - Added a persistent Show help / Hide help switch and
  concise tutorial sequences for Today, Job Market, Live Tracker, and Settings.
  Help visibility is stored in browser local storage and remains responsive on
  phone-sized instructor screens.

- **2026-09-14** (Codex) - Replaced least-called-first cold-call selection
  with uniform random draws with replacement. Added round-specific absence
  tracking plus Absent & Redraw controls in both tracker and slide views, and
  connected assignment-redraw absences to the same exclusion list.

- **2026-09-14** (Codex) - Added optional quick descriptions to job posts and
  templates, including add/edit forms and round-to-round copying. Student
  assignment, revealed-job, and job-pool views now show those instructions on
  click without expanding every card by default.

- **2026-09-14** (Codex) - Consolidated assignment visibility into a stable
  Start/End/All selector and one reveal/hide toggle. Preserved the selection
  across tracker refreshes, made All update both timing groups, and removed the
  legacy global override that revealed every section and timing at once.

- **2026-09-14** (Codex) - Fixed end-of-class draws so note-taking and other
  end-timed jobs remain indexed to the lecture just completed instead of
  silently creating and attaching themselves to the next round. Added a smoke
  regression check and clarified the draw confirmation.

- **2026-09-13** (Codex) - Reproduced production persistence with a submit,
  full reload, and separate display session. Removed the misleading one-row-
  per-browser behavior so successive submissions now append and remain visible
  instead of silently replacing the browser's previous answer.

- **2026-09-13** (Codex) - Fixed the live poll erasing in-progress answers by
  separating metadata/form invalidation from result polling. Added a compact
  Clear responses control with modal password confirmation, and passed a real
  browser test covering five seconds of typing, submission, and clearing.
  Also propagated `SHINY_PASSWORD` and `LIVE_POLL_BASE_URL` into Shiny worker
  environments; Shiny Server's login worker otherwise discarded both variables.

- **2026-09-13** (Codex) - Added a scrollbar-free `display=1` projection mode
  for the live word cloud and changed generated Quarto iframe snippets to use
  it. The exact container passed its smoke test and a 720-by-420 browser check
  with content height equal to viewport height.

- **2026-09-13** (Codex) - Generalized the slide word cloud into a reusable
  poll manager. Added persistent question definitions, URL routing, instructor
  create/edit/open/close controls, per-question clearing, generated embed URLs,
  and multi-poll isolation tests.

- **2026-09-13** (Codex) - Added apps/live-wordcloud, a slide-sized
  dependency-light response form and collision-free flex word cloud. Added
  response normalization, idempotent submission keys, SQLite persistence, live
  three-second refresh, password-protected clearing, and a smoke test covering
  validation, aggregation, and response replacement.

- **2026-09-09** (Codex) - Fixed the bulk importer to classify cold-call and
  voluntary job posts as repeatable score events. Multiple completed CSV rows
  for one student now enter Audit independently; only regular assigned jobs
  trigger already-committed and duplicate-assignment checks.

- **2026-09-09** (Codex) - Removed cross-type student exclusion guards from
  cold calls and voluntary participation, stopped voluntary commits from
  overwriting assigned jobs, and added per-event delayed-credit tracking so
  repeated events commit and release independently.

- **2026-09-09** (Codex) - Verified that Token Admin individual adjustments
  remain available after job commit for signed balance corrections, preserve
  the locked job record, and create a separate audited ledger entry; clarified
  this workflow in the UI.

- **2026-09-09** (Codex) - Changed job wages from draw-time snapshots to
  commit-time snapshots: Today, Pending, and Audit reflect current post wages,
  while audit commit locks the final wage and award. Fixed committed-state
  checks to use the outcome rather than mistaking a token amount for a Boolean,
  so both two-token completions and zero-token misses lock correctly.

- **2026-09-09** (Codex) - Replaced half-wage rounding with the fixed
  Complete=wage, Tried=1, Missed=0 rule across live grading, bulk imports,
  voluntary jobs, and outcome previews; removed the obsolete multiplier UI.

- **2026-09-09** (Codex) - Added all currently revealed start/end job
  assignments to Today, scoped to the student's section or the instructor's
  active class/section, so the instructor can project Today instead of Live
  Tracker.

- **2026-09-09** (Codex) - Moved bulk/offline recovery into a collapsed panel
  beneath Live Score Audit and clarified that known outcomes should be imported
  as `complete`, `tried`, or `missed`; only pending work stays blank.

- **2026-09-09** (Codex) - Tightened offline and bulk job recovery so imports
  persist `user_id`; then added pasted CSV support and exact name-or-ID input
  with explicit unmatched and ambiguous-student reporting.

- **2026-09-09** (Codex) - Added pasted-list and fallback-CSV bulk job
  imports, a scoped downloadable offline sheet, exact student and job
  validation, outcome normalization, and protection for Audit and committed
  assignments.

- **2026-09-08** (Codex) - Added a policy-group assignment table, instructor
  CSV importer, and student Account-profile card showing team, presentation
  date, course unit, and group members.

- **2026-09-08** (Codex) - Rebuilt the Live Tracker flow around disjoint
  pending, volunteer-eligible, and audit panels; moved audit to the bottom,
  added explicit audit-to-pending returns and duplicate guards, and separated
  start and end assignment reveals.

- **2026-09-02** (Codex) - Removed cold-call job-post creation from the
  embedded slide workflow. Draws now queue a standalone `cold_call` score with
  an `answer` or `board` outcome and use the existing Cold Call category wage.

- **2026-08-31** (Codex) - Added an authenticated `?view=cold-call-slide`
  mode to `class-job-market` that exposes a compact cold-call draw/record
  panel for embedding in Reveal/Quarto slides while preserving the existing
  `live_score_events` write path.

- **2026-08-26** (Claude Code, branch `claude/class-job-market-simplify-szx2ai`) — Fixed settings-panel reactivity, student-poll invalidation keys, and fresh-DB migration ordering in class-job-market. Replaced the seeded job catalog with the simplified 4-category/11-template model plus a one-time data migration. Added template-level timing/voluntary/in-draw/auto-copy (carried into rounds by "Create next round"), a `during` timing with a cold-call draw filter, the recurring bid-lock schedule, the volunteer clearing-wage engine with three rules and a per-class posted-demand editor, student-facing volunteer wages, and a scratch-DB smoke test.

- **2026-11-30 (Codex)** — Removed the mistaken Review Quiz short-answer tab/uploader and its test, added rich ZIP import and instructor previews to the existing Candidate Question Fund, and added an end-to-end regression for inactive review, activation, table/graph reveal, and answer-key exclusion. The original Review Quiz payout smoke and Candidate Question Fund regression still pass.

## Next actions

Rehearse Risk & Insurance, Bonus Pot and Prisoner's Dilemma with a class on the coordinated Student Lite and Shiny release. Include two courses that use the same section label when rehearsing Bonus Pot ownership.

Release the tested grade-reweight submission, review, and optimization changes in the next coordinated Shiny and Student Lite update.

Stage the job-offer picker repair on a random-wage date with multiple jobs before promoting it.

Include the verified Active Now links and Off control in the next release, then verify the selected class scope after promotion.

Stage the final policy brief upload with the companion assignment Worker change. Verify a team upload, an instructor download, and the Google Drive folder before promoting.

Stage the release image for Cloudflare grade sync. Verify instructor corrections and automatic missing-initial-submission zeros before promotion, then confirm both in the live gradebook using Sync selected.

Verify browser archive restoration on the Candidate Question Fund release image before promoting the upload changes.

0. Stage an image and check in a browser, before promoting: Settings → Grades for two courses; the gradebook sync's result message for ECON 342; a student's balance, Account and Spend pages; the Candidate Question Fund with one exam and with two; upload the rich 12-question ZIP with activation off, inspect its table/graph and private rubric previews, activate the batch, and confirm the student reveal omits answers. Then: problem sets and extension products per course (every course sees one list today, which spring's ECON 102 and Data Science cannot share), and rosters read from enrollments. Before spring rosters are loaded, set the current term to `2027-spring`.
1. Build and stage an immutable image containing the consolidated policy-project grading workspace and the Live Tracker reveal-status line (reveal a section's start-of-class jobs and confirm the line under Draw Jobs reads "Visible to students (start of class)" while that section's students see the job), then verify the instructor's assignment view is read-only and Settings can select a team, show its members, switch among question/presentation/progress/brief, display each stored submission, and save or release feedback; also recheck Participation, item rename/weight save, reweight approval, the affected student grade, and both policy milestone dates before production promotion.
2. Define the per-course source contract for loading `course_data` from the course page or GitHub, including repository/path configuration, caching, authentication, validation, and failure behavior; then replace the duplicated policy-date defaults with that source.
3. Promote the tested PS6 extension repair on Reclaim, then check the instructor editor and that both products are available to students.
4. Stage immutable image `class-job-market-voting-lab:test` and complete an authenticated instructor/student walkthrough in the same course and section: publish roles, revise a ballot while open, confirm only submission counts are visible, close without revealing, then reveal aggregate results.
5. Rehearse the three pairwise comparisons and at least two sequential agendas with a classroom-sized roster; confirm the cycle display, agenda-dependent winners, explicit ties, projector dashboard, and strategic before/after comparison are readable from the room.
6. Promote Voting Lab only after the walkthrough and rehearsal pass; retain the recoverable archive/reset path and do not migrate or write jobs, tokens, participation/completion records, or grades.

## Questions for Kyle

- **2026-12-03 — Review Quiz leaderboard shows a score before the reveal.** In the Review Quiz Shiny app the leaderboard counts the question that is still open, so a student can switch answers and watch their own score to find the right one. The fast page's leaderboard leaves the open question out. **Answered 2026-12-03: yes; done.**

- **2026-12-03 — Which game to rebuild off Shiny first?** The fast page now shows and links the games, but each of the nine is still its own Shiny app (about 7,000 lines in all) plus Voting Lab inside the main app. Each rebuild is a separate piece of work with its own rules to move. **Answered 2026-12-03:** Price War (done), then Review Quiz (review session is Monday 7 December), then Risk & Insurance, Bonus Pot, and the session-only markets.

- **Rules file (2026-12-03):** approve the order in `RULES_EXTRACTION_PLAN.md`? Is winter break the window, with a staging rehearsal class? Should Codex hold `app.R` changes while the first step lands?

- **Enrollment IDs and the Cloudflare sync (2026-11-28).** Decisions are in `ENROLLMENT_ID_DESIGN.md`. Still needed: the repository with the Worker's code, and whether there is one Worker per course or one for all.
- **Preview gain (2026-11-26).** How much better does a student do on an exam question for having seen it beforehand? Provisionally 20 points out of 100.

- **Perk price schedule inputs (2026-11-26).** Needed to turn the pricing principle into numbers: the final exam's weight in the course grade; the rule for how a revealed question's chance of appearing declines (proposed: 0.5 x 12 / (11 + number revealed)); and the points charged per hour of extension, which sets the level of every other price.

- **Volunteer pay on random-wage dates (2026-11-26).** With one upper limit of 10 for every job, paying each volunteer the day's drawn cold-call wage puts about as many points into the class as all jobs and cold calls together. Options: a flat small volunteer wage, pay only volunteers whose bid is at or below the drawn wage, or keep the drawn wage and raise the threshold.
- **IRB form (2026-11-26).** Does the exempt determination form describe the design as it now stands (random wage from an unannounced range, three practice weeks)? If not, a new form is needed.

- **Full-credit points (2026-11-25).** How many earned points give full participation credit in spring (the gradebook's participation "max points")? The upper wage limits and the currency budget are sized from it.
- **Wage floor value (2026-11-24).** The floor is built but unset. Bids below the floor are all treated alike, so it should sit below most students' true minimum.

- **Account → "Assignments" link (2026-11-24).** It pointed at an Assignments tab that does not exist yet, so it did nothing. It now says "Policy Brief" and opens that tab. If you would rather it wait for the planned Assignments tab, say so and it can be hidden until then.
- **Fast tracker and insured cold-call passes (2026-11-24).** A cold-call pass by a student holding Pass Insurance is still sent to the main tracker so the claim is paid there. Worth moving to the fast page only if Pass Insurance is on in spring.


- Class-job experiment: under the random-wage rule, should a paid cold call be limited to students whose bid is at or below the drawn wage? As built, cold calls draw from everyone present, so a bid on those jobs does not affect who is called.
- Class-job experiment: set each Intro job's posted wage as the most you would pay for it; the random wage is drawn between 0.5 and that amount.
- Class-job experiment: what was actually paid on the dates with very high bids? An export of assignments and the token ledger would show it and give the fall market's tightness.


- Class-job experiment: what are the exemption protocol number and date, and does the exemption require a consent step?
- Class-job experiment: the baseline survey Kyle wrote is not in this repository on any branch; add it or share it so it can be matched to the preregistration.
- Class-job experiment: can the initial bid sheet at market opening be required of every student? It is the primary outcome, so missing responses cost power directly.
- Class-job experiment: where is the fall pilot database? The power simulation needs its bid dispersion.

- Should students see the posted demand k itself, or only the implied wage (current behavior)?
- For ECON 160, what should the uploaded course and section labels be (for example, `ECON 160 Fall 2026` / `Religion module`)?


## Non-regression protocol for Class Job Market

For any change to apps/class-job-market, treat current instructor and student workflows as a compatibility contract. Before implementation, record: (1) behavior that must remain unchanged, (2) requested new behavior, and (3) concrete verification cases.

Required verification:

1. Add or update a regression test for every production defect. Use a realistic SQLite fixture when state spans dates, sections, bidding modes, or historical records.
2. Test the exact workflow path, not only helper functions or startup. A swallowed database error must be surfaced by the test.
3. Run the focused regression test plus relevant smoke tests before deployment.
4. Stage the immutable image and manually verify the affected instructor and student workflow before production promotion.
5. Do not call a change resolved until the tested behavior, test command, staging image, and deployment commit are stated.

Critical invariants: unresolved assignments and pending scores remain visible and actionable across class dates; course or section scope may filter records but must not strand them; data migrations preserve historical records; and destructive actions require confirmation plus a recovery path.

- **2026-11-07** — Make Risk & Insurance Results a role-invariant anonymous market dashboard. Scope: both students and instructors see the same revealed-round overview, aggregate comparison table, and histograms for WTP, implied CARA, and implied CRRA; histograms can be split by any combination of round settings or starting-endowment band. Student-specific choices and realized outcomes remain on Play, with instructors using the existing scoped impersonation control when they need to inspect that view. Invariants: Results never contains a named or own-outcome panel, unrevealed rounds remain excluded, undefined CARA/CRRA values are omitted rather than imputed, and Settings stays instructor-only. Acceptance: an instructor and a student see the same market controls; selecting WTP/CARA/CRRA and one or more setting dimensions redraws anonymous histograms; a revealed student's net change appears on Play only. Dependency check: plots and tables consume the same `all_revealed_analytics()` rows. Verification: expanded `tests/risk-insurance-game.R`, parser checks, and the full Docker suite pass in local image `0114924c4ab9`.
- **2026-11-07** — Authorized instructors can switch or turn off the selected environment's active game directly from Games & Demos. Scope: this adds a second control surface for the existing scoped active-game value; it does not move game setup, settlement, or round data out of their existing controls. Invariants: students and impersonated views cannot mutate the active game; Settings → Game Controls remains functional; switching affects only the selected class/section scope; and clearing preserves game records. Acceptance: selecting a game on Games & Demos persists it and displays Active Now, while selecting No active game clears the scoped value and removes the active-game window entirely. Dependency check: both controls call one validated activation function and use the same `scope_arcade_state` record. Verification: `Rscript --vanilla tests/critical-games-page-activation.R`, existing game-navigation and authorization regressions, parser check, and full image build before deployment.
- **2026-11-07** — Risk & Insurance now supports in-game instructor impersonation and configurable revealed-results comparisons. Scope: an authorized instructor can view/stop viewing as any active student in the selected environment; revealed results can be selected by round and grouped by round, loss rule, loss size, bad-state probability, premium rate, real-balance application, and starting-endowment band. Invariants: impersonation cannot cross course/section scope, it does not alter authentication, sealed results remain sealed, and comparisons read persisted choices/outcomes without recomputing settlements. Acceptance: the instructor enters and exits a student view inside the game, selects either revealed round, and can combine setting dimensions in the comparison table. Dependency check: player identity continues to use the existing `player_user`/`player_name` boundary and all comparison rows come only from `status='revealed'` rounds. Verification: expanded `Rscript --vanilla tests/risk-insurance-game.R` includes the revealed Demo Alice impersonation path; parser checks and the full Docker suite pass in local image `ff9ecc71df49`.

- **2026-11-07** — Added a classroom-resilience gate for both insurance activities without changing game mechanics. Scope: automated tests now exercise the real Pass Insurance and Risk & Insurance Shiny observers across fresh sessions, and a two-device rehearsal covers live reconnect/projector behavior. Invariants: one purchase, claim, outcome, and dividend per applicable student/round; other sections remain isolated; closed contracts are immutable; all insurance cashflows remain non-earning; an uninsured live pass remains valid; and repeated clicks or settlement do not duplicate money. Acceptance: a browser retry creates no second debit, a second insured pass creates no second claim, a late buyer is rejected, profit reaches the full active in-scope roster including nonbuyers, and refresh/reconnect preserves saved state. Dependency check: the fixtures use the production scope, purchase, cold-call pass, settlement, reveal, and token-ledger paths. Verification: `Rscript --vanilla tests/critical-insurance-market.R` and `Rscript --vanilla tests/risk-insurance-game.R`; staging/two-device rehearsal remains required before production classroom use per `tests/INSURANCE_CLASSROOM_REHEARSAL.md`.
- **2026-11-07** — Simplified instructor Settings without changing spending, grading, roster, or token behavior. Scope: Pass Insurance, Assignment Extensions, Exam Questions, and Grade Reweighting now live under one Spending Options workspace; the standalone top-level entries are removed; Student maintenance forms are collapsed; and the roster name shows current tokens on hand plus gross positive earning tokens. Invariants: every existing input/output ID and observer remains live, scope selection remains session-local, Gradebook retains grade configuration and request review, archived students remain recoverable, and balance/gross values are read-only ledger aggregates. Acceptance: each spending subpanel renders under the shared navigation, reweight pricing no longer renders in Gradebook, all Student maintenance sections remain discoverable, and a student with 3 gross earned and 1 spent displays `2 on hand · 3 gross`. Dependency check: all save handlers were preserved and Docker now renders every consolidated panel against a disposable SQLite database. Verification: focused Settings and insurance tests, token-precision regression, the Class Job Market smoke fixture, parser checks, and full Docker build passed; local image `79f1e6eb2890`. Staging and the two-device classroom rehearsal remain separate pre-production gates.

### Required change contract

Before changing production behavior, add a concise contract to the relevant plan entry or pull-request description:

1. **Scope:** state exactly what is changing and what is explicitly out of scope.
2. **Invariants:** list the existing behaviors that must remain true, including every affected tab, role, class/section environment, and persistence boundary.
3. **Acceptance scenarios:** write concrete instructor and student workflows with their expected result.
4. **Dependency check:** before deleting, renaming, or relocating reactive or local state, search every consumer and either preserve the value or update every use.
5. **Verification:** add or update a regression test for the changed path, run it with the relevant focused tests, then run the Docker image build. For UI/state changes, complete a manual smoke test of the affected role and tab before production deployment.

If the intended behavior or a scope decision is ambiguous, stop and ask rather than inferring it. A change is not resolved merely because it parses or a helper test passes; the contract scenarios must pass end-to-end.


- **2026-10-27** — Class Job Market is the command center for modular games: it owns which game is active and every instructor lifecycle action that changes persistent state. A standalone module owns only player UI and game mechanics against that shared state. Bonus Pot follows this boundary; its module uses the Class Job Market session cookie and has no reachable instructor setup, settlement, or backup controls.

- **2026-10-27** — Games & Demos is player-facing only: configuration is in Settings. Scoped admins are pinned to `admin_assignments` for their session and cannot inherit or persist the instructor’s global course/section or change global game state.

- **2026-10-27** — Replaced the inherited global active-class behavior with session-local environments. `user_environments` preserves multiple student memberships while retaining `users.course`/`users.section` as the compatibility home record. The header only lists environments authorized by the signed-in student or admin role; switching never persists a global class selection. Docker now runs the role/environment migration fixture.

- **2026-10-27** — Made the banner the only visible active class/section selector; Live Tracker reads that session-local environment and no longer offers a competing picker. Active games now persist by that environment rather than as a global last-admin selection. Bonus Pot lifecycle controls live only in Settings → Game Controls; Active Now embeds the student player/projector surface. The standalone module uses the Class Job Market session cookie and provides responsive cards, touch-friendly actions, participation-token terminology, and browser-persistent text-size controls.

- **2026-10-27** — Replaced the banner’s combined environment selector with a closed-by-default compact “Class / section” control containing separate class and section dropdowns.

- **2026-10-28** — Standalone Bonus Pot now uses the Classroom Economy red banner and the same closed-by-default, two-dropdown class/section picker. The picker is session-local and restricted to the signed-in user’s authorized environments; it never silently changes the shared live round. A selected section only accepts play when Bonus Pot is active for that scope, while an authorized instructor can explicitly apply round settings from the standalone admin panel.

- **2026-10-28** — Token Admin’s individual adjustment roster includes active non-demo administrator accounts (including the signed-in administrator), but bulk and crew awards remain student-only. The adjustment handler verifies the target is inside the administrator’s current authorized class/section scope before writing the audited ledger correction.

## Exam Question Funds By Exam: Change Contract (draft, 2026-11-27)

Requested by Kyle. Built 2026-11-28; see the Decision Log entry of that date
for what was built and how it was checked.

### How it works today

- Candidate questions are loaded per course. Every section of the course sees
  the same list in one fixed order (`flex_questions`).
- Students do not choose a question. They contribute to one shared fund for the
  next locked question; at the price it is revealed to the pool and the fund
  moves on (`flex_question_contributions`, `flex_question_scope_state`).
- The pool is the section (default) or the whole course (`flex_pool_level`).
- The price of the n-th reveal comes from the class's schedule or formula, with
  n counted across every active question in the pool, and is locked at the
  first contribution.
- "Exam" on a question is free text, used only to switch a batch on or off. It
  is not tied to the gradebook.

### Scope

1. Every question belongs to one exam, chosen from the gradebook's items, and
   to a course, and optionally to one section (blank means every section).
2. Each pool has a separate fund for each exam: its own next question, its own
   progress, and its own price sequence starting at the first reveal.
3. The student page (Spend → Candidate Question Fund) shows one block per exam
   that has active questions, each with its own progress bar, contribute box,
   and revealed list.
4. Instructor settings: the exam is a dropdown of gradebook items instead of a
   text box; a section dropdown is added; the CSV upload takes `exam` and
   optional `section` columns and rejects a row whose exam is not a gradebook
   item, naming the row.
5. Exports gain `exam` and `section` columns.

Out of scope: how prices are computed from a count and a class size; the
section-or-course pool switch; choosing which questions appear on an exam;
the Spend tab's place in navigation and its card.

### Must remain unchanged

- Every existing contribution, revealed question, and locked price. No ledger
  row is recomputed or refunded. A question revealed to a pool stays revealed
  to that pool.
- A partly funded question keeps its locked price and what has been paid in.
- An existing question whose exam text does not match a gradebook item is not
  stranded: it stays visible and fundable under its existing text, and the
  instructor sees a list of such questions to fix.
- The pool choice, the spending switches, and the masked and unmasked export
  columns that exist now.
- Students in one section never see a question revealed only to another pool.
- The sandbox stays separate.
- Inactive questions stay hidden, as now.

### Dependency check before building

- Every reader of `flex_fund_key()`, `flex_question_state()`, `flex_poll`, the
  Today page's funding line, the Spend card's status text, the contribute
  handler, the exam-batch switch, both exports, and `price_formula()`.
- The student-page preservation test and the frozen student navigation: the
  contribute box's input id changes from one box to one per exam, so the test
  is updated on purpose, with Kyle's agreement.
- An exam is stored as the course gradebook item's category and position, so
  renaming the item does not break the link.

### Test cases

A realistic SQLite fixture: one course with two sections, a second course, two
exams in the gradebook, and fall-style history (revealed questions, one partly
funded question with a locked price, contributions from both sections).

1. Migration: after startup on the fixture, the revealed set, each pool's
   contribution total, and the partly funded question's price and progress are
   identical to before.
2. Section pools, one exam: section 01 funds its first question; it is revealed
   in 01 only; 02's fund is unmoved; each price uses its own section's size.
3. Two exams active: each has its own progress; a contribution to one does not
   move the other; each exam's first reveal is priced as the first.
4. A section-only question is visible and fundable only in its section; a
   course-wide question in both.
5. Course pool: both sections pay into one fund per exam and both see the
   reveal.
6. Upload: a row naming an exam that is not a gradebook item is rejected and
   named; nothing from the file is saved.
7. Renaming the gradebook item keeps its questions attached.
8. An unmatched legacy question stays fundable and appears in the fix list.
9. Two students contribute the last tokens at the same moment: the question is
   revealed once and nobody is charged past the price.
10. A student in another course sees none of it. A sandbox session writes
    nothing to the real database.
11. Both exports carry `exam` and `section`, masked and unmasked.
12. The whole path is driven through the student contribute handler and the
    instructor forms, not helper functions alone.

Then: focused test plus smoke and student-page tests, staged image, and a
browser check of the student Spend page and the instructor question settings
before promotion.

## Frozen Navigation Consolidation Plan (2026-10-28)

This is a **design contract, not an implementation task**. Do not reorganize
student-facing navigation until the preservation tests below are written and
passing.

### Student navigation

The eventual student navigation has five tabs, each representing a distinct way
to engage with the course:

| Tab | Purpose | Preserved content |
|---|---|---|
| **Account** | Personal status | A compact Today subsection, token balance/history, grades, and personal job history. |
| **Participation** | In-class labor market | Job pools, bids, revealed draws, current assignments, and active-game entry points. |
| **Spend** | Token choices | Extensions, reweighting, flex-question funding, and refund/approval requests. |
| **Assignments** | Course work | Problem-set status/deadlines, policy-brief topic/question, presentation, progress report, final submission, and relevant assessment information. |
| **Games & Demos** | Interactive activities | Active game and the elective demo catalog. |

**Live Tracker** and **Settings** remain administrator-only. They must be
server-side authorization guarded, not merely hidden in the browser.

### Safe implementation constraints

- This is a UI and navigation refactor only: no grade, job, bid, token, roster,
  policy-team, or game state may be migrated, recomputed, or deleted.
- Do not render the same Shiny output ID in two places. Extract reusable UI
  helpers for Today/Participation components instead.
- Preserve every current action handler and database query unless a dedicated
  regression test shows the replacement is behaviorally identical.
- Update every programmatic tab navigation (`updateTabsetPanel`), active-tab
  poll gate, help link, and return path alongside the visible tab labels.
- Maintain the current scoped course/section rules for students and admins.

### Required regression checks before release

1. A student sees exactly Account, Participation, Spend, Assignments, and Games
   & Demos; an authorized admin additionally sees Live Tracker and Settings.
2. Participation still permits the applicable wage/ticket bid flow, shows the
   correct reveal state, and exposes assignment instructions and active-game
   entry points.
3. Account retains Today-status, token balance/history, grades, and job history.
4. Assignments retains problem-set deadlines and all student/admin Policy Brief
   workflows, including topic review and rubric navigation.
5. Direct client-side attempts to select an admin tab cannot expose admin data or
   mutate it.
6. Existing records render from their existing tables with no data migration.
7. All navigation buttons and polling paths resolve to a live destination after
