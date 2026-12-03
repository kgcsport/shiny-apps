# Plan: move the rules out of `app.R`

Draft, 2026-12-03. For Kyle to approve before any of it is built. Nothing here
is scheduled during a running class.

## The goal

One file of rules (prices, balances, grades, bidding, draws, purchases) with no
screens in it. The Shiny app and the fast pages both load it. Then:

- a rule exists once, so the two cannot disagree;
- a fast page can do anything the Shiny page can, including purchases;
- students can be moved off Shiny page by page, which is what lowers memory
  and processor use.

## What this does and does not buy

Measured 2026-12-03 in this checkout, one R process:

| Stage | Memory |
|---|---:|
| Bare R | 51 MB |
| + DBI, RSQLite, jsonlite, httpuv | 106 MB |
| + shiny | 119 MB |
| + `app.R` loaded | 125 MB |

So a rules-only file makes the fast service about 20 MB lighter (no shiny, no
screen code) out of about 130 MB. That is small.

The large cost is elsewhere. From the 2026-11-23 load test: each student with
the Shiny app open costs about 17 MB and about 1% of a core, and Shiny did not
hand the memory back when sessions closed. A student on a fast page costs
nothing while idle. Twenty-five students: 586 MB and 23% of a core on Shiny,
134 MB and 4% on the fast page.

**The saving comes from students not holding Shiny sessions.** The rules file
matters because it is what lets the remaining student pages (spending,
assignments) leave Shiny safely. It is not a memory saving by itself.

## Where the rules are today

`apps/class-job-market/app.R` is 18,447 lines.

- Lines 1 to 4,266: 193 functions outside any screen. These are already usable
  by the fast service, which calls 36 of them today.
- Lines 4,267 to 5,363: the page layout.
- Lines 5,364 to the end: the Shiny server. Inside it are 120 more functions,
  200 button handlers and 182 database writes.

The problem is the last group. Rules that live inside the server can read the
signed-in user and the form inputs directly, so nothing else can call them.
Examples: `record_insurance_purchase`, `contribute_to_question_fund`,
`flex_question_state`, `get_scoped_setting`, `token_debit`,
`spend_option_flags`, and the extension and reweight checkouts, which are
written inside their button handlers.

## The rule for every step

A function moves only when it takes what it needs as arguments (who, which
course, which sections, what was asked for) and returns a result. It does not
read `input`, `rv` or `session`, and does not show a message. The Shiny handler
keeps the form reading and the message; it calls the function.

Behaviour does not change. Each step is a move, not a rewrite.

## Steps

Each step is one merge, passes every suite, and is checked against the masked
production copy (balance, earned and grade identical for every account) before
it goes to `main`.

1. **Split the file, change nothing.** Move lines 1 to 4,266 into
   `apps/class-job-market/rules.R`; `app.R` sources it. The fast service still
   loads `app.R`. Proof: all suites pass and the masked-copy comparison matches.
   This step is mechanical and low risk.

2. **Scope and settings.** Give `scoped_course`, `scoped_sections`,
   `current_scope_key`, `get_scoped_setting`, `set_scoped_setting` and the
   `*_for_scope` switches a plain form that takes the scope as an argument.
   The server keeps thin versions that pass the session's scope. Everything
   later depends on this.

3. **Reading state.** Move the functions that only read: question fund state,
   insurance market, spend option flags, price schedules, account and
   assignment status. No writes, so a mistake shows a wrong number and cannot
   damage a record.

4. **Spending.** Move the four checkouts one at a time, in this order:
   question fund, insurance, grade reweight, extensions. Extensions last: they
   call the Cloudflare Worker and have the refund state machine. Each checkout
   gets a test that runs the same purchase through the Shiny handler and
   through the plain function and compares the ledger rows.

5. **In-class actions.** `draw_cold_call`, `record_cold_call`,
   `pass_cold_call`, `redraw_assigned_job`, `activate_class_date`. The fast
   tracker already works around some of these; afterwards it calls the same
   function as the main tracker for all of them, including the insured pass it
   refuses today.

6. **Point the fast service at `rules.R`** and stop loading shiny there.
   Measure memory and start-up time before and after.

7. **Instructor screens stay in Shiny.** Settings, gradebook editing, exports
   and games are used by one person. Moving them saves nothing.

## What stays the same throughout

- Every price, wage, draw, balance and grade.
- The database. No table or column changes.
- The Shiny app's screens and addresses.
- Rollback: each step is one commit that can be reverted alone; no step needs
  a database restore.

## Risks

- **A moved function quietly read session state.** R finds a variable in the
  enclosing server when a function is defined there. Moved out, it fails, or
  worse finds a different value. Guard: run `codetools::findGlobals` on every
  moved function and fail the build on any name that is not a function,
  argument or constant.
- **Sandbox mode.** The sandbox swaps the database connection per session.
  Rules that take the connection from the session today must be given it.
- **Size of review.** Step 1 moves 4,000 lines. It is reviewed as "the lines
  are identical", by diffing the moved text, not by reading it.
- **Two people editing.** Codex and Claude both commit to `app.R`. Step 1
  should land when neither has open work, or every open branch conflicts.

## When

Steps 1 to 3 after fall grades are final and before spring's first class.
Steps 4 and 5 only if there is time to run a rehearsal class on staging
afterwards; otherwise they wait for the next break. Step 6 follows step 4.

## Before then

The fast pages can still grow without this plan, for pages that only read:
grades and account, spend prices, assignments. Those are being built now and
call functions that are already outside the server.

## Decisions for Kyle

1. Approve the order above, or move the in-class actions ahead of spending.
2. Is winter break the window, and is a staging rehearsal class possible in it?
3. Should Codex hold `app.R` changes while step 1 lands?
