# Voting Lab instructor guide

Voting Lab is a no-stakes activity embedded in **Class Job Market → Games & Demos**. It never awards tokens, creates jobs, records participation/completion, or changes grades.

## Run a demonstration

1. Select the correct class/section in the header.
2. In Games & Demos, select **Voting Lab** as the active game.
3. Create the seeded game. The defaults are Transit, Housing, and Highway.
4. Optionally rename the proposals. Name voter groups A/B/C (for example, NIMBY, YUPPIE, or Urbanist) beside their displayed preference orders, then set percentage shares that total 100%. The app shows the projected player counts after rounding to the eligible roster and warns if one group has at least half the voters.
5. Publish groups. Proposal names, group labels, preferences, and assignments then lock for that game. Students see the custom name plus the underlying A/B/C reference.
6. Open one round at a time. Student sessions pick up open/close/reveal transitions automatically, and the instructor's submitted/eligible count updates without rebuilding either the setup form or students' in-progress ballots.
7. Close the round to lock ballots. Results remain hidden.
8. Reveal aggregate results when ready for discussion. Reopen is available only before reveal.
9. Repeat methods, then use the comparison dashboard as the projector view.
10. Archive/reset the game to start over. Archiving is recoverable and does not delete ballots.

For the Condorcet cycle, reveal all three pairwise contests: Transit–Housing, Housing–Highway, and Highway–Transit. For agenda power, run sequential agendas with different first pairs. A strategic replay must select a revealed sincere round using the same method.

## Student view

Each assigned student sees a voter type, assigned ordering, the open method-specific ballot, and the required no-stakes notice. A saved ballot can be revised until close. No totals appear while voting is open, and individual choices never appear in the instructor interface or dashboard.

## Ties and privacy

Ties are displayed explicitly; the app never selects a random winner. Results and strategic comparisons are aggregate. There is no ordinary individual-ballot export.

## Data and recovery

The feature uses only `voting_games`, `voting_options`, `voting_role_labels`, `voting_roles`, `voting_rounds`, and `voting_ballots`. An archived game remains in those tables with its `archived_at` timestamp.
