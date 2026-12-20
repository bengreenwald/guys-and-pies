# guys-and-pies
A place for all things Guys &amp; Pies historical data, including ranked-choice voting results.

## How a winner is determined
Voters rank up to 3 pies. In each voting round, a pie wins if it has **more than 50% of the first-choice votes on active ballots**. Exactly 50% is not enough.

- **Active ballots** still rank at least one pie that hasn't been eliminated.
- **Exhausted ballots** are ballots where every ranked pie has been eliminated. They no longer count toward the total, which is standard ranked-choice practice.
- If no pie wins, the pie(s) with the fewest first-choice votes are eliminated (ties broken by lowest total support), and those ballots move to their next choice.
- If an exact tie can't be broken this way, the script stops and the PieLaws tiebreaker applies.
