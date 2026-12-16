# Testing notes, 16 December 2026

A click-through of the running app (Chrome, 1920 x 911 window) plus a read of
the code behind each screen. Everything listed is fixed unless it says
otherwise. Fixes were re-checked in a scripted browser against a fresh demo
database, and the unit tests pass.

## Bugs

| # | Where | What happened | Fix |
|---|---|---|---|
| 1 | Request help | Posting with the Days box empty ended the session (grey screen) | Number boxes are cleaned before use; an empty box gives a message |
| 2 | Add event | Same crash with an empty Days box | Same fix |
| 3 | All screens | Any unexpected error in a button's action would end the session | Actions are wrapped; the person sees "nothing was saved" and carries on |
| 4 | Everywhere | Every screen redrew once a minute even when nothing had changed: open rows collapsed, tables jumped back to page 1 | Screens redraw only when the data differs |
| 5 | Trip board map | Any filter change, sign-up or refresh rebuilt the map: zoom, position and chosen basemap were lost, popups closed | Map is drawn once; only the markers are swapped |
| 6 | Trip board map | Two trips at one site sat on top of each other, so only one could be clicked | One marker per site; its popup lists every trip there, each with its own button |
| 7 | Trip board list | In a row's details the "Open" tag showed as raw HTML text | Built as a proper element |
| 8 | Admin | The save, add-site and send buttons were not checked on the server, so a non-admin could have triggered them with a crafted request | Each handler now checks the admin role |
| 9 | Request help | Helpers box accepted 12 but only 8 skill boxes appeared; Days accepted 40 despite the stated limit | Values are pulled into range (helpers 1 to 8, days 1 to 14) and the box updates to show it |
| 10 | Request help | After posting, the form stayed filled, so a second click posted a duplicate | Site, skills and notes clear after a successful post |
| 11 | My schedule, Request help | Cancel acted immediately and emailed helpers, with no way back | Asks for confirmation first and names who will be emailed |
| 12 | My schedule | Saving details with a blank name did nothing, silently | Shows a message |
| 13 | Digest and app | "Today" came from the server clock. On a UTC server a Sunday-evening digest would treat it as Monday | Uses `SCHED_TZ` (default America/Chicago) |
| 14 | Digest | Names and site names went into the email tables unescaped | Escaped |
| 15 | Actions | Withdrawing from a trip you were not on, or cancelling a cancelled trip, reported success | Refused with a message |

## Improvements

- Trip board headline numbers are a compact strip instead of five tall boxes,
  so the map and list start higher on the page.
- The map keeps a sensible height and stays in view while the list scrolls.
  The scroll wheel now scrolls the page instead of zooming the map; use the
  + and - buttons to zoom.
- New "List order" choice: best fit, soonest first, or shortest drive first.
- Empty tables show a plain sentence instead of a one-column table headed
  "Message".
- Team grid marks your own row.
- Calendar entries say on hover whether you are leading or helping.
- Date defaults are worked out per visit, not once when the server starts.

## Not fixed

- **Other sessions lag by up to a minute** when the change was made in a
  different R process (on Connect, a different worker). Within one process
  everyone updates at once.
- **Emails are sent while the person waits.** With a slow mail relay a
  sign-up could pause for a few seconds. Moving sending to the scheduled
  sweep would remove that.
- **An inactive member can still open the app.** They are left out of
  matching and emails, but nothing stops them signing up.
- **Phone layout** was only spot-checked.
- **SQL Server** remains untested.
