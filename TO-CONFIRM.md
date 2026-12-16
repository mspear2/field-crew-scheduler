# Things to confirm

Open items for the Field Crew Scheduler. Nothing here blocks the demo on
simulated data; each one blocks a step toward a real pilot.

## From Dave (IDNR)

- [ ] **District offices.** The real list of offices crews are based at, with
      a name and town (or coordinates) for each. Replaces
      `data-raw/offices.csv`, where 11 of 20 rows are placeholders.
- [ ] **Survey sites.** A starter list of rivers, streams and lakes that get
      sampled, with coordinates or an access point for each. Replaces
      `data-raw/sites.csv`, where coordinates are approximate.

## From IT (SMTP relay)

- [ ] **Does the relay need a username and password?** The app currently
      requires both (`SCHED_SMTP_USER`, `SCHED_SMTP_PASSWORD`). If the relay
      accepts mail without a login, the mail code needs a small change to make
      them optional.
- [ ] **Host and port** (`SCHED_SMTP_HOST`, `SCHED_SMTP_PORT`), and whether it
      expects TLS.
- [ ] **Allowed From address** (`SCHED_SMTP_FROM`).
- [ ] **Will it accept mail sent from the Posit Connect server?** Working from
      a desktop does not guarantee this.
