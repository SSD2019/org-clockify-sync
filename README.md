# org-clockify

Track time in [Clockify](https://clockify.me) from Emacs Org mode. Clocking in
and out of a heading starts and stops a Clockify timer, and a reviewed two-way
sync keeps past clocks and time entries in agreement.

- **Live timers:** `org-clock-in`, `org-clock-out` and `org-clock-cancel` control Clockify.
- **Two-way sync:** see every difference before anything is changed.
- **Free plan friendly:** requests are counted to stay within 30 per hour.
- **Projects and tasks:** set per heading, or a project for a whole file. Subheadings inherit them.
- **Extras:** Org tags, billable time, task estimates from `Effort`, and time reports.

## Install

Needs Emacs 29 or later (tested on 31.1) and the
[`request`](https://github.com/tkf/emacs-request) package from MELPA.

```bash
git clone https://github.com/SSD2019/org-clockify-sync.git ~/.emacs.d/site-lisp/org-clockify
```

```elisp
(add-to-list 'load-path "~/.emacs.d/site-lisp/org-clockify")
(require 'org-clockify)

;; Keep the key out of files you share: this reads it from ~/.authinfo.gpg, line
;;   machine api.clockify.me login apikey password YOUR-API-KEY
(setq org-clockify-api-key
      (auth-source-pick-first-password :host "api.clockify.me"))

(setq org-clockify-workspace-id "YOUR-WORKSPACE-ID")
;; Used for headings without a project; must exist in Clockify.
(setq org-clockify-default-project-name "unassigned")

(org-clockify-mode 1)
```

Create the API key in your Clockify profile settings. To find the workspace ID,
run `C-u M-x org-clockify-set-workspace`, choose the workspace, then look at
`C-h v org-clockify-workspace-id`.

## Everyday use

Clock in and out as usual. The ID of each Clockify entry is written below its
CLOCK line, where Org ignores it:

```org
CLOCK: [2026-04-01 Wed 13:50]--[2026-04-01 Wed 14:35] =>  0:45
  clockify:0123456789abcdef01234567
```

| Command | What it does |
|---|---|
| `org-clockify-set-project` | Choose the project of a heading |
| `org-clockify-set-file-project` | Choose the project of a whole file |
| `org-clockify-set-task` | Choose the task of a heading |
| `org-clockify-create-task` | Create a task in the heading's project |
| `org-clockify-report` | Report for today, this week or this month |
| `org-clockify-recent-entries` | List recent entries |
| `org-clockify-debug-state` | Show the current settings and state |

Set the property `org-clockify-billable` to `t` to mark time as billable.

## Two-way sync

`M-x org-clockify-sync` asks how far back to go, then opens a review. Nothing
changes until you press `x`, and then only the ticked rows do.

```
Clockify Sync  8 Dec – 22 Dec 2026
Ticked rows need about 3 requests; 21 available this hour (6 kept for timers)

Projects to confirm (1)
  [ ] Read chapter 4  → Study  (same name used before)  [2]

Safe changes (2)
  [x] Org → Clockify  new    Review notes  Mon 14 Dec 14:00–14:45  in unassigned
  [x] Clockify → Org  time   Draft intro  Tue 15 Dec 10:00–10:30 ⇒ Tue 15 Dec 10:00–10:50

Needs your choice (1)
  [ ] No heading        "Phone call"  Wed 16 Dec 09:00–09:20
```

| Key | Action |
|---|---|
| `SPC` | Tick or untick a row, or accept a suggested project |
| `c` | Choose what to do with a row that needs a decision |
| `p` | Choose the project of a heading |
| `RET` | Show the clock in Org |
| `x` | Apply the ticked rows |
| `g` | Compare again |

`C-u 21 M-x org-clockify-sync` goes back 21 days. For one direction only, use
`org-clockify-pull` (changes Org), `org-clockify-push-all` (changes Clockify) or
`org-clockify-push` (the subtree at point). The last two still write entry IDs
and confirmed projects to Org.

The sync covers `org-clockify-sync-files`, or your agenda files if that is nil.

### How entries are matched

1. By the Clockify ID below the CLOCK line.
2. By the same name and times, to the minute. TODO state, priority, tags,
   `[1/2]` cookies and letter case are ignored.
3. Anything less certain is left for you to decide.

An edit made on one side since the last sync is copied to the other. If both
sides changed, or there was no earlier sync, you choose. Deletions are never
copied without asking. A heading you choose for an entry is remembered for later
entries of the same name. Running clocks, and clocks shorter than a minute, are
left alone.

### Request limit

Clockify's free plan allows
[30 API requests per hour](https://clockify.me/help/getting-started/webhook-and-api-limitations)
for the whole workspace. A sync uses:

- 1 request per 200 entries to compare, and the same again when you press `x`
- 1 per 50 edits
- 1 per new entry and 1 per deletion

It may also look up missing entries and load task names. If the limit is
reached, the approved work that is left is saved, and the next
`org-clockify-sync` offers to resume it. Requests made by other programs are not
counted.

### Safety

- Org files are copied to `~/.emacs.d/.cache/org-clockify/backups/` before a sync
  changes them. The last 20 backups are kept. Changes in Clockify have no backup.
- Anything that changed after you reviewed it is skipped.
- A new entry whose answer got lost is looked for, not sent twice.

Before the first sync, `M-x org-clockify-sync-self-test` creates, edits and
deletes one test entry to check that Clockify keeps every field.

## Settings

| Setting | Default | Meaning |
|---|---|---|
| `org-clockify-requests-per-hour` | 30 | Set to nil on a paid plan |
| `org-clockify-request-reserve` | 6 | Requests a sync leaves for live timers |
| `org-clockify-sync-files` | nil | Files to sync; nil means agenda files |
| `org-clockify-sync-days` | 60 | Range offered by default |
| `org-clockify-sync-tolerance` | 60 | Seconds that count as the same time |
| `org-clockify-cache-hours` | 24 | How long projects, tags and tasks are cached |
| `org-clockify-auto-create-tasks` | nil | Create a task on clock-in if there is none |

After adding a project in Clockify, run `M-x org-clockify-get-projects`.

## Tests

The tests use a fake Clockify and never contact the real one. The sync is new:
start with a short range and check the result.

```bash
emacs -Q --batch -L /path/to/request -L . -l test/org-clockify-sync-test.el -f ert-run-tests-batch-and-exit
```

## Credits and license

Based on org-clockify by Marcin Borkowski (mbork). Licensed under the GNU General
Public License, version 3 or later; see [LICENSE](LICENSE).
