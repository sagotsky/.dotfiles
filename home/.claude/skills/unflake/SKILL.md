---
name: unflake
description: Investigate ez-rails flaky specs on main end to end and land on root causes + recommended fixes. Single mode takes a Datadog monitor alert link; sweep mode (a flaky-spec dashboard link, or a codeowner team) triages all recent main failures for a team. Read-only against Datadog. Use when the user runs /unflake, or asks to chase down why specs flaked on main.
argument-hint: [monitor alert URL | flaky dashboard URL | @ezcater/<team>]
---

# /unflake

Goal: run without stopping to ask until you have root causes and recommended fixes. Do not edit code. Recommend only, then offer to apply.

## Hard rule: Datadog is read-only

- Use only these Datadog tools: `search_datadog_monitors`, `search_datadog_test_events`, `aggregate_datadog_test_events`, `get_datadog_flaky_tests`. Load them with ToolSearch.
- **Never call `execute_code`**, or any Datadog tool that creates, updates, deletes, retries, mutes or quarantines something (monitors, flaky-test states, CI jobs, notebooks, cases, etc.). The same applies to subagents. Put this rule in every brief you write.
- Use aggregate queries to count and group. If you need more processing than you can do by reading the JSON, write the tool output to a file in the scratchpad and process it locally with `jq`/`ruby`.
- `search_datadog_test_events` returns at most 10 events per page. Use it for samples (error, stack, session), not for bulk pulls.

## Mode
- **Single**: the arg is a monitor alert URL (`/monitors/<id>?...`). Do steps 1–6.
- **Named test**: the user names a specific test ("the X one"), with or without a URL. Skip the sweep. Search main failures in the URL's window (or the last 14 days) by `@test.name:*X*` or `@test.source.file:*X*`, then do steps 3–6.
- **Sweep**: the arg is a dashboard URL (`/dashboard/...`) or a team handle. Do "Sweep mode" at the bottom, which reuses steps 2–6 for each group. If there's no arg, ask once which codeowner team to sweep, then run without stopping.

## 1. Parse the alert
- Pull `monitor id`, `group` (URL-decode it; usually `@test.codeowner:@ezcater/<team>`), `from_ts` and `to_ts` from the URL.
- `search_datadog_monitors` with `id:<id>` to read the monitor query. These monitors watch `@git.branch:main @test.status:fail` for one codeowner.

## 2. Find the failing test
- `search_datadog_test_events`, window `from_ts`..`to_ts`, query:
  `@git.repository.id_v2:"github.com/ezcater/ez-rails" @git.branch:main @test.status:fail @test.codeowner:"<team>"`
- **Always filter `@git.branch:main`.** Without it you get PR-branch failures (early-flake-detection retries) that did not trigger the alert.
- Record: `test.source.file:start`, `test.name`, `error.message`, `error.stack`, `git.commit.sha`, `ci.pipeline.number`, `test_session.name` (contains `rspec-<N>.xml` = the knapsack worker process).

## 3. Read the stack trace against the code
- Find the first `/usr/src/app/` frame. That maps to the repo root. Read that file and the spec at the failing line.
- Decide which bucket it falls in:
  - **Spec-local**: bad stub, time dependence, ordering assumption, uniqueness collision in factories, `expect ... to receive` missing a default stub, etc.
  - **Process-poisoned**: the error is in gem/framework loading (`NameError` on a framework constant, autoload, `uninitialized constant`), and the spec itself looks innocent.
  - **Infra**: DB/Redis/network timeouts, OOM, knapsack/CI.
- Gem source is local: `bundle show <gem>`. Read the gem frames when the error is inside a gem.
- **Spec-local: check the time of day.** Convert the failure timestamps to Eastern. If they cluster between 00:00 and 02:00 Eastern (04:00–06:00 UTC during daylight time, 05:00–07:00 UTC in winter), suspect a time-zone date mismatch. `Time.zone` is Eastern, and the address factory defaults to `America/Denver`, so `N.days.ago.to_date` turned into a caterer-local 23:59 still ends in the future during that window.
  - Known case (2026-10): `sync_vacation_periods_for_caterer_spec.rb`, "does not delete past vacation periods". Fixed with `travel_to Time.current.noon`.
- **Time fixes**: freeze with `travel_to Time.current.noon`, not a hardcoded `Time.zone.parse("…")` date. This overrides the repo testing style guide.

## 4. Measure blast radius (always do this)
`aggregate_datadog_test_events`, `aggregation: count`. Free-text does NOT match error text, so use `@error.message:*<distinctive fragment>*`:
- query: `@git.repository.id_v2:"github.com/ezcater/ez-rails" @test.status:fail @error.message:*FRAGMENT*`
- from: `now-90d`
- group_by: `["@git.branch", "@ci.pipeline.number"]`, then `["@test.source.file"]` if you need the spread

Aggregates can return as few as 10 buckets and silently drop main. Count main with its own `@git.branch:main` query. Don't rely on `group_by @git.branch` to show it.

To get individual events (session, timestamp, stack), use `search_datadog_test_events` with the same query plus `@ci.pipeline.number:<P>`.

How to read it:
- Many spec files, but all failures in **one pipeline + one `rspec-<N>` session**: the process got poisoned. Go to step 5.
- The same spec failing across many pipelines: a spec-local flake. Also check `get_datadog_flaky_tests` with `@test.name:"..."` for history and failure rate.
- Many pipelines and many specs: a systemic/infra problem, or a recent regression. Find the first-seen commit.

## 5. Process-poisoned: find the polluter
Find what ran in the same worker before the first failure:
- `aggregate_datadog_test_events` with query `@git.repository.id_v2:"github.com/ezcater/ez-rails" @ci.pipeline.number:<P> @test_session.name:*rspec-<N>.xml*`, from `first_failure - 15m` to `first_failure + 1s`, grouped by `["@test.source.file", "@test.status"]`. That gives the file list and the fail counts.
- For the order, page through `search_datadog_test_events` on the same query with `sort: -timestamp`. Write the pages to the scratchpad and collapse consecutive rows by file locally.
- Look for earlier failures in the same session, and especially `:js`/feature specs (Capybara runs a server on background threads), specs that spawn threads, `stub_const`/`hide_const`, or anything that touches the failing subsystem.
- Read the suspect spec and the code it exercises, to confirm it touches the same subsystem. Then pull the failure details for the earlier failures (`@test.status:fail` with the same session filter).
- Known case (2026-10, pipeline 68780): `ActionCable::SubscriptionAdapter::Base` NameError. A `:js` admin order-show spec opened an `OrderChannel` websocket, which lazily loaded the cable adapter on a server thread. The spec failed and the load was interrupted. Every later `OrderActivityBroadcastable` broadcast in that process then failed. Fix: `config.before(:suite) { ActionCable.server.pubsub }` in `spec/rails_helper.rb`. Before you re-diagnose it, check that file: if the line is there, a recurrence means something else is going on.

## 6. Report
Be terse. Sections:
- **What failed**: spec `file:line`, test name, sha, pipeline, session, error message.
- **Stack**: the call chain from app frame to the failure point, in one or two lines.
- **Why**: the evidence (blast-radius numbers, session timeline, polluter). Label what is confirmed from data and what is inferred.
- **Fix**: the smallest change that removes the whole class of failure, as a code snippet with file path. Also mention a secondary flake if one shows up (e.g. the polluter itself flaked).
- Per the monitor runbook, the triage options are: delete if the spec is low value, fix if trivial, otherwise `skip` + ticket. Say which one applies.

End by offering to apply the fix. Don't apply it unasked.

### Committing a fix
- Headline: name the flake that's fixed, and end it with `[skip-jira]`. Example: `Fix midnight flake in past vacation period sync spec [skip-jira]`.
- Body: one paragraph explaining why the fix works. Example:

  ```
  Fix midnight flake in past vacation period sync spec [skip-jira]

  The spec builds its "past" period from yesterday's Eastern date but stamps it 23:59 in the caterer's Mountain zone, so between midnight and 2am Eastern that period hasn't ended yet, counts as current, and the sync deletes it. Pinning the clock to noon puts "yesterday 23:59 Mountain" safely in the past regardless of when CI runs.
  ```

## Sweep mode

### S1. Scope
- **Codeowner**: from the dashboard URL's `tpl_var_test.codeowner[0]` (URL-decode it), or from the team arg.
- **Window**: from the URL's `from_ts`/`to_ts` if they are real epoch ms. Otherwise (missing, negative or relative values) use the last 14 days. If that comes back empty, widen to 30.
- **Base query**: `@git.repository.id_v2:"github.com/ezcater/ez-rails" @git.branch:main @test.status:fail @test.codeowner:"<team>"`

### S2. Pull and group (aggregate queries, processed locally)
- `aggregate_datadog_test_events` count over the base query, grouped by `["@test.source.file", "@ci.pipeline.number", "@test_session.name"]`, with `max_tokens: 20000`. A second call grouped by `["@test.source.file", "@error.message"]` gives the error per file.
- If there are more than a couple dozen buckets, save the JSON to the scratchpad and group it with `jq`/`ruby`. Normalize the error messages: strip hex/uuid/ids/numbers/object addresses, and truncate to 150 chars.
- Group in this order:
  1. **Poisoned-process candidates**: a (pipeline, session) with ≥2 failing spec *files* that share the same normalized error. Each one becomes a group. Remove those from further grouping.
  2. **Everything else**: group by (spec file, normalized error).
- For each group, list: the kind, its count, the distinct pipelines, a sample error, and the spec files. Pull one sample event per group with `search_datadog_test_events` (`page_limit: 1`) for the stack, the app frame and the timestamps.
- Separately, call `get_datadog_flaky_tests` with `@test.codeowners:"<team>"`, sorted by `pipelines_failed`, and attach `failure_rate`/`pipelines_failed`/`flaky_test_state` to the matching groups.

### S3. Rank and triage
- Score = distinct pipelines failed × recency (a group last seen in the past 3 days counts double). A poisoned-process group counts as 1 pipeline, but rank it above singletons of the same score, because one fix there kills many failures.
- Before deep-diving, mark these groups as **infra** and skip them: DB/Redis/network timeouts, `Net::ReadTimeout`, OOM, knapsack/CI setup errors, and Capybara/Selenium session crashes that recur across unrelated specs. List them in the report.
- Check `git log --oneline -S '<fix keyword>'` and the "Known case" notes for groups that are already fixed. Mark those as fixed-since and skip them if the last failure predates the fix commit.

### S4. Deep-dive the top 5
- Skip this step if there are ≤2 groups, or if every group is a known case. Investigate those inline instead.
- Otherwise, spawn one `general-purpose` subagent per group, all in a single message so they run in parallel. Each brief contains:
  - the path to this skill file, plus the instruction "follow steps 3–6 and the read-only rule"
  - the group's events (pipelines, sessions, timestamps, sample error and stack frames, spec files) and the blast-radius numbers you already have
  - the repo's working directory
  - an instruction to not edit code and to not call `execute_code` or any Datadog write tool
  - what to return: root cause, the evidence, confirmed vs inferred, a fix snippet with file path, and the triage action (delete/fix/skip+ticket)
- Don't re-run their investigations yourself. If two subagents land on the same root cause, merge their results.

### S5. Report
- One table: rank | group (spec or poisoned pipeline/session) | failures / pipelines | bucket | root cause | fix | action | confidence.
- Under the table, each fix snippet with its file path.
- "Not investigated": the remaining groups, one line each (spec, count, sample error), plus the infra groups.
- Offer to apply fixes. Don't apply anything unasked.
