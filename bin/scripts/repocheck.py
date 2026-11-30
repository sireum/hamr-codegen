import base64
import os
import re
import urllib.parse
import urllib.request
import json
import sys
from datetime import datetime, timedelta, timezone

# Checks the GitHub Actions workflows of the repositories listed below -- every workflow
# each repository has, found through the API -- and fails if any of them
#  - was disabled by GitHub for inactivity (a scheduled workflow is, after 60 days without
#    repository activity); one disabled by hand is reported but does not fail, or
#  - has a run on the repository's default branch whose latest attempt started in the last
#    LOOKBACK_DAYS and did not complete: it was cancelled, timed out, failed to start, went
#    stale, is waiting for approval, or completed with no conclusion -- e.g. an action's own
#    breakage cancelling the jobs rather than a test failing -- unless a run whose latest
#    attempt started after it ran to the end (a skipped run did not run), or GitHub
#    cancelled it for newer runs of its concurrency groups (every cancelled job's
#    annotations say so: SUPERSEDED_ANNOTATION); or
#  - has a run still queued or in progress more than STUCK_HOURS after its latest attempt
#    started, whatever came after it.
# Runs triggered by pull requests are left out.  A run that completed with a test failure
# is not reported here: the workflow's own notifications cover that.  A re-run keeps its
# run's id, so re-running a cancelled run clears it.  A workflow with no recent run gets an
# info line, saying so if it is a reusable workflow (triggered only by workflow_call): its
# jobs run as part of its callers' runs, and are checked there.
REPOS_TO_CHECK = [
    ("santoslab", "isolette-artifacts"),    # https://github.com/santoslab/isolette-artifacts/actions
    ("santoslab", "hamr-examples"),         # https://github.com/santoslab/hamr-examples/actions
    ("santoslab", "sysmlv2-models"),        # https://github.com/santoslab/sysmlv2-models/actions
    ("santoslab", "hamr-tutorials"),        # https://github.com/santoslab/hamr-tutorials/actions
    ("santoslab", "gumbox-case-studies"),   # https://github.com/santoslab/gumbox-case-studies/actions
    ("santoslab", "rts-showcase"),          # https://github.com/santoslab/rts-showcase/actions
    ("loonwerks", "INSPECTA-models"),       # https://github.com/loonwerks/INSPECTA-models/actions
    ("sireum", "hamr-codegen"),             # https://github.com/sireum/hamr-codegen/actions
    ("sireum", "kekinian"),                 # https://github.com/sireum/kekinian/actions
]

# Runs that cannot be cleared and are not to be reported: (owner, repo, run id) -> why.  Each
# gets an info line instead.  A run drops out of the check on its own once it was created
# more than FETCH_DAYS ago, so an entry can go after that.
IGNORED_RUNS = {
    # workflow_dispatch run queued since 2026-11-09 with no jobs: cancel and force-cancel
    # answer 409 "has not been queued yet", delete answers 403 (2026-11-30).  Out of the
    # window after 2026-12-18.
    ("santoslab", "gumbox-case-studies", 42648861008): "stuck in queue; GitHub refuses to cancel or delete it",
}

GITHUB_TOKEN = os.getenv("GITHUB_TOKEN")

if not GITHUB_TOKEN:
    print("❌ GITHUB_TOKEN environment variable is not set.")
    sys.exit(1)

# How far back runs are checked, by when their latest attempt started.  This workflow runs
# daily, so a run that did not complete is reported every day for a week (and a day) unless
# it is re-run or a later run gets through -- and a check missed for a few days loses nothing.
LOOKBACK_DAYS = 8

# Runs created this far back are fetched: GitHub allows a run to be re-run for 30 days
# after it was created, so an attempt that started within the lookback is of a run created
# at most 30 + LOOKBACK_DAYS days ago; and a run is cancelled once it has taken 35 days, so
# no unfinished run is older.
FETCH_DAYS = 30 + LOOKBACK_DAYS + 1

# A run still queued or in progress this long after its latest attempt started (or, never
# started, after it was created) is taken as stuck.  The longest of these CIs take about
# 2.5 hours, a hosted job is cut off after 6 (and then shows as cancelled), and a run may
# wait for a macOS runner a while before starting.
STUCK_HOURS = 12

# How GitHub annotates a job it cancelled for a newer run of the job's or workflow's
# concurrency group (e.g. "Canceling since a higher priority waiting request for
# Windows-refs/heads/master exists"); a timeout or a manual cancellation says otherwise.
SUPERSEDED_ANNOTATION = "Canceling since a higher priority waiting request for "

# conclusions of a completed run that mean it did not run to the end
INCOMPLETE_CONCLUSIONS = {"cancelled", "timed_out", "startup_failure", "stale", "action_required"}

# events whose runs are not the repository's own CI
PULL_REQUEST_EVENTS = {"pull_request", "pull_request_target"}

# GitHub returns at most this many results for a filtered list of runs
RESULT_CAP = 1000

# requests that get no answer in this many seconds fail
TIMEOUT_SECONDS = 60

had_problems = False
default_branches = {}

# === Helpers ===
def problem(msg):
    global had_problems
    print(msg)
    had_problems = True

def get_json(owner, repo, path):
    """GETs https://api.github.com/repos/<owner>/<repo><path>; reports and returns None on
    error, a 404 included."""
    url = f"https://api.github.com/repos/{owner}/{repo}{path}"
    req = urllib.request.Request(url)
    req.add_header("Authorization", f"Bearer {GITHUB_TOKEN}")
    req.add_header("Accept", "application/vnd.github+json")

    try:
        with urllib.request.urlopen(req, timeout=TIMEOUT_SECONDS) as response:
            if response.status != 200:
                problem(f"❌ [{owner}/{repo}] GET {path} failed. Status: {response.status}")
                return None
            return json.load(response)
    except urllib.error.HTTPError as e:
        problem(f"❌ [{owner}/{repo}] GET {path}: HTTP error: {e.code} {e.reason}")
    except urllib.error.URLError as e:
        problem(f"❌ [{owner}/{repo}] GET {path}: URL error: {e.reason}")
    except Exception as e:
        problem(f"❌ [{owner}/{repo}] GET {path}: unexpected error: {e}")
    return None

def get_pages(owner, repo, path, params, key):
    """All the `key` items of a paginated list; None if a page could not be fetched or the
    list was cut short (GitHub returns at most RESULT_CAP results of a filtered list)."""
    items = []
    page = 1
    while True:
        query = urllib.parse.urlencode(dict(params, per_page=100, page=page))
        data = get_json(owner, repo, f"{path}?{query}")
        if data is None:
            return None
        batch = data.get(key) or []
        items.extend(batch)
        total = data.get("total_count") or 0
        if len(items) >= total:
            return items
        if not batch or len(items) >= RESULT_CAP:
            problem(f"❌ [{owner}/{repo}] GET {path}: got {len(items)} of {total} results")
            return None
        page += 1

def default_branch(owner, repo):
    key = (owner, repo)
    if key not in default_branches:
        data = get_json(owner, repo, "")
        branch = data.get("default_branch") if data else None
        if data is not None and branch is None:
            problem(f"❌ [{owner}/{repo}] Could not determine the default branch")
        default_branches[key] = branch
    return default_branches[key]

def parse_time(s):
    return datetime.strptime(s, "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=timezone.utc)

def format_time(t):
    return t.strftime("%Y-%m-%dT%H:%M:%SZ")

def attempt_start(run):
    """When the run's latest attempt started.  A re-run keeps the run's id and creation time;
    run_started_at is its latest attempt's, and a re-run not yet started has none, but its
    updated_at is when it was queued again."""
    if run.get("run_started_at"):
        return parse_time(run["run_started_at"])
    if (run.get("run_attempt") or 1) > 1 and run.get("updated_at"):
        return parse_time(run["updated_at"])
    return parse_time(run["created_at"])

def completed_ok(run):
    """Whether the run completed without being cut short (a test failure included)."""
    c = run.get("conclusion")
    return run.get("status") == "completed" and c is not None and c not in INCOMPLETE_CONCLUSIONS

def ran_to_end(run):
    """Whether the run ran its jobs to the end: completed_ok, and not skipped -- a
    workflow_run follower skips by design, which shows nothing about whether the workflow
    would now run through."""
    return completed_ok(run) and run.get("conclusion") != "skipped"

def annotations(owner, repo, check_run_id):
    """A check run's annotation messages, every page of them; None if they could not be fetched."""
    messages = []
    page = 1
    while True:
        batch = get_json(owner, repo, f"/check-runs/{check_run_id}/annotations?per_page=100&page={page}")
        if batch is None:
            return None
        messages.extend(a.get("message") or "" for a in batch)
        if len(batch) < 100:
            return messages
        page += 1

def superseded(owner, repo, run):
    """Whether GitHub cancelled the run for newer runs of its concurrency group: its latest
    attempt has jobs that did not complete, and every one of them was cancelled and carries
    SUPERSEDED_ANNOTATION -- one job superseded through job-level concurrency says nothing of
    another that timed out, failed to start or was cancelled for some other reason.  A run
    cancelled before any job was created is not excused."""
    if run.get("conclusion") != "cancelled":
        return False
    jobs = get_pages(owner, repo, f"/actions/runs/{run['id']}/jobs", {"filter": "latest"}, "jobs")
    if jobs is None:
        return False
    incomplete = [job for job in jobs if job.get("conclusion") in INCOMPLETE_CONCLUSIONS]
    if not incomplete or any(job.get("conclusion") != "cancelled" for job in incomplete):
        return False
    for job in incomplete:
        messages = annotations(owner, repo, job["id"])
        if messages is None or not any(m.startswith(SUPERSEDED_ANNOTATION) for m in messages):
            return False
    return True

def workflow_triggers(owner, repo, workflow, branch):
    """The events in the workflow file's `on:` on `branch`, or None if the file could not be
    read or its `on:` not made out.  Reads the forms workflows use -- a scalar, a [list], a
    {mapping}, or a block of keys or `- items` -- without a YAML parser, which the runner's
    Python lacks."""
    path = urllib.parse.quote(workflow.get("path") or "")
    data = get_json(owner, repo, f"/contents/{path}?{urllib.parse.urlencode({'ref': branch})}")
    if not data or data.get("encoding") != "base64":
        return None
    lines = base64.b64decode(data.get("content") or "").decode("utf-8", errors="replace").splitlines()
    for i, line in enumerate(lines):
        m = re.match(r"""^(?:on|'on'|"on")\s*:\s*(.*?)\s*(?:#.*)?$""", line)
        if not m:
            continue
        value = m.group(1)
        if value.startswith("[") or value.startswith("{"):
            return set(re.findall(r"[A-Za-z_]+(?=\s*(?:,|\]|:|$))", value.strip("[]{}") + ","))
        if value:
            return {value.strip("'\"")}
        events = set()
        indent = None
        for body in lines[i + 1:]:
            if not body.strip() or body.lstrip().startswith("#"):
                continue
            width = len(body) - len(body.lstrip())
            if width == 0:
                break
            if indent is None:
                indent = width
            if width == indent:
                key = re.match(r"""^\s*(?:-\s*)?['"]?([A-Za-z_]+)['"]?\s*:?""", body)
                if key:
                    events.add(key.group(1))
        return events or None
    return None

def describe(run):
    return (f"run {run.get('id')} ({run.get('event')}, attempt {run.get('run_attempt') or 1} "
            f"started {format_time(attempt_start(run))}): {run.get('html_url')}")

def check_runs(owner, repo, workflow, triggers, label, now):
    """Reports the workflow's recent runs that did not complete (see the top of this file).
    `label` names the workflow and its triggers in every line."""
    branch = default_branch(owner, repo)
    if branch is None:
        return
    since = now - timedelta(days=LOOKBACK_DAYS)
    fetched_since = now - timedelta(days=FETCH_DAYS)
    runs = get_pages(owner, repo, f"/actions/workflows/{workflow['id']}/runs",
                     {"branch": branch, "created": f">={format_time(fetched_since)}"}, "workflow_runs")
    if runs is None:
        return
    runs = [r for r in runs if r.get("event") not in PULL_REQUEST_EVENTS]
    recent = [r for r in runs if r.get("status") != "completed" or attempt_start(r) >= since]
    if not recent:
        if triggers == {"workflow_call"}:
            print(f"ℹ️ [{owner}/{repo}] {label} is a reusable workflow: its jobs run as part of the "
                  f"runs of the workflows that call it, checked there")
        else:
            # the triggers say whether a run was due: one without a schedule runs only when
            # pushed to or started by hand
            print(f"ℹ️ [{owner}/{repo}] {label} has no run on {branch} since {format_time(since)}")
        return

    ran_starts = [attempt_start(r) for r in runs if ran_to_end(r)]
    problems = []
    for run in recent:
        why = IGNORED_RUNS.get((owner, repo, run.get("id")))
        if why is not None:
            print(f"ℹ️ [{owner}/{repo}] {label} run ignored ({why}): {describe(run)}")
            continue
        if run.get("status") != "completed":
            hours = (now - attempt_start(run)).total_seconds() / 3600
            if hours > STUCK_HOURS:
                problems.append(f"is STUCK ({run.get('status')} for {hours:.1f} h): {describe(run)}")
        elif not completed_ok(run):
            start = attempt_start(run)
            if not any(s > start for s in ran_starts) and not superseded(owner, repo, run):
                problems.append(f"did not complete ({run.get('conclusion') or 'no conclusion'}): {describe(run)}")

    if problems:
        for p in problems:
            problem(f"⚠️ [{owner}/{repo}] {label} run {p}")
    else:
        latest = max(recent, key=attempt_start)
        state = latest.get("conclusion") if latest.get("status") == "completed" else latest.get("status")
        print(f"✅ [{owner}/{repo}] {label}: {len(recent)} run(s) since {format_time(since)}, "
              f"all completed or running; the latest is {state}")

def repo_header(owner, repo):
    """A banner naming the repository and its Actions page, ahead of its workflows' lines."""
    url = f"https://github.com/{owner}/{repo}/actions"
    bar = "*" * (len(url) + 6)
    return f"\n{bar}\n** {owner}/{repo}\n** {url}\n{bar}"

def check_repo(owner, repo, now):
    print(repo_header(owner, repo))
    workflows = get_pages(owner, repo, "/actions/workflows", {}, "workflows")
    if workflows is None:
        return
    # GitHub's own (Pages, Dependabot, ...) are listed under dynamic/ rather than .github/workflows
    workflows = [w for w in workflows if not (w.get("path") or "").startswith("dynamic/")]
    if not workflows:
        problem(f"❌ [{owner}/{repo}] No workflows found")
        return

    branch = default_branch(owner, repo)
    for workflow in workflows:
        name = workflow.get("name")
        state = workflow.get("state") or "unknown"
        try:
            # every line names the workflow's triggers, read from its file on the default branch
            triggers = workflow_triggers(owner, repo, workflow, branch) if branch else None
            label = f"Workflow '{name}' (on: {', '.join(sorted(triggers)) if triggers else 'unknown'})"
            if state == "active":
                check_runs(owner, repo, workflow, triggers, label, now)
            elif state == "disabled_manually":
                print(f"ℹ️ [{owner}/{repo}] {label} is disabled by hand")
            else:
                problem(f"⚠️ [{owner}/{repo}] {label} is not active (state: {state})")
        except Exception as e:
            # e.g. a field with an unexpected value: report it and go on with the others
            problem(f"❌ [{owner}/{repo}] Checking workflow '{name}' failed: {e!r}")

# === Main ===
def main():
    now = datetime.now(timezone.utc)
    for (owner, repo) in REPOS_TO_CHECK:
        try:
            check_repo(owner, repo, now)
        except Exception as e:
            problem(f"❌ [{owner}/{repo}] Checking the repository failed: {e!r}")

    sys.exit(1 if had_problems else 0)

if __name__ == "__main__":
    main()
