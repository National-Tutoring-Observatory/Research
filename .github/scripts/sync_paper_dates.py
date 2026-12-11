#!/usr/bin/env python3
"""Put each paper's dates, and its milestones' dates, on the Papers and Publications project.

Every paper epic in this repo has four milestone cards (issues labeled `milestone-card`, each with a
`<!-- nto-card:KEY:STEP -->` marker and a "Milestone card for #N" line). A milestone's date is its venue
milestone's due date minus 6 / 4 / 2 / 0 weeks (abstract, methods + results, draft to NTO, submit),
unless the card's description has its own `Due: YYYY-MM-DD` line.

The script sets two date fields in the org project, adding an issue to the project if it isn't there:

    the paper epic       Start date = its Abstract date,  Target date = its Submit date
    each milestone card  Target date = its own date; Start date = the previous milestone's date
                         (the Abstract card starts and ends on its own date)

so a Roadmap view draws one bar per paper (the "Paper timeline" tab) and, grouped by parent issue, a
chain of four milestones per paper (the "Paper milestones" tab). Cards and papers whose venue has no
date yet are left alone. A value is only written when it differs. SYNC_CARDS=false skips the cards.

Environment:
    GITHUB_TOKEN      reads this repo's issues and milestones (the workflow's own token)
    PROJECT_TOKEN     writes the org project (a token with organization Projects: read and write)
    GITHUB_REPOSITORY owner/repo of the papers' issues (set by GitHub Actions)
    PROJECT_OWNER     the organization that owns the project
    PROJECT_NUMBER    the project's number (36 for Papers and Publications)
    START_FIELD, TARGET_FIELD   field names, default "Start date" and "Target date"
    DRY_RUN=true or --dry-run   print what would change, write nothing

Standard library only.
"""
import datetime as dt
import json
import os
import re
import sys
import urllib.request

API = "https://api.github.com"
OFFSET_DAYS = {"abstract": 42, "methods": 28, "draft": 14, "submit": 0}


def _request(url, token, payload=None):
    req = urllib.request.Request(url, data=None if payload is None else json.dumps(payload).encode())
    req.add_header("Accept", "application/vnd.github+json")
    req.add_header("X-GitHub-Api-Version", "2022-11-28")
    if token:
        req.add_header("Authorization", f"Bearer {token}")
    if payload is not None:
        req.add_header("Content-Type", "application/json")
    with urllib.request.urlopen(req, timeout=60) as r:
        return json.load(r)


def rest_all(path, token):
    """GET every page of a REST list endpoint."""
    out, page = [], 1
    while True:
        sep = "&" if "?" in path else "?"
        got = _request(f"{API}/{path}{sep}per_page=100&page={page}", token)
        out += got
        if len(got) < 100:
            return out
        page += 1


def graphql(query, variables, token):
    res = _request(f"{API}/graphql", token, {"query": query, "variables": variables})
    if res.get("errors"):
        raise RuntimeError("GitHub GraphQL error: " + "; ".join(e.get("message", "?") for e in res["errors"]))
    return res["data"]


# ---------------------------------------------------------------- what the dates should be

STEPS = ["abstract", "methods", "draft", "submit"]


def plan_dates(repo, token, cards_too=True):
    """{issue number: {"start", "target", "title", "node_id", "kind"}} for every paper epic (and, with
    cards_too, every milestone card) whose dates are known."""
    venues = {m["title"]: (m.get("due_on") or "")[:10] for m in rest_all(f"repos/{repo}/milestones?state=all", token)}
    cards = [c for c in rest_all(f"repos/{repo}/issues?state=all&labels=milestone-card", token) if "pull_request" not in c]
    by_epic = {}   # epic number -> {step: card info}
    for c in cards:
        body = c.get("body") or ""
        marker = re.search(r"<!-- nto-card:(\S+) -->", body)
        epic = re.search(r"Milestone card for #(\d+)", body)
        if not marker or not epic:
            continue
        step = marker.group(1).rsplit(":", 1)[1]
        if step not in OFFSET_DAYS:
            continue
        override = re.search(r"^Due:\s*(\d{4}-\d{2}-\d{2})\s*$", body, re.M)
        deadline = venues.get((c.get("milestone") or {}).get("title") or "", "")
        if override:
            day = override.group(1)
        elif deadline:
            day = (dt.date.fromisoformat(deadline) - dt.timedelta(days=OFFSET_DAYS[step])).isoformat()
        else:
            day = ""
        by_epic.setdefault(int(epic.group(1)), {})[step] = {
            "number": c["number"], "title": c["title"], "node_id": c["node_id"], "date": day}

    epics = {i["number"]: i for i in rest_all(f"repos/{repo}/issues?state=all&labels=Paper", token) if "pull_request" not in i}
    plan = {}
    for number, steps in sorted(by_epic.items()):
        first, last = steps.get("abstract", {}).get("date"), steps.get("submit", {}).get("date")
        if first and last:
            issue = epics.get(number) or _request(f"{API}/repos/{repo}/issues/{number}", token)
            plan[number] = {"start": first, "target": last, "title": issue["title"], "node_id": issue["node_id"], "kind": "paper"}
        if not cards_too:
            continue
        prev = ""
        for step in STEPS:
            card = steps.get(step)
            if not card or not card["date"]:
                prev = ""
                continue
            start = prev if prev and prev <= card["date"] else card["date"]
            plan[card["number"]] = {"start": start, "target": card["date"], "title": card["title"],
                                    "node_id": card["node_id"], "kind": "card"}
            prev = card["date"]
    return plan


# ---------------------------------------------------------------- the project

Q_PROJECT = """query($owner:String!, $number:Int!) {
  organization(login:$owner) { projectV2(number:$number) { id title
    fields(first:100) { nodes { ... on ProjectV2FieldCommon { id name dataType } } } } } }"""

Q_ITEMS = """query($id:ID!, $after:String) {
  node(id:$id) { ... on ProjectV2 { items(first:100, after:$after) {
    pageInfo { hasNextPage endCursor }
    nodes { id
      content { ... on Issue { number repository { nameWithOwner } } }
      fieldValues(first:50) { nodes { ... on ProjectV2ItemFieldDateValue { date
        field { ... on ProjectV2FieldCommon { id } } } } } } } } } }"""

M_FIELD = """mutation($project:ID!, $name:String!) {
  createProjectV2Field(input:{projectId:$project, dataType:DATE, name:$name}) {
    projectV2Field { ... on ProjectV2Field { id name } } } }"""

M_ADD = """mutation($project:ID!, $content:ID!) {
  addProjectV2ItemById(input:{projectId:$project, contentId:$content}) { item { id } } }"""

M_SET = """mutation($project:ID!, $item:ID!, $field:ID!, $date:Date!) {
  updateProjectV2ItemFieldValue(input:{projectId:$project, itemId:$item, fieldId:$field, value:{date:$date}}) {
    projectV2Item { id } } }"""


def sync(plan, repo, owner, number, token, names, dry_run, log=print):
    proj = graphql(Q_PROJECT, {"owner": owner, "number": number}, token)["organization"]["projectV2"]
    if proj is None:
        raise RuntimeError(f"Project {owner}#{number} not found, or the token cannot see it.")
    fields = {f["name"]: f for f in proj["fields"]["nodes"] if f}
    field_ids = {}
    for key, name in names.items():
        f = fields.get(name)
        if f and f["dataType"] != "DATE":
            raise RuntimeError(f'The project already has a field "{name}" that is not a date field ({f["dataType"]}).')
        if f:
            field_ids[key] = f["id"]
        elif dry_run:
            log(f'would create date field "{name}"')
            field_ids[key] = f"(new {name})"
        else:
            made = graphql(M_FIELD, {"project": proj["id"], "name": name}, token)
            field_ids[key] = made["createProjectV2Field"]["projectV2Field"]["id"]
            log(f'created date field "{name}"')

    items, after = {}, None
    while True:
        page = graphql(Q_ITEMS, {"id": proj["id"], "after": after}, token)["node"]["items"]
        for it in page["nodes"]:
            c = it.get("content") or {}
            if c.get("number") and (c.get("repository") or {}).get("nameWithOwner", "").lower() == repo.lower():
                values = {v["field"]["id"]: v["date"] for v in it["fieldValues"]["nodes"] if v and v.get("field")}
                items[c["number"]] = {"id": it["id"], "values": values}
        if not page["pageInfo"]["hasNextPage"]:
            break
        after = page["pageInfo"]["endCursor"]

    changed = 0
    for epic, want in plan.items():
        item = items.get(epic)
        if item is None:
            if dry_run:
                log(f"#{epic} {want['title']}: would add to the project")
                item = {"id": None, "values": {}}
            else:
                item_id = graphql(M_ADD, {"project": proj["id"], "content": want["node_id"]}, token)["addProjectV2ItemById"]["item"]["id"]
                item = {"id": item_id, "values": {}}
                log(f"#{epic} {want['title']}: added to the project")
        for key in ("start", "target"):
            have = (item["values"].get(field_ids[key]) or "")[:10]
            if have == want[key]:
                continue
            changed += 1
            log(f"#{epic} {want['title']}: {names[key]} {have or '(empty)'} -> {want[key]}")
            if not dry_run:
                graphql(M_SET, {"project": proj["id"], "item": item["id"], "field": field_ids[key], "date": want[key]}, token)
    papers = sum(1 for p in plan.values() if p.get("kind", "paper") == "paper")
    log(f"{papers} papers and {len(plan) - papers} milestone cards with dates; "
        f"{changed} value(s) {'to change' if dry_run else 'changed'}.")
    return changed


def main():
    dry_run = "--dry-run" in sys.argv or os.environ.get("DRY_RUN", "").lower() == "true"
    repo = os.environ["GITHUB_REPOSITORY"]
    owner = os.environ.get("PROJECT_OWNER") or repo.split("/")[0]
    number = int(os.environ["PROJECT_NUMBER"])
    names = {"start": os.environ.get("START_FIELD") or "Start date",
             "target": os.environ.get("TARGET_FIELD") or "Target date"}
    project_token = os.environ.get("PROJECT_TOKEN")
    if not project_token:
        sys.exit("PROJECT_TOKEN is not set: add a repository secret named PROJECT_TOKEN (see the workflow file).")
    cards_too = os.environ.get("SYNC_CARDS", "true").lower() != "false"
    plan = plan_dates(repo, os.environ.get("GITHUB_TOKEN") or project_token, cards_too)
    sync(plan, repo, owner, number, project_token, names, dry_run)


if __name__ == "__main__":
    main()
