"""Identify complete Git diffs that only edit independently validated prose."""

import json
import os
import re
import subprocess
import sys


def git(*args):
    return subprocess.check_output(["git", *args])


def headline(page):
    # Only the text before the decorative period may change.
    opening = '<h1 id="wei-title">'
    period = '<span class="period">.</span>'
    if page.count(opening) != 1:
        return None
    prefix, _, rest = page.partition(opening)
    title, closing, suffix = rest.partition("</h1>")
    if not closing or not title.endswith(period):
        return None
    text = title.removesuffix(period)
    if not text.strip() or not re.fullmatch(r"[^<>&]+", text):
        return None
    return prefix, suffix


def prose_diff(base, head):
    raw = git("diff", "--raw", "--no-abbrev", "--no-renames", "-z", base, head, "--")
    fields = raw.split(b"\0")[:-1]
    if not fields or len(fields) % 2:
        return False
    for header, path in zip(fields[::2], fields[1::2]):
        old_mode, new_mode, old, new, status = header.split()
        if (old_mode, new_mode, status) != (b":100644", b"100644", b"M"):
            return False
        knowledge = re.fullmatch(rb"docs/knowledge/[a-z0-9-]+\.md", path)
        if path in (
            b"docs/knowledge/index.md",
            b"docs/knowledge/fuzzing.md",
            b"docs/knowledge/release-gates.md",
        ):
            return False
        if not knowledge and path != b"landing/index.html":
            return False
        contents = [git("cat-file", "blob", blob).decode("utf-8") for blob in (old, new)]
        if any(not body.strip() or "\0" in body for body in contents):
            return False
        if path == b"landing/index.html":
            before, after = map(headline, contents)
            if before is None or after != before:
                return False
    return True


def commit(sha):
    if not re.fullmatch("[0-9a-f]{40}", sha):
        raise ValueError("invalid commit ID")
    if git("cat-file", "-t", sha).strip() != b"commit":
        raise ValueError("unavailable commit")
    return sha


def classify():
    with open(os.environ["GITHUB_EVENT_PATH"]) as payload:
        event = json.load(payload)
    checked = git("rev-parse", "HEAD").decode().strip()
    if checked != os.environ["GITHUB_SHA"]:
        return False
    if os.environ["GITHUB_EVENT_NAME"] == "push":
        before, after = commit(event["before"]), commit(event["after"])
        return (checked == after and git("merge-base", before, after).decode().strip() == before
                and prose_diff(before, after))
    if os.environ["GITHUB_EVENT_NAME"] == "pull_request":
        pr = event["pull_request"]
        base, head = commit(pr["base"]["sha"]), commit(pr["head"]["sha"])
        parents = git("show", "-s", "--format=%P", checked).decode().split()
        if parents != [base, head]:
            return False
        ancestors = git("merge-base", "--all", base, head).decode().split()
        return len(ancestors) == 1 and prose_diff(ancestors[0], head) and prose_diff(base, checked)
    return False


if __name__ == "__main__":
    try:
        prose = classify()
    except (KeyError, TypeError, ValueError, OSError, subprocess.CalledProcessError) as error:
        print(f"Diff unavailable, running full CI ({type(error).__name__})", file=sys.stderr)
        prose = False
    print("true" if prose else "false")
