"""Exhaustive, SHA-bound task diff ledger. Also vendored into project CI.

Only Git objects and GitHub JSON are inspected. No project code is executed.

2026-12-03: per-PR change tables and decision fragments (boltzmann-project #61/#62 collisions).
Every agent PR rewrote the one shared `.github/CHANGE_TABLE.md` and appended sequential IDs to
DECISIONS.md, so each merge left every other open agent PR conflicting. A PR's table now lives
at `.github/change-tables/<branch>.md` (table_path); every file there is excluded from the
inventory, and the PR's own table is found by its branch name, so tables that earlier PRs
merged to main are ignored. The legacy `.github/CHANGE_TABLE.md` is still read when this PR
changed it (PRs opened before the switch). Decision fragments under `decisions/` get the same
edit protection as DECISIONS.md.
"""
import argparse
import base64
import difflib
import fnmatch
import hashlib
import html
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
import urllib.error
import urllib.parse
import urllib.request
import zlib

MARKER = '<!-- lab-task-diff-ledger-v1 -->'
CONTEXT = 'task-diff-gate'
SYNC_PROTOCOL = 'Restore universal files to the canonical versions named in bdesmarais/research-lab-manager lab-files/manifest.yaml.'
PROTOCOL = 'Move the completed task to agent-work/done/ and append an accurate Result or Revision report. Record authorized decisions in DECISIONS.md. Produce requested teaching material. Verify and report the work.'
MAX_LEDGER = 32 * 1024 * 1024
HUMANS = {'OWNER', 'MEMBER', 'COLLABORATOR'}
PRESERVE = re.compile(r"\b(do not|don't|never)\s+(?:\w+\s+){0,3}(?:overwrite|edit|modify|change|delete|remove|reword|replace|cut)\b|\bpreserv(?:e|ation)\b|\bprotected\s+(?:text|files?|paths?)\b|\bkeep\b.*\bunchanged\b", re.I)


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, ensure_ascii=True, separators=(',', ':')).encode()).hexdigest()


def git(root, *args):
    p = subprocess.run(['git', '-C', str(root), *args], capture_output=True, check=False)
    if p.returncode:
        raise RuntimeError('git ' + args[0] + ' failed')
    return p.stdout


def blob(root, ref, path):
    return git(root, 'show', f'{ref}:{path}')


def tree(root, ref):
    out = {}
    for row in git(root, 'ls-tree', '-rz', ref).split(b'\0'):
        if row:
            meta, path = row.split(b'\t', 1)
            mode, kind, sha = meta.decode().split()
            out[os.fsdecode(path)] = (mode, kind, sha)
    return out


def inventory(root, base, head):
    """Diff merge-base...head, plus exact base tip binding. No rename heuristics or exclusions."""
    ancestor = git(root, 'merge-base', base, head).decode().strip()
    old, new = tree(root, ancestor), tree(root, head)
    units = []
    for path in sorted(old.keys() | new.keys()):
        before, after = old.get(path), new.get(path)
        if before == after:
            continue
        def add(side, line, content):
            item = {'path': path, 'side': side, 'line': line, 'content': content}
            item['id'] = digest(item)
            units.append(item)
        if (before is None or after is None or before[0:2] != after[0:2]
                or before[1] != 'blob'):
            add('metadata', 0, {'before': before, 'after': after})
        a = blob(root, ancestor, path) if before and before[1] == 'blob' else b''
        b = blob(root, head, path) if after and after[1] == 'blob' else b''
        try:
            if b'\0' in a or b'\0' in b:
                raise UnicodeError()
            aa, bb = re.findall(r'[^\n]*\n|[^\n]+$', a.decode('utf-8')), re.findall(r'[^\n]*\n|[^\n]+$', b.decode('utf-8'))
        except UnicodeError:
            add('binary', 0, {'before': before, 'after': after})
            continue
        for tag, i, j, k, l in difflib.SequenceMatcher(None, aa, bb, autojunk=False).get_opcodes():
            if tag in ('delete', 'replace'):
                for n in range(i, j):
                    add('delete', n + 1, aa[n])
            if tag in ('insert', 'replace'):
                for n in range(k, l):
                    add('add', n + 1, bb[n])
    return {'version': 1, 'base': base, 'head': head, 'merge_base': ancestor, 'units': units}


def task_sources(root, base, branch=None):
    """Original task clauses come from the trusted base, never the report on the PR branch."""
    sources = {'protocol:agent-work': PROTOCOL, 'protocol:universal-files': SYNC_PROTOCOL}
    stem = re.sub(r'-\d{4}-\d{2}-\d{2}$', '', branch.split('/', 1)[-1]) if branch and branch.startswith('agent-work/') else None
    for path, meta in tree(root, base).items():
        if (path.startswith('agent-work/') and path.endswith('.md')
                and path.count('/') == 1 and Path(path).name not in {'README.md', 'TEMPLATE.md'}):
            if not (branch or '').startswith('lab-sync/') and (stem is None or Path(path).stem == stem):
                sources['task:' + path] = blob(root, base, path).decode('utf-8')
        if is_decision_file(path):
            sources['decisions:' + path] = blob(root, base, path).decode('utf-8')
    # Infrastructure/human changes may use an explicit authorized task in the PR's comments.
    return sources


def human(item):
    user = item.get('user') or {}
    return (user.get('type') != 'Bot' and not user.get('login', '').endswith('[bot]')
            and item.get('author_association') in HUMANS)


def revision_sources(api, number):
    candidates = []
    endpoints = [(f'/issues/{number}/comments', 'comment'),
                 (f'/pulls/{number}/reviews', 'review'),
                 (f'/pulls/{number}/comments', 'inline')]
    for endpoint, kind in endpoints:
        for item in api.pages(endpoint):
            text = item.get('body') or ''
            if text.startswith((MARKER, 'Task diff necessity review')) or not human(item):
                continue
            stamp = item.get('submitted_at') or item.get('created_at') or ''
            requested = bool(re.search(r'(?im)^\s*/revise\b', text)) or item.get('state') == 'CHANGES_REQUESTED'
            policy = '```diff-preserve' in text or bool(re.search(r'(?im)^\s*/diff-authorize\b', text))
            candidates.append((kind, item, text, stamp, requested, policy))
    latest_request = max((c[3] for c in candidates if c[4]), default='')
    sources = {}
    for kind, item, text, stamp, requested, policy in candidates:
        if text.strip() and (policy or requested or (latest_request and stamp <= latest_request)):
            sources[f'{kind}:{item["id"]}@{stamp}'] = text
    return sources


def preservation_rules(sources):
    """Machine-readable rules are embedded in authorized task/revision text.

Unencoded preservation instructions block the check, pending explicit policy encoding.
This avoids pretending an English instruction has been enforced by a keyword search.
"""
    rules, unresolved = [], []
    encoded = set()
    for source, text in sources.items():
        for match in re.finditer(r'```diff-preserve\s*\n(.*?)\n```', text, re.S):
            payload = json.loads(match.group(1))
            if not isinstance(payload, list):
                raise ValueError('diff-preserve must contain a JSON list')
            for rule in payload:
                sid = rule.get('source', source)
                quote = rule.get('quote', '')
                if sid not in sources or not quote or quote not in sources[sid]:
                    raise ValueError('preservation rule must quote an authorized clause')
                if rule.get('kind') not in {'path', 'existing', 'text', 'release'}:
                    raise ValueError('unknown preservation rule kind')
                if rule['kind'] in {'path', 'text', 'release'} and not rule.get('paths'):
                    raise ValueError('preservation rule needs paths')
                if rule['kind'] == 'text' and not rule.get('text'):
                    raise ValueError('text preservation needs exact text')
                if rule['kind'] == 'release':
                    authority = rule.get('authorization', '')
                    if not source.startswith(('comment:', 'review:', 'inline:')) or not authority or authority not in text:
                        raise ValueError('release needs an exact authorization in human feedback')
                    if sid.startswith(('comment:', 'review:', 'inline:')) and source.rsplit('@', 1)[-1] <= sid.rsplit('@', 1)[-1]:
                        raise ValueError('release cannot override a newer or simultaneous instruction')
                    rule = dict(rule, release_source=sid, release_quote=quote)
                else:
                    encoded.add((sid, quote.strip()))
                rules.append(dict(rule, rule_source=sid, rule_quote=quote))
    for source, text in sources.items():
        if source.startswith('decisions:'):
            # Existing decision predicates already run in labcheck and the runner. The
            # immutable-entry guard above prevents deleting their instructions/checks.
            # Task/revision preservation rules are compiled independently below.
            continue
        plain = re.sub(r'```diff-preserve\s*\n.*?\n```', '', text, flags=re.S)
        for line in plain.splitlines():
            if PRESERVE.search(line) and not any(s == source and line.strip() in q for s, q in encoded):
                unresolved.append(f'{source}: {line.strip()}')
    return rules, unresolved


def validate(root, inv, sources, ledger):
    failures = []
    if ledger.get('base') != inv['base'] or ledger.get('head') != inv['head']:
        failures.append('ledger is stale after a base or head change')
    if ledger.get('sources_sha256') != digest(sources):
        failures.append('authorized task/revision sources changed')
    expected = {u['id']: u for u in inv['units']}
    seen = set()
    for row in ledger.get('explanations', []):
        sid, quote = row.get('source'), row.get('quote', '')
        if sid not in sources or not quote.strip() or quote not in sources[sid]:
            failures.append('explanation has no exact authorized clause')
        if not isinstance(row.get('necessity'), str) or not row['necessity'].strip():
            failures.append('explanation has no necessity rationale')
        ids = row.get('ids', [])
        if not ids:
            failures.append('explanation covers no diff units')
        for uid in ids:
            if uid not in expected or uid in seen:
                failures.append('unknown or duplicate diff unit ' + str(uid))
            seen.add(uid)
            if uid in expected and (expected[uid]['side'] == 'binary' or re.search(r'\.(pdf|png|jpe?g|svg|csv|tsv|parquet|rds|rda|xlsx|zip)$', expected[uid]['path'], re.I)):
                p = row.get('provenance') or {}
                if not all(p.get(k) for k in ('command', 'inputs', 'verification')):
                    failures.append('binary artifact needs command, inputs and verification provenance')
        for path in row.get('generated_paths', []):
            if path not in {expected[i]['path'] for i in ids if i in expected}:
                failures.append('generated provenance names an uncovered path')
            if not all((row.get('provenance') or {}).get(k) for k in ('command', 'inputs', 'verification')):
                failures.append('generated artifact needs provenance')
    missing = set(expected) - seen
    if missing:
        failures.append(f'{len(missing)} diff units have no task-linked necessity explanation')
    return failures + validate_protections(root, inv, sources)


DECISION_ID = r'D(?:\d+|-[A-Za-z0-9._-]*\d)'


def is_decision_file(path):
    """DECISIONS.md or a per-task fragment decisions/<task>.md (labman/decisions.py)."""
    return path == 'DECISIONS.md' or (path.startswith('decisions/') and path.endswith('.md')
                                      and path.count('/') == 1)


def validate_protections(root, inv, sources):
    failures = []
    for unit in inv['units']:
        if not is_decision_file(unit['path']) or unit['side'] != 'delete':
            continue
        decision_lines = sources.get('decisions:' + unit['path'], '').splitlines()
        if unit['path'] != 'DECISIONS.md' and not decision_lines:
            continue  # a fragment new to this PR: its entries are not accepted decisions yet
        preceding = '\n'.join(decision_lines[:unit['line']])
        ids = re.findall(r'(?m)^## (' + DECISION_ID + r')\b', preceding)
        did = ids[-1] if ids else None
        authorized = did and any(re.search(r'(?<![\w-])' + re.escape(did) + r'\b', text) and re.search(r'\b(supersede|replace|reverse|correct)\w*\b', text, re.I) for sid, text in sources.items() if not sid.startswith('decisions:'))
        if not authorized:
            failures.append('existing decision text changed without explicit decision-ID authorization')
    rules, unresolved = preservation_rules(sources)
    failures += ['preservation instruction needs an authorized diff-preserve rule: ' + s for s in unresolved]
    ancestor = inv['merge_base']
    old, new = tree(root, ancestor), tree(root, inv['head'])
    changed = {u['path'] for u in inv['units']}
    releases = [r for r in rules if r['kind'] == 'release']
    for rule in rules:
        kind = rule['kind']
        if kind == 'release':
            continue
        paths = old.keys() if kind == 'existing' else [p for p in old.keys() | new.keys() if any(fnmatch.fnmatchcase(p, pat) for pat in rule['paths'])]
        paths = [p for p in paths if not any(r['release_source'] == rule['rule_source'] and r['release_quote'] == rule['rule_quote'] and any(fnmatch.fnmatchcase(p, pat) for pat in r['paths']) for r in releases)]
        if kind in {'path', 'existing'}:
            failures += ['protected path changed: ' + p for p in paths if p in changed]
        else:
            needle = rule['text'].encode()
            for p in paths:
                a = blob(root, ancestor, p) if p in old and old[p][1] == 'blob' else b''
                b = blob(root, inv['head'], p) if p in new and new[p][1] == 'blob' else b''
                if a.count(needle) > b.count(needle):
                    failures.append('protected text removed or reworded: ' + p)
    return failures


class Api:
    def __init__(self, repo, token=None, refresh=None):
        if not re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+', repo):
            raise ValueError('invalid repository')
        self.repo = repo
        self.token = token or os.environ['GH_TOKEN']
        # Optional callable returning a fresh token. App installation tokens expire after an hour,
        # and a long change-table review outlived one (gnn #124, 2026-11-18: HTTP 401 at commit).
        self.refresh = refresh

    def call(self, method, path, body=None):
        for attempt in range(2):
            req = urllib.request.Request('https://api.github.com/repos/' + self.repo + path,
                data=json.dumps(body).encode() if body is not None else None, method=method,
                headers={'Authorization': 'Bearer ' + self.token, 'Accept': 'application/vnd.github+json',
                         'X-GitHub-Api-Version': '2022-11-28', 'User-Agent': 'lab-task-diff-gate'})
            try:
                with urllib.request.urlopen(req, timeout=60) as response:
                    raw = response.read()
                    return json.loads(raw) if raw else None
            except urllib.error.HTTPError as exc:
                if exc.code == 401 and attempt == 0 and self.refresh:
                    fresh = self.refresh()
                    if fresh:
                        self.token = fresh
                        continue
                raise

    def pages(self, path):
        rows, page = [], 1
        while True:
            batch = self.call('GET', path + ('&' if '?' in path else '?') + f'per_page=100&page={page}')
            rows.extend(batch)
            if len(batch) < 100:
                return rows
            page += 1


def ledger_bodies(ledger, chunk_size=58000):
    raw = json.dumps(ledger, sort_keys=True, ensure_ascii=True).encode()
    if len(raw) > MAX_LEDGER:
        raise ValueError('ledger exceeds size limit')
    packed = base64.b64encode(zlib.compress(raw)).decode()
    if len(packed) <= chunk_size:
        return [MARKER + '\n' + packed]
    group = hashlib.sha256(packed.encode()).hexdigest()
    parts = [packed[i:i + chunk_size] for i in range(0, len(packed), chunk_size)]
    return [f'{MARKER} part {group} {i + 1}/{len(parts)}\n{part}' for i, part in enumerate(parts)]


def ledger_body(ledger):
    bodies = ledger_bodies(ledger)
    if len(bodies) != 1:
        raise ValueError('use ledger_bodies for a multipart ledger')
    return bodies[0]


def review_bodies(inv, ledger):
    units = {u['id']: u for u in inv['units']}
    header = ('Task diff necessity review\n\nBase `' + inv['base'] + '` · Head `' + inv['head'] +
              '`\n\nReview each necessity explanation against its quoted authorization. '
              'These explanations apply to this commit pair.\n\n')
    blocks = []
    for row in ledger['explanations']:
        groups = {}
        for uid in row['ids']:
            u = units[uid]
            groups.setdefault((u['path'], u['side']), []).append(u['line'])
        locations = []
        for (path, side), lines in groups.items():
            runs = []
            for n in sorted(lines):
                if runs and n == runs[-1][-1] + 1:
                    runs[-1].append(n)
                else:
                    runs.append([n])
            span = ', '.join(str(r[0]) if len(r) == 1 else f'{r[0]}-{r[-1]}' for r in runs)
            locations.append(f'`{path}` {side} {span}')
        block = '\n'.join('- ' + loc for loc in locations)
        block += '\n\nAuthorized clause from `' + row['source'] + '`\n\n> ' + row['quote'].replace('\n', '\n> ')
        block += '\n\n' + row['necessity'] + '\n'
        if row.get('provenance'):
            block += '\n```json\n' + json.dumps(row['provenance'], ensure_ascii=True, indent=2) + '\n```\n'
        blocks.append(block + '\n---\n')
    body = header
    for block in blocks:
        if len(body) + len(block) > 55000 and body != header:
            yield body
            body = header
        body += block
    if body != header:
        yield body


def read_ledger(comments, base, head):
    groups = {}
    for comment in reversed(comments):
        body = comment.get('body') or ''
        if not body.startswith(MARKER):
            continue
        user = comment.get('user') or {}
        if not (human(comment) or user.get('login') == 'desmarais-lab-agent[bot]'):
            continue
        try:
            header, packed = body.split('\n', 1)
            if header != MARKER:
                match = re.fullmatch(re.escape(MARKER) + r' part ([0-9a-f]{64}) (\d+)/(\d+)', header)
                if not match:
                    continue
                group, part, total = match.group(1), int(match.group(2)), int(match.group(3))
                if not 1 <= part <= total <= 1000 or len(packed) > 59000:
                    continue
                key = (group, total)
                chunks = groups.setdefault(key, {})
                chunks.setdefault(part, packed)
                if len(chunks) != total:
                    continue
                packed = ''.join(chunks[i] for i in range(1, total + 1))
                if hashlib.sha256(packed.encode()).hexdigest() != group:
                    continue
            stream = zlib.decompressobj()
            raw = stream.decompress(base64.b64decode(packed, validate=True), MAX_LEDGER + 1)
            if len(raw) > MAX_LEDGER or not stream.eof or stream.unused_data:
                continue
            ledger = json.loads(raw)
            if ledger.get('base') == base and ledger.get('head') == head:
                return ledger
        except (ValueError, zlib.error):
            continue
    return {}


def fetch_objects(root, api, pr):
    # Fetch only objects. Credentials are in the child environment, never argv or log output.
    auth = base64.b64encode(('x-access-token:' + api.token).encode()).decode()
    env = dict(os.environ, GIT_CONFIG_COUNT='1', GIT_CONFIG_KEY_0='http.extraheader',
               GIT_CONFIG_VALUE_0='AUTHORIZATION: basic ' + auth, GIT_TERMINAL_PROMPT='0')
    subprocess.run(['git', 'init', '--bare', str(root)], check=True, capture_output=True)
    subprocess.run(['git', '-C', str(root), 'fetch', '--no-tags',
                    'https://github.com/' + api.repo + '.git',
                    pr['base']['sha'], f'refs/pull/{pr["number"]}/head'],
                   check=True, capture_output=True, env=env, timeout=300)


def git_merge_base_moved(api, pr, base, tip, inv):
    """True when the newer base tip changes this PR's merge base (so the diff may differ)."""
    try:
        cmp = api.call('GET', f"/compare/{tip}...{pr['head']['sha']}")
        return cmp['merge_base_commit']['sha'] != inv['merge_base']
    except Exception:
        return True


def check_pr(api, number):
    pr = api.call('GET', f'/pulls/{number}')
    if pr['state'] != 'open':
        return []
    # Bind to the current base branch, including when it advanced without a PR event.
    base = api.call('GET', '/git/ref/heads/' + urllib.parse.quote(pr['base']['ref'], safe=''))['object']['sha']
    pr['base']['sha'] = base
    head = pr['head']['sha']
    branch = pr['head']['ref']
    agent = (pr['user'].get('type') == 'Bot' or branch.startswith(('agent-work/', 'lab-sync/'))
             or pr.get('title', '').startswith('agent-work:'))
    if not agent:
        api.call('POST', f'/statuses/{head}', {'state': 'success', 'context': CONTEXT,
                 'description': 'Human-authored PR. Change tables are required for agent PRs.'})
        return []
    api.call('POST', f'/statuses/{head}', {'state': 'pending', 'context': CONTEXT,
             'description': 'Checking committed change table coverage'})
    try:
        with tempfile.TemporaryDirectory(prefix='lab-diff-') as tmp:
            fetch_objects(tmp, api, pr)
            inv = inventory(tmp, base, head)
            sources = task_sources(tmp, base, pr['head']['ref'])
            sources.update(revision_sources(api, number))
            failures = validate_table(tmp, inv, sources, branch=pr['head']['ref'])
        # Close the race with updates during validation. The new event checks the new pair.
        fresh = api.call('GET', f'/pulls/{number}')
        tip = api.call('GET', '/git/ref/heads/' + urllib.parse.quote(pr['base']['ref'], safe=''))['object']['sha']
        if fresh['head']['sha'] != head:
            failures.append('head changed during validation')
        elif tip != base and git_merge_base_moved(api, pr, base, tip, inv):
            failures.append('base changed the PR diff during validation; rechecking')
    except Exception as exc:
        failures = [f'validation failed: {type(exc).__name__}: {exc}']
    api.call('POST', f'/statuses/{head}', {'state': 'failure' if failures else 'success',
             'context': CONTEXT, 'description': (failures[0] if failures else 'All changes explained in committed table. Human review required.')[:140]})
    print(json.dumps({'pr': number, 'base': base, 'head': head, 'failures': failures}, ensure_ascii=True))
    return failures


def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest='cmd', required=True)
    local = sub.add_parser('inventory')
    local.add_argument('--repo-dir', default='.')
    local.add_argument('--base', required=True)
    local.add_argument('--head', default='HEAD')
    run = sub.add_parser('github')
    run.add_argument('--repo', default=os.environ.get('GITHUB_REPOSITORY'))
    run.add_argument('--pr', type=int)
    args = p.parse_args()
    if args.cmd == 'inventory':
        base = git(args.repo_dir, 'rev-parse', args.base).decode().strip()
        head = git(args.repo_dir, 'rev-parse', args.head).decode().strip()
        inv = inventory(args.repo_dir, base, head)
        inv['sources'] = task_sources(args.repo_dir, base)
        inv['sources_sha256'] = digest(inv['sources'])
        print(json.dumps(inv, indent=2))
        return
    api = Api(args.repo)
    event = json.loads(Path(os.environ['GITHUB_EVENT_PATH']).read_text())
    if args.pr:
        numbers = [args.pr]
    elif event.get('pull_request'):
        numbers = [event['pull_request']['number']]
    elif (event.get('issue') or {}).get('pull_request'):
        numbers = [event['issue']['number']]
    else:
        numbers = [pr['number'] for pr in api.pages('/pulls?state=open')]
    for number in numbers:
        check_pr(api, number)



# The only coverage exclusions: change tables themselves. No other directory, extension, or
# user-defined exemptions. TABLE_PATH is the legacy shared table (read for PRs opened before
# 2026-12-03); TABLE_DIR holds one table per PR, named for its branch (table_path).
TABLE_PATH = '.github/CHANGE_TABLE.md'
TABLE_DIR = '.github/change-tables/'
TABLE_MARKER = '<!-- lab-change-table-v2 '
TABLE_HEADER = '| File | Side | Changed lines | What changed | Explanation | Diff fingerprint |'


def is_table(path):
    rest = path[len(TABLE_DIR):] if path.startswith(TABLE_DIR) else None
    return path == TABLE_PATH or bool(rest and '/' not in rest and rest.endswith('.md'))


def table_path(branch):
    """The PR's own table: .github/change-tables/<branch without agent-work/>.md."""
    name = branch.split('/', 1)[1] if branch.startswith('agent-work/') else branch
    name = re.sub(r'[^A-Za-z0-9._-]+', '-', name).strip('.-') or 'pr'
    return TABLE_DIR + name + '.md'


def find_table(root, inv, branch=None):
    """Path of this PR's committed table in head, or None. Order: the branch's own table; the
    legacy shared table when this PR changed it; with no branch, the one table file this PR
    changed. Tables other PRs merged to main are unchanged since the merge base, so ignored."""
    new = tree(root, inv['head'])
    if branch and table_path(branch) in new:
        return table_path(branch)
    old = tree(root, inv['merge_base'])
    if TABLE_PATH in new and new.get(TABLE_PATH) != old.get(TABLE_PATH):
        return TABLE_PATH
    if not branch:
        own = [p for p in new if is_table(p) and p != TABLE_PATH and new[p] != old.get(p)]
        if len(own) == 1:
            return own[0]
    return None


def table_inventory(inv):
    return dict(inv, units=[u for u in inv['units'] if not is_table(u['path'])])


def spans(numbers):
    runs = []
    for n in sorted(set(numbers)):
        if runs and n == runs[-1][-1] + 1:
            runs[-1].append(n)
        else:
            runs.append([n])
    return ','.join(str(r[0]) if len(r) == 1 else f'{r[0]}-{r[-1]}' for r in runs)


def cell(value):
    return html.escape(str(value), quote=True).replace('|', '&#124;').replace('\n', '&#10;').replace('\r', '&#13;')


def render_table(inv, explanations):
    """Render the actual machine-checked rows; there is no separate hidden ledger."""
    inv = table_inventory(inv)
    units = {u['id']: u for u in inv['units']}
    metadata = {'base': inv['base'], 'diff_sha256': digest(inv['units'])}
    lines = ['# PR change table', '', TABLE_MARKER + json.dumps(metadata, sort_keys=True) + ' -->', '',
             'Additions use new-file line numbers; deletions use old-file line numbers. Binary and metadata rows describe whole-file changes.', '',
             TABLE_HEADER, '| --- | --- | --- | --- | --- | --- |']
    for explanation in explanations:
        grouped = {}
        for uid in explanation['ids']:
            u = units[uid]
            grouped.setdefault((u['path'], u['side']), []).append(u)
        for (path, side), group in grouped.items():
            group.sort(key=lambda u: u['line'])
            values = [path, side, spans(u['line'] for u in group) if side in {'add', 'delete'} else 'file',
                      explanation['change'], explanation['explanation'], digest([u['id'] for u in group])]
            lines.append('| ' + ' | '.join(cell(v) for v in values) + ' |')
    return '\n'.join(lines) + '\n'


def parse_table(text):
    lines = text.splitlines()
    markers = [line for line in lines if line.startswith(TABLE_MARKER)]
    if len(markers) != 1 or not markers[0].endswith(' -->'):
        raise ValueError('missing or duplicate change table metadata')
    meta = json.loads(markers[0][len(TABLE_MARKER):-4])
    if lines.count(TABLE_HEADER) != 1:
        raise ValueError('missing or duplicate change table header')
    start = lines.index(TABLE_HEADER)
    if start + 1 >= len(lines) or lines[start + 1] != '| --- | --- | --- | --- | --- | --- |':
        raise ValueError('invalid table separator')
    rows = []
    for line in lines[start + 2:]:
        if not line.strip():
            continue
        if not line.startswith('| ') or not line.endswith(' |'):
            raise ValueError('unexpected content after table header')
        fields = [html.unescape(v.strip()) for v in line[1:-1].split('|')]
        if len(fields) != 6:
            raise ValueError('change table row must have six columns')
        rows.append(dict(zip(('path', 'side', 'lines', 'change', 'explanation', 'fingerprint'), fields)))
    return meta, rows


def table_rows(inv, text):
    """Validate selectors against actual changed lines, with bounded range parsing."""
    inv = table_inventory(inv)
    meta, rows = parse_table(text)
    errors, seen, explanations = [], set(), []
    # Bind the table to the PR's own diff (merge-base...head), not to the base tip. Merges into
    # main that do not touch this PR's lines leave the diff, and so the table, unchanged.
    if meta.get('diff_sha256') != digest(inv['units']):
        errors.append('committed change table is stale: the PR diff changed since it was written')
    groups = {}
    for u in inv['units']:
        groups.setdefault((u['path'], u['side']), {})[u['line']] = u
    for row in rows:
        available = groups.get((row['path'], row['side']), {})
        numbers = set()
        if row['side'] in {'binary', 'metadata'} and row['lines'] == 'file':
            numbers = {0}
        elif row['side'] in {'add', 'delete'}:
            for token in row['lines'].split(','):
                if not re.fullmatch(r'[1-9]\d*(?:-[1-9]\d*)?', token):
                    raise ValueError('invalid line range')
                bounds = [int(n) for n in token.split('-')]
                a, b = bounds[0], bounds[-1]
                if b < a or b - a + 1 > len(available):
                    raise ValueError('range includes unchanged or nonexistent lines')
                interval = set(range(a, b + 1))
                if interval & numbers:
                    raise ValueError('duplicate line range')
                numbers.update(interval)
        else:
            raise ValueError('invalid diff side or file selector')
        if not numbers or not numbers <= available.keys():
            raise ValueError('row includes unchanged or nonexistent diff units')
        selected = [available[n] for n in sorted(numbers)]
        ids = [u['id'] for u in selected]
        if set(ids) & seen:
            errors.append('duplicate change table coverage')
        seen.update(ids)
        if row['fingerprint'] != digest(ids):
            errors.append('row fingerprint does not match current changed lines')
        if not row['change'].strip() or not row['explanation'].strip():
            errors.append('every row needs what changed and a brief explanation')
        explanations.append({'ids': ids, 'change': row['change'], 'explanation': row['explanation']})
    missing = {u['id'] for u in inv['units']} - seen
    if missing:
        errors.append(f'{len(missing)} diff units have no committed explanation')
    return errors, explanations


def validate_table(root, inv, sources, text=None, branch=None):
    try:
        if text is None:
            path = find_table(root, inv, branch)
            entry = tree(root, inv['head']).get(path) if path else None
            if not entry or entry[:2] != ('100644', 'blob'):
                return ['commit a regular file at ' + (path or (table_path(branch) if branch else TABLE_PATH))]
            raw = blob(root, inv['head'], path)
            if len(raw) > MAX_LEDGER:
                return ['change table exceeds size limit']
            text = raw.decode('utf-8')
        errors, _ = table_rows(inv, text)
        return errors + validate_protections(root, table_inventory(inv), sources)
    except (ValueError, KeyError, TypeError) as exc:
        return ['invalid change table: ' + str(exc)]


if __name__ == '__main__':
    main()
