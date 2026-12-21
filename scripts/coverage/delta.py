"""What a pull request that only simplifies src/, or only removes tests, does to the coverage of src/.

    python3 scripts/coverage/delta.py shape --diff changes.diff
    python3 scripts/coverage/delta.py compare --diff changes.diff --base-root <tree> --head-root <tree>
        --base-report <xml> --head-report <xml> --base-results <dir> --head-results <dir> --json delta.json

`changes.diff` is `git -c core.quotePath=false diff --no-renames -U0 <base> <head>`. The reports are the JaCoCo XML
reports of `./gradlew test -Pcoverage` on the two commits, the results are their `build/test-results/test`.

`shape` prints one word:
- `simplify`: every changed file is under src/. The tests are the same on both sides, so they tell whether the
  behaviour changed.
- `prune`: every changed file is under tests/ or testData/ and no line is added: files are deleted, or lines are
  deleted from test classes (`*.java`). src/ is the same on both sides, so its coverage tells what the removed tests
  were worth.
- `none`: anything else; nothing is compared.

`compare` prints a short text and writes, with --json, what the two runs differ in:
- `lost_lines`, `lost_branches`: lines of src/ that the tests of the base executed and those of the head do not, and
  lines on which the head takes fewer branches. A line of the base is followed into the head through the diff; lines
  that the diff deletes or replaces have no place in the head and are not compared.
- `changed_uncovered`: lines of src/ that the diff adds or replaces and that hold code no test of the head executes.
- `deleted_uncovered`: lines of src/ that the diff deletes or replaces and that held code no test of the base
  executed, in the line numbers of the base. The tests say nothing about such a change.
- `untouched_classes` (prune): test classes that the diff deletes or cuts although every test that ran on the base
  still runs: a class that `test` does not run (the compilation tests), a helper, or lines deleted inside tests that
  stay, which may be their assertions.
- `removed_tests`, `added_tests`: test methods (`Class.method`) that ran on one side only.
- A side may have several runs (repeat --base-report and --base-results, or the head ones). Some lines are executed
  only in some runs of the same commit (2026-12-08: up to 2 lines and 5 branches of src/ between two runs of master).
  With several runs a line of the base counts when every run executed it, and a line of the head when any run did.
- `ok` is false when any of these is not empty (for `prune`, removed tests are the point and do not count), when a
  test of the head failed, or when a side could not be read; `problems` says why.

"Executed" means that a test ran the line, not that a test checked what it does. The script is one file without
imports of its neighbours: the CI job runs the copy of the base commit, not the one of the pull request.
"""

import argparse
import json
import os
import re
import sys
import xml.etree.ElementTree as ET

SOURCE_ROOT = 'src/'
TEST_ROOTS = ('tests/', 'testData/')
HUNK = re.compile(r'@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@')
# How many entries of a list the text shows before it says "and N more".
MAX_LISTED = 12


def header_path(rest):
    """The path of `diff --git a/<path> b/<path>` made with --no-renames, where both paths are the same, so the line
    splits in the middle whatever the path contains. None for a quoted or otherwise unreadable header."""
    half = (len(rest) - 5) // 2
    if len(rest) < 7 or (len(rest) - 5) % 2 or not rest.startswith('a/') or rest[2 + half:2 + half + 3] != ' b/':
        return None
    path = rest[2:2 + half]
    return path if rest[5 + half:] == path else None


def parse_diff(text):
    """[{"path", "status", "binary", "added", "deleted", "hunks": [(old start, old count, new start, new count)]}] of
    a git diff made with --no-renames -U0. status is "added", "deleted" or "modified"; added and deleted count lines.
    A file whose header cannot be read has the path None."""
    files, current, in_hunks = [], None, False
    for line in text.splitlines():
        if line.startswith('diff --git '):
            current, in_hunks = {'path': header_path(line[len('diff --git '):]), 'status': 'modified',
                                 'binary': False, 'added': 0, 'deleted': 0, 'hunks': []}, False
            files.append(current)
        elif current is None:
            continue
        elif line.startswith('@@'):
            in_hunks = True
            m = HUNK.match(line)
            if m:
                old_count = int(m.group(2)) if m.group(2) is not None else 1
                new_count = int(m.group(4)) if m.group(4) is not None else 1
                current['hunks'].append((int(m.group(1)), old_count, int(m.group(3)), new_count))
                current['added'] += new_count
                current['deleted'] += old_count
        elif in_hunks:
            continue
        elif line.startswith('new file mode'):
            current['status'] = 'added'
        elif line.startswith('deleted file mode'):
            current['status'] = 'deleted'
        elif line.startswith('Binary files ') or line.startswith('GIT binary patch'):
            current['binary'] = True
    return files


def shape(files):
    """("simplify" | "prune" | "none", why) of a parsed diff."""
    if not files:
        return 'none', 'the diff changes no file'
    if any(f['path'] is None for f in files):
        return 'none', 'a file name of the diff cannot be read'
    paths = [f['path'] for f in files]
    if all(p.startswith(SOURCE_ROOT) for p in paths):
        return 'simplify', 'every changed file is under %s' % SOURCE_ROOT
    if all(p.startswith(TEST_ROOTS) for p in paths):
        adds = [f['path'] for f in files
                if f['status'] == 'added' or f['added'] or (f['binary'] and f['status'] != 'deleted')]
        if adds:
            return 'none', 'tests or test data are added or replaced: %s' % listed(adds)
        # A line deleted from test data changes what a test that stays expects.
        cut = [f['path'] for f in files if f['status'] != 'deleted' and not f['path'].endswith('.java')]
        if cut:
            return 'none', 'files that are not test classes lose lines but stay: %s' % listed(cut)
        return 'prune', 'every changed file is under tests/ or testData/ and nothing is added'
    return 'none', 'files under src/ and elsewhere change together, or files outside src/, tests/ and testData/'


def follow(hunks):
    """A function that gives the line of the head for a line of the base, or None for a line that the diff deletes or
    replaces. Lines before, between and after the hunks move by what the hunks before them added and deleted."""
    spans = sorted(hunks)

    def to_head(line):
        shift = 0
        for old_start, old_count, new_start, new_count in spans:
            # A side without lines names the line before the change as its start, so the next line is one further.
            old_next = old_start + old_count if old_count else old_start + 1
            new_next = new_start + new_count if new_count else new_start + 1
            if line < (old_start if old_count else old_next):
                break
            if line < old_next:
                return None
            shift = new_next - old_next
        return line + shift
    return to_head


def coverage(report_path, root):
    """{"src/<package>/<file>": {line: (executed, branches taken)}} of the lines that hold code, from a JaCoCo XML
    report, for the source files that the tree at root has under src/."""
    result = {}
    for package in ET.parse(report_path).getroot().findall('package'):
        for source in package.findall('sourcefile'):
            path = SOURCE_ROOT + package.get('name') + '/' + source.get('name')
            if not os.path.isfile(os.path.join(root, path)):
                continue
            result[path] = {int(line.get('nr')): (int(line.get('ci', '0')) > 0, int(line.get('cb', '0')))
                            for line in source.findall('line')}
    return result


def merged(reports, steady):
    """One coverage() result of several runs of the same commit. steady: a line counts as executed only when every
    run executed it, with the fewest branches any run took (the base: what the tests execute for sure). Otherwise it
    counts when any run executed it, with the most branches (the head: what the tests can execute). So a line that
    only some runs execute, as code that races with a background task does, is never reported as lost."""
    result = {}
    for path in set().union(*reports) if reports else ():
        runs = [r[path] for r in reports if path in r]
        lines = {}
        for nr in set().union(*runs):
            seen = [r[nr] for r in runs if nr in r]
            pick, least = (all, min) if steady else (any, max)
            lines[nr] = (pick(e for e, _ in seen), least(t for _, t in seen))
        result[path] = lines
    return result


def tests(directory):
    """({"Class.method" of the tests that ran}, number of failed tests, seconds) from the JUnit XML files of Gradle."""
    ran, failed, seconds = set(), 0, 0.0
    for name in sorted(os.listdir(directory)):
        if not (name.startswith('TEST-') and name.endswith('.xml')):
            continue
        try:
            root = ET.parse(os.path.join(directory, name)).getroot()
        except (OSError, ET.ParseError):
            continue
        for case in root.iter('testcase'):
            if case.find('skipped') is not None:
                continue
            ran.add('%s.%s' % (case.get('classname'), case.get('name')))
            if case.find('failure') is not None or case.find('error') is not None:
                failed += 1
            try:
                seconds += float(case.get('time') or 0)
            except ValueError:
                pass
    return ran, failed, seconds


def ranges(numbers):
    result = []
    for n in sorted(set(numbers)):
        if result and n == result[-1][1] + 1:
            result[-1][1] = n
        else:
            result.append([n, n])
    return result


def compare(files, base, head):
    """The differences of two coverage() results: lost_lines, lost_branches and changed_uncovered as
    {path: [[start, end]]} in the line numbers of the head, and the number of lines gained."""
    by_path = {f['path']: f for f in files if f['path']}
    lost_lines, lost_branches, gained = {}, {}, 0
    for path, lines in base.items():
        changed = by_path.get(path)
        if path not in head or (changed and changed['status'] == 'deleted'):
            continue
        to_head = follow(changed['hunks']) if changed else (lambda n: n)
        gone, fewer = [], []
        for nr, (executed, taken) in lines.items():
            there = head[path].get(to_head(nr))
            if there is None:
                continue
            if executed and not there[0]:
                gone.append(to_head(nr))
            elif taken > there[1]:
                fewer.append(to_head(nr))
            elif there[0] and not executed:
                gained += 1
        if gone:
            lost_lines[path] = ranges(gone)
        if fewer:
            lost_branches[path] = ranges(fewer)
    changed_uncovered, deleted_uncovered = {}, {}
    for path, f in by_path.items():
        if not path.startswith(SOURCE_ROOT):
            continue
        old = [n for start, count, _, _ in f['hunks'] for n in range(start, start + count)]
        unseen = [n for n in old if base.get(path, {}).get(n, (True, 0))[0] is False]
        if unseen:
            deleted_uncovered[path] = ranges(unseen)
        if f['status'] == 'deleted' or path not in head:
            continue
        new = [n for _, _, start, count in f['hunks'] for n in range(start, start + count)]
        missed = [n for n in new if head[path].get(n, (True, 0))[0] is False]
        if missed:
            changed_uncovered[path] = ranges(missed)
    return {'lost_lines': lost_lines, 'lost_branches': lost_branches, 'changed_uncovered': changed_uncovered,
            'deleted_uncovered': deleted_uncovered, 'gained_lines': gained}


def untouched_classes(files, removed):
    """The test classes (`tests/.../X.java`) that the diff deletes or deletes lines from while no test of X is among
    the removed ones. removed: "package.X.method" names; a test of a nested class is "package.X$Y.method"."""
    result = []
    for f in files:
        path = f['path'] or ''
        if not (path.startswith('tests/') and path.endswith('.java')):
            continue
        simple = path[:-len('.java')].rsplit('/', 1)[-1]
        if not any(re.search(r'(^|\.)%s(\$[^.]*)?\.[^.]+$' % re.escape(simple), name) for name in removed):
            result.append(path)
    return sorted(result)


def count(places):
    return sum(end - start + 1 for spans in places.values() for start, end in spans)


def listed(names):
    names = list(names)
    more = len(names) - MAX_LISTED
    return ', '.join(names[:MAX_LISTED]) + (' and %d more' % more if more > 0 else '')


def places_text(places):
    return listed('%s:%s' % (path, ','.join(str(a) if a == b else '%d-%d' % (a, b) for a, b in spans))
                  for path, spans in sorted(places.items()))


def result_of(kind, why, files, sides):
    """The result of compare for the JSON file. sides: {"base" | "head": {"root", "runs": [(report, results)]}}; the
    runs of a side are merged (merged), and its tests are those that ran in any of them."""
    result = {'shape': kind, 'why': why, 'ok': False, 'problems': []}
    if kind == 'none':
        result['problems'].append('not compared: %s' % why)
        return result
    read = {}
    for side in ('base', 'head'):
        try:
            runs = [(coverage(report, sides[side]['root']),) + tests(results) for report, results in sides[side]['runs']]
        except (OSError, ET.ParseError) as e:
            result['problems'].append('the %s could not be read: %s' % (side, e))
            continue
        cov = merged([r[0] for r in runs], side == 'base')
        ran = set().union(*(r[1] for r in runs)) if all(r[1] for r in runs) else set()
        failed, seconds = max([r[2] for r in runs] or [0]), sum(r[3] for r in runs) / max(len(runs), 1)
        result['runs_' + side] = len(runs)
        if not ran:
            result['problems'].append('no test of the %s ran' % side)
            continue
        read[side] = (cov, ran)
        result['tests_' + side], result['failed_' + side], result['seconds_' + side] = len(ran), failed, round(seconds)
    if len(read) < 2:
        return result
    result.update(compare(files, read['base'][0], read['head'][0]))
    result['removed_tests'] = sorted(read['base'][1] - read['head'][1])
    result['added_tests'] = sorted(read['head'][1] - read['base'][1])
    if result['failed_head']:
        result['problems'].append('%d tests of the head failed' % result['failed_head'])
    for key, what in (('lost_lines', 'lines of src/ are no longer executed'),
                      ('lost_branches', 'lines of src/ have fewer branches taken'),
                      ('changed_uncovered', 'changed lines of src/ are executed by no test'),
                      ('deleted_uncovered', 'deleted or replaced lines of src/ were executed by no test')):
        if result[key]:
            result['problems'].append('%d %s: %s' % (count(result[key]), what, places_text(result[key])))
    if kind == 'simplify':
        for key, what in (('removed_tests', 'no longer ran'), ('added_tests', 'ran only on the head')):
            if result[key]:
                result['problems'].append('%d tests %s: %s' % (len(result[key]), what, listed(result[key])))
    else:
        result['untouched_classes'] = untouched_classes(files, result['removed_tests'])
        if result['untouched_classes']:
            result['problems'].append('%d test classes lose lines or go, but every test of them that ran still runs: '
                                      '%s' % (len(result['untouched_classes']), listed(result['untouched_classes'])))
    result['ok'] = not result['problems']
    return result


def text_of(result):
    lines = ['coverage delta (%s): %s' % (result['shape'], 'ok' if result['ok'] else 'not ok')]
    if 'tests_head' in result and 'tests_base' in result:
        lines.append('tests: %d on the base (%d s), %d on the head (%d s), %d removed, %d added' % (
            result['tests_base'], result['seconds_base'], result['tests_head'], result['seconds_head'],
            len(result.get('removed_tests', [])), len(result.get('added_tests', []))))
    if 'gained_lines' in result:
        lines.append('lines of src/ executed only on the head: %d' % result['gained_lines'])
    lines += ['- ' + p for p in result['problems']]
    return '\n'.join(lines)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    sub = parser.add_subparsers(dest='command', required=True)
    for name in ('shape', 'compare'):
        p = sub.add_parser(name)
        p.add_argument('--diff', required=True)
        if name == 'compare':
            for side in ('base', 'head'):
                p.add_argument('--%s-root' % side, required=True)
                p.add_argument('--%s-report' % side, required=True, action='append',
                               help='once per run of the %s; the runs are merged' % side)
                p.add_argument('--%s-results' % side, required=True, action='append')
                p.add_argument('--' + side, default='', help='the commit of the %s, for the JSON' % side)
            p.add_argument('--json')
    args = parser.parse_args(argv)
    with open(args.diff, encoding='utf-8', errors='replace') as f:
        files = parse_diff(f.read())
    kind, why = shape(files)
    if args.command == 'shape':
        print(kind)
        print(why, file=sys.stderr)
        return 0
    if len(args.base_report) != len(args.base_results) or len(args.head_report) != len(args.head_results):
        parser.error('each --base-report and --head-report needs its --base-results and --head-results')
    result = result_of(kind, why, files, {
        'base': {'root': args.base_root, 'runs': list(zip(args.base_report, args.base_results))},
        'head': {'root': args.head_root, 'runs': list(zip(args.head_report, args.head_results))}})
    result['base'], result['head'] = args.base, args.head
    print(text_of(result))
    if args.json:
        with open(args.json, 'w', encoding='utf-8') as f:
            json.dump(result, f, indent=1, sort_keys=True)
            f.write('\n')
    return 0


if __name__ == '__main__':
    sys.exit(main())
