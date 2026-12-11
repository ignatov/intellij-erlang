"""Unit tests of delta.py: python3 -m unittest discover -s scripts/coverage -p 'test_*.py' -v"""

import contextlib
import io
import json
import os
import subprocess
import tempfile
import textwrap
import unittest

import delta

SRC = 'src/org/intellij/erlang/Foo.java'
TEST = 'tests/org/intellij/erlang/FooTest.java'


def diff(*parts):
    return '\n'.join(textwrap.dedent(p).strip('\n') for p in parts) + '\n'


def modified(path, *hunks):
    return 'diff --git a/%s b/%s\nindex 1..2 100644\n--- a/%s\n+++ b/%s\n%s' % (path, path, path, path, '\n'.join(hunks))


def deleted(path, lines=3):
    return ('diff --git a/%s b/%s\ndeleted file mode 100644\nindex 1..0\n--- a/%s\n+++ /dev/null\n@@ -1,%d +0,0 @@\n%s'
            % (path, path, path, lines, '\n'.join('-x' for _ in range(lines))))


def report(lines):
    """A JaCoCo report with Foo.java: {line: (missed instructions, covered instructions, covered branches)}."""
    body = ''.join('<line nr="%d" mi="%d" ci="%d" mb="0" cb="%d"/>' % (nr, mi, ci, cb)
                   for nr, (mi, ci, cb) in sorted(lines.items()))
    return ('<report name="r"><package name="org/intellij/erlang"><sourcefile name="Foo.java">%s</sourcefile>'
            '</package></report>' % body)


def results(*cases):
    return '<testsuite name="FooTest">%s</testsuite>' % ''.join(
        '<testcase name="%s" classname="FooTest" time="1.5">%s</testcase>' % (name, inner) for name, inner in cases)


class DeltaTestCase(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)

    def side(self, name, lines, cases):
        root = os.path.join(self.dir.name, name)
        os.makedirs(os.path.join(root, os.path.dirname(SRC)))
        os.makedirs(os.path.join(root, 'results'))
        for path, text in ((SRC, ''), ('report.xml', report(lines)), ('results/TEST-FooTest.xml', results(*cases))):
            with open(os.path.join(root, path), 'w', encoding='utf-8') as f:
                f.write(text)
        return {'root': root, 'runs': [(os.path.join(root, 'report.xml'), os.path.join(root, 'results'))]}

    def result(self, text, base, head):
        files = delta.parse_diff(text)
        kind, why = delta.shape(files)
        return delta.result_of(kind, why, files, {'base': base, 'head': head})


class ShapeTest(unittest.TestCase):
    def shape(self, text):
        return delta.shape(delta.parse_diff(text))[0]

    def test_only_src_is_simplify(self):
        self.assertEqual('simplify', self.shape(modified(SRC, '@@ -3,2 +3 @@', '-a', '-b', '+c')))

    def test_only_removals_in_tests_and_test_data_is_prune(self):
        self.assertEqual('prune', self.shape(diff(modified(TEST, '@@ -10,4 +9,0 @@', '-a', '-b', '-c', '-d'),
                                                  deleted('testData/parser/Old name.erl'))))

    def test_test_data_that_loses_lines_but_stays_is_no_prune(self):
        self.assertEqual('none', self.shape(modified('testData/parser/a.txt', '@@ -10 +9,0 @@', '-a')))

    def test_an_added_test_line_is_no_prune(self):
        self.assertEqual('none', self.shape(modified(TEST, '@@ -10,4 +10 @@', '-a', '-b', '-c', '-d', '+e')))

    def test_a_new_test_data_file_is_no_prune(self):
        added = 'diff --git a/testData/a.erl b/testData/a.erl\nnew file mode 100644\n--- /dev/null\n+++ b/testData/a.erl'
        self.assertEqual('none', self.shape(diff(deleted(TEST), added)))

    def test_a_replaced_binary_file_is_no_prune_and_a_deleted_one_is(self):
        binary = 'diff --git a/testData/a.beam b/testData/a.beam\n%sBinary files a/testData/a.beam and %s differ'
        self.assertEqual('none', self.shape(binary % ('index 1..2\n', 'b/testData/a.beam')))
        self.assertEqual('prune', self.shape(binary % ('deleted file mode 100644\n', '/dev/null')))

    def test_src_with_tests_and_other_files_are_none(self):
        self.assertEqual('none', self.shape(diff(modified(SRC, '@@ -3 +2,0 @@', '-a'), deleted(TEST))))
        self.assertEqual('none', self.shape(modified('build.gradle', '@@ -3 +2,0 @@', '-a')))
        self.assertEqual('none', self.shape(''))

    def test_a_quoted_file_name_is_none(self):
        self.assertEqual('none', self.shape('diff --git "a/src/a\\tb" "b/src/a\\tb"\ndeleted file mode 100644'))

    def test_the_diff_of_git_is_read(self):
        with tempfile.TemporaryDirectory() as root:
            def git(*args):
                return subprocess.run(('git', '-c', 'user.name=t', '-c', 'user.email=t@example.com') + args, cwd=root,
                                      check=True, capture_output=True, text=True).stdout
            os.makedirs(os.path.join(root, 'tests'))
            for name, text in (('tests/a b.java', '1\n2\n3\n'), ('tests/gone.txt', 'x\n')):
                with open(os.path.join(root, name), 'w') as f:
                    f.write(text)
            git('init', '-q')
            git('add', '.')
            git('commit', '-q', '-m', 'base')
            with open(os.path.join(root, 'tests/a b.java'), 'w') as f:
                f.write('1\n3\n')
            os.remove(os.path.join(root, 'tests/gone.txt'))
            files = delta.parse_diff(git('-c', 'core.quotePath=false', 'diff', '--no-renames', '-U0', 'HEAD'))
        self.assertEqual([('tests/a b.java', 'modified', 0, 1), ('tests/gone.txt', 'deleted', 0, 1)],
                         [(f['path'], f['status'], f['added'], f['deleted']) for f in files])
        self.assertEqual('prune', delta.shape(files)[0])


class FollowTest(unittest.TestCase):
    def test_lines_move_by_the_hunks_before_them(self):
        # 3 lines added after line 2, line 10 replaced by two, lines 20-21 deleted.
        to_head = delta.follow([(2, 0, 3, 3), (10, 1, 13, 2), (20, 2, 23, 0)])
        self.assertEqual([1, 2, 6, 12, None, 15, 23, None, None, 24],
                         [to_head(n) for n in (1, 2, 3, 9, 10, 11, 19, 20, 21, 22)])


class PruneTest(DeltaTestCase):
    BOTH = (('testA', ''), ('testB', ''))

    def test_a_removed_test_that_changes_no_coverage_is_ok(self):
        lines = {5: (0, 3, 2), 6: (4, 0, 0)}
        r = self.result(modified(TEST, '@@ -10,2 +9,0 @@', '-a', '-b'),
                        self.side('base', lines, self.BOTH), self.side('head', lines, self.BOTH[:1]))
        self.assertTrue(r['ok'], r['problems'])
        self.assertEqual(['FooTest.testB'], r['removed_tests'])
        self.assertEqual((2, 1, 3, 2), (r['tests_base'], r['tests_head'], r['seconds_base'], r['seconds_head']))

    def test_lost_lines_and_branches_are_named(self):
        r = self.result(deleted(TEST), self.side('base', {5: (0, 3, 2), 6: (0, 4, 0), 7: (0, 1, 0)}, self.BOTH),
                        self.side('head', {5: (0, 3, 1), 6: (4, 0, 0), 7: (0, 1, 0)}, self.BOTH[:1]))
        self.assertFalse(r['ok'])
        self.assertEqual(({SRC: [[6, 6]]}, {SRC: [[5, 5]]}), (r['lost_lines'], r['lost_branches']))
        self.assertIn('1 lines of src/ are no longer executed: %s:6' % SRC, r['problems'])

    def test_a_test_class_that_is_cut_while_all_its_tests_still_run_is_not_ok(self):
        # A deleted assertion, or a class that the test task does not run: nothing shows what was removed.
        lines = {5: (0, 3, 0)}
        r = self.result(modified(TEST, '@@ -20 +19,0 @@', '-    assertEquals(1, f());'),
                        self.side('base', lines, self.BOTH), self.side('head', lines, self.BOTH))
        self.assertEqual(([TEST], False), (r['untouched_classes'], r['ok']))
        self.assertEqual([], delta.untouched_classes(delta.parse_diff(deleted(TEST)), ['org.x.FooTest$Inner.testA']))
        self.assertEqual([TEST], delta.untouched_classes(delta.parse_diff(deleted(TEST)), ['org.x.MyFooTest.testA']))

    def test_an_unreadable_base_still_gives_a_result(self):
        head = self.side('head', {5: (0, 3, 0)}, self.BOTH)
        path, target = os.path.join(self.dir.name, 'c.diff'), os.path.join(self.dir.name, 'd.json')
        with open(path, 'w', encoding='utf-8') as f:
            f.write(deleted(TEST))
        with contextlib.redirect_stdout(io.StringIO()):
            delta.main(['compare', '--diff', path, '--json', target, '--base-root', head['root'],
                        '--base-report', 'missing.xml', '--base-results', head['runs'][0][1], '--head-root',
                        head['root'], '--head-report', head['runs'][0][0], '--head-results', head['runs'][0][1]])
        with open(target, encoding='utf-8') as f:
            self.assertFalse(json.load(f)['ok'])

    def test_a_failed_test_of_the_head_and_an_unreadable_side_are_not_ok(self):
        lines = {5: (0, 3, 0)}
        base = self.side('base', lines, self.BOTH)
        r = self.result(deleted(TEST), base, self.side('head', lines, (('testA', '<failure/>'),)))
        self.assertEqual(['1 tests of the head failed'], r['problems'])
        r = self.result(deleted(TEST), base, {'root': base['root'], 'runs': [('missing.xml', base['runs'][0][1])]})
        self.assertFalse(r['ok'])
        self.assertIn('the head could not be read', r['problems'][0])


    def test_a_line_that_only_some_runs_execute_is_not_lost(self):
        steady, flaky = {5: (0, 3, 2), 6: (0, 4, 0)}, {5: (0, 3, 1), 6: (4, 0, 0)}
        base, again = self.side('base', steady, self.BOTH), self.side('base2', flaky, self.BOTH)
        head, retry = self.side('head', flaky, self.BOTH[:1]), self.side('head2', steady, self.BOTH[:1])
        self.assertFalse(self.result(deleted(TEST), base, head)['ok'])
        # The base executed lines 5 and 6 fully in one run only, so they are not what its tests execute for sure.
        two = {'root': base['root'], 'runs': base['runs'] + again['runs']}
        self.assertTrue(self.result(deleted(TEST), two, head)['ok'])
        # A second run of the head executed them.
        r = self.result(deleted(TEST), base, {'root': head['root'], 'runs': head['runs'] + retry['runs']})
        self.assertEqual((True, 1, 2), (r['ok'], r['runs_base'], r['runs_head']))


class SimplifyTest(DeltaTestCase):
    CASES = (('testA', ''),)
    # Lines 3-4 of the base become line 3 of the head, so line 6 of the base is line 5 of the head.
    DIFF = modified(SRC, '@@ -3,2 +3 @@', '-a', '-b', '+c')

    def test_lines_are_followed_through_the_diff(self):
        r = self.result(self.DIFF, self.side('base', {3: (0, 1, 0), 4: (0, 1, 0), 6: (0, 2, 0), 8: (2, 0, 0)},
                                             self.CASES),
                        self.side('head', {3: (0, 1, 0), 5: (0, 2, 0), 7: (2, 0, 0)}, self.CASES))
        self.assertTrue(r['ok'], r['problems'])

    def test_a_changed_line_that_no_test_executes_and_a_lost_line_are_named(self):
        r = self.result(self.DIFF, self.side('base', {3: (0, 1, 0), 6: (0, 2, 0)}, self.CASES),
                        self.side('head', {3: (1, 0, 0), 5: (2, 0, 0)}, self.CASES))
        self.assertEqual(({SRC: [[3, 3]]}, {SRC: [[5, 5]]}), (r['changed_uncovered'], r['lost_lines']))
        self.assertFalse(r['ok'])

    def test_deleted_code_that_no_test_executed_is_named(self):
        r = self.result(modified(SRC, '@@ -10,3 +9,0 @@', '-a', '-b', '-c'),
                        self.side('base', {9: (0, 1, 0), 10: (2, 0, 0), 11: (0, 1, 0), 12: (3, 0, 0)}, self.CASES),
                        self.side('head', {9: (0, 1, 0)}, self.CASES))
        self.assertEqual(({SRC: [[10, 10], [12, 12]]}, False), (r['deleted_uncovered'], r['ok']))

    def test_a_test_that_no_longer_runs_is_not_ok(self):
        lines = {9: (0, 1, 0)}
        r = self.result(self.DIFF, self.side('base', lines, self.CASES + (('testB', ''),)),
                        self.side('head', lines, self.CASES))
        self.assertEqual(['1 tests no longer ran: FooTest.testB'], r['problems'])


class MainTest(DeltaTestCase):
    def test_compare_writes_the_json_and_shape_prints_one_word(self):
        lines = {5: (0, 3, 0)}
        base, head = self.side('base', lines, (('testA', ''),)), self.side('head', lines, (('testA', ''),))
        path = os.path.join(self.dir.name, 'changes.diff')
        with open(path, 'w', encoding='utf-8') as f:
            f.write(deleted('testData/a.erl'))
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            delta.main(['shape', '--diff', path])
        self.assertEqual('prune\n', out.getvalue())
        target = os.path.join(self.dir.name, 'delta.json')
        args = [a for side, s in (('base', base), ('head', head))
                for a in ('--%s-root' % side, s['root'], '--%s-report' % side, s['runs'][0][0],
                          '--%s-results' % side, s['runs'][0][1], '--' + side, side + '-sha')]
        with contextlib.redirect_stdout(io.StringIO()):
            delta.main(['compare', '--diff', path, '--json', target] + args)
        with open(target, encoding='utf-8') as f:
            written = json.load(f)
        self.assertEqual(('prune', True, 'base-sha', 'head-sha'),
                         (written['shape'], written['ok'], written['base'], written['head']))


if __name__ == '__main__':
    unittest.main()
