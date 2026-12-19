import pathlib
import re
import subprocess
import sys
import tempfile

binary = sys.argv[1]
project = '''(project :actions (:push)
 :dimensions ((:owner :own :other) (:branch :default :topic))
 :exhaustive (:push)
 :constraints ((constraint "section" :kinds (:skill) :verdict :require :subject (:section "Use") "Needed."))
 :facts (("width" "400mm")) :guarded-facts ("width"))'''
instructions = '''(instructions "C"
 (rule "general" :action :push :verdict :allow "Allow.")
 (rule "narrow" :action :push :when ((:owner :other) (:branch :default)) :verdict :forbid :overrides ("general") "Forbid."))'''
skill = '''(skill "demo" :description "Demonstrate." (section "Use" "Read " (ref :skill "demo" "Use") ". Width: " (fact "width") "."))'''
template = '''(template "decision" :kind :page :directory "decisions"
 :fields ((:excludes :label "Excluded" :type :list :disjoint :covers)
          (:covers :label "Covered" :type :list)))'''
files = {"project.lisp": project, "instructions/C.lisp": instructions,
         "skills/demo/SKILL.lisp": skill, "templates/decision.lisp": template,
         "decisions/a.lisp": '(decision "a" :excludes ("stairs") "First.")',
         "decisions/b.lisp": '(decision "b" :covers ("ramps") "Second.")'}


def run(args):
    return subprocess.run([binary, *args], text=True, capture_output=True, timeout=60)


def write(root, sources):
    for path, content in sources.items():
        dest = root / path
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(content, encoding="utf-8")


def expect(result, status, fragment=None):
    combined = result.stdout + result.stderr
    if result.returncode != status or (fragment and fragment not in combined):
        raise AssertionError((status, fragment, result.returncode, combined))


def check_case(sources, fragment=None):
    with tempfile.TemporaryDirectory() as temp:
        base = pathlib.Path(temp)
        write(base / "src", sources)
        result = run(["generate", str(base / "src"), str(base / "out")])
        expect(result, 1 if fragment else 0, fragment)
        return result.stdout + result.stderr


check_case(files)
def changed(path, old, new):
    assert files[path].count(old) == 1
    return {**files, path: files[path].replace(old, new)}

for case, fragment in [
    (changed("skills/demo/SKILL.lisp", 'section "Use"', 'section "Other"'), 'lacks section "Use"'),
    (changed("skills/demo/SKILL.lisp", 'ref :skill "demo"', 'ref :skill "gone"'), 'ref to missing skill "gone"'),
    (changed("decisions/b.lisp", '"ramps"', '"stairs"'), 'states "stairs" in :EXCLUDES'),
    (changed("skills/demo/SKILL.lisp", '(fact "width")', '"400mm"'), 'writes "400mm", the value of fact "width"'),
]:
    check_case(case, fragment)

try:
    check_case(changed("decisions/b.lisp", '"ramps"', '"stairs"'), 'ref to missing skill')
except AssertionError:
    pass
else:
    raise AssertionError("an unrelated diagnostic was accepted")

# Hand-computed oracle: each pair occurs once; the narrow override wins only there.
situations = [("own", "default"), ("own", "topic"),
              ("other", "default"), ("other", "topic")]
for owner, branch in situations:
    when = f'((:owner :{owner}) (:branch :{branch}))'
    scope = f'((:push (:owner :{owner}) (:branch :{branch})))'
    location = f'owner={owner}, branch={branch}'
    conflict = f'''(instructions "C"
      (rule "a" :action :push :verdict :allow "Allow.")
      (rule "b" :action :push :when {when} :verdict :forbid "Forbid."))'''
    narrowed_project = project.replace(':exhaustive (:push)', ':exhaustive ' + scope)
    case = {**files, "project.lisp": narrowed_project, "instructions/C.lisp": conflict}
    output = check_case(case, 'disagree on :PUSH when ' + location)
    assert output.count('disagree on :PUSH when ') == 1
    check_case({**case, "instructions/C.lisp": conflict.replace(':verdict :forbid', ':verdict :forbid :overrides ("a")')})
    missing = []
    for o, b in situations:
        if (o, b) != (owner, branch):
            missing.append(f'(rule "r-{o}-{b}" :action :push :when ((:owner :{o}) (:branch :{b})) :verdict :allow "Allow.")')
    output = check_case({**case, "instructions/C.lisp": '(instructions "C" ' + ' '.join(missing) + ')'},
                        ':PUSH has no rule when ' + location)
    assert output.count(':PUSH has no rule when ') == 1

def check_row(row):
    match = re.fullmatch(r'\S+ (\d+) (\d+) (\d+)', row)
    assert match and int(match[1]) > 0 and match[1] == match[2] and match[3] == "0", row


try:
    check_row("contradicting-rule 0 0 0")
except AssertionError:
    pass
else:
    raise AssertionError("an empty mutant class was accepted")

with tempfile.TemporaryDirectory() as temp:
    source = pathlib.Path(temp) / "src"
    write(source, files)
    results = [run(["mutants", str(source), "--limit", "5", "--jobs", str(jobs)]) for jobs in (1, 2)]
    assert results[0].returncode == results[1].returncode
    assert results[0].stdout == results[1].stdout, (results[0].stdout, results[1].stdout)
    assert results[0].stderr == results[1].stderr
    rows = results[0].stdout.splitlines()
    for name in ("contradicting-rule", "copied-fact"):
        row = next((line for line in rows if line.startswith(name + " ")), "")
        check_row(row)

print("semantic cases and mutant jobs 1/2 passed")
