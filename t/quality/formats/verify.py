import json
import re
import shutil
import sys
import tempfile
import tomllib
from pathlib import Path

import yaml

if sys.version_info[:3] != (3, 14, 10) or yaml.__version__ != "6.0.4":
    raise SystemExit("requires Python 3.14.10 and PyYAML 6.0.4")

ROOT = Path(sys.argv[1])
TARGETS = ("claude", "codex", "pi", "other")
COMMON = "## First\n\nFirst instruction.\n\n## Second\n\nSecond instruction.\n"
CODEX = COMMON + "\n## Codex only\n\nUse the codex path.\n"
SKILL = "See [guide](references/guide.md).\n"
REFERENCE = "## Details\n\nReference text.\n"
RUN = "Run now.\n"
AGENT = 'Say "hello".\n\n## Next\n\n日本語.\n'
EXPECTED = {
    "claude/CLAUDE.md": COMMON,
    "codex/AGENTS.md": CODEX,
    "pi/AGENTS.md": COMMON,
    "other/AGENTS.md": COMMON,
    "docs/start.md": "# Start\n\nSize: 600mm. See [end](end.md#result).\n",
    "docs/end.md": "# End\n\n## Result\n\nLabel: 日本語.\n",
}
for target in TARGETS:
    EXPECTED[f"{target}/skills/demo/SKILL.md"] = SKILL
    EXPECTED[f"{target}/skills/demo/references/guide.md"] = REFERENCE
for target in ("codex", "pi", "other"):
    EXPECTED[f"{target}/skills/run/SKILL.md"] = RUN
EXPECTED["claude/commands/run.md"] = RUN
EXPECTED["claude/agents/helper.md"] = AGENT

SKILL_META = {"name": "demo", "description": 'A "quoted" 日本語 skill.', "metadata": {"version": "true"}}
FRONTMATTER = {f"{target}/skills/demo/SKILL.md": SKILL_META for target in TARGETS}
FRONTMATTER.update({f"{target}/skills/run/SKILL.md": {"name": "run", "description": "Run it."} for target in ("codex", "pi", "other")})
FRONTMATTER["claude/commands/run.md"] = {"argument-hint": "[file]", "description": "Run it."}
FRONTMATTER["claude/agents/helper.md"] = {"name": "helper", "description": "A helper."}
EXTRA = {"facts.json", "codex/agents/helper.toml", "codex/skills/demo/agents/openai.yaml"}


def check(root):
    paths = {str(path.relative_to(root)) for path in root.rglob("*") if path.is_file()}
    assert paths == set(EXPECTED) | EXTRA, f"files: {paths ^ (set(EXPECTED) | EXTRA)}"
    for name in EXPECTED:
        text = (root / name).read_text(encoding="utf-8")
        for destination in re.findall(r"\]\(([^)]+)\)", text):
            path, _, fragment = destination.partition("#")
            linked = (root / name).parent / path
            assert linked.is_file(), f"missing reference: {name}: {destination}"
            if fragment:
                headings = re.findall(r"^#+ (.+)$", linked.read_text(encoding="utf-8"), re.MULTILINE)
                assert fragment in [heading.lower().replace(" ", "-") for heading in headings], f"missing heading: {name}: {destination}"
    for name, expected in EXPECTED.items():
        text = (root / name).read_text(encoding="utf-8")
        if name in FRONTMATTER:
            assert text.startswith("---\n")
            metadata, text = text[4:].split("\n---\n", 1)
            if name == "claude/commands/run.md":
                # The published argument-hint syntax deliberately uses bare brackets.
                assert metadata.startswith("argument-hint: [file]\n")
                metadata = metadata.replace("argument-hint: [file]", 'argument-hint: "[file]"', 1)
            assert yaml.safe_load(metadata) == FRONTMATTER[name], f"metadata: {name}"
            text = text.removeprefix("\n")
        assert text == expected, f"content: {name}"
    facts = json.loads((root / "facts.json").read_text(encoding="utf-8"))
    assert facts == {"size": "600mm", "label": "日本語"}
    agent = tomllib.loads((root / "codex/agents/helper.toml").read_text(encoding="utf-8"))
    assert agent == {"name": "helper", "description": "A helper.", "model_reasoning_effort": "medium", "developer_instructions": AGENT}
    policy = yaml.safe_load((root / "codex/skills/demo/agents/openai.yaml").read_text(encoding="utf-8"))
    assert policy == {"policy": {"allow_implicit_invocation": False}}, "policy value or type"
    assert type(policy["policy"]["allow_implicit_invocation"]) is bool


check(ROOT)
with tempfile.TemporaryDirectory() as directory:
    copy = Path(directory) / "output"
    for name, reason, mutate in (
        ("target leakage", "content: pi/AGENTS.md", lambda root: (root / "pi/AGENTS.md").write_text(CODEX, encoding="utf-8")),
        ("type change", "policy value or type", lambda root: (root / "codex/skills/demo/agents/openai.yaml").write_text('policy:\n  allow_implicit_invocation: "false"\n', encoding="utf-8")),
        ("broken reference", "missing heading", lambda root: (root / "docs/end.md").write_text("# End\n\n## Gone\n", encoding="utf-8")),
    ):
        shutil.copytree(ROOT, copy)
        mutate(copy)
        try:
            check(copy)
        except (AssertionError, ValueError, KeyError) as error:
            if reason not in str(error):
                raise
            print(f"detected {name}: {error}")
        else:
            raise SystemExit(f"missed {name}")
        shutil.rmtree(copy)
print("all four formats matched")
