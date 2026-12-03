#!/usr/bin/env bash
# Stop hook: non-blocking fmt/clippy report, only when Rust or grammar files have uncommitted changes.
cd "${CLAUDE_PROJECT_DIR:-.}" || exit 0
[ -z "$(git status --porcelain -- '*.rs' '*.lalrpop')" ] && exit 0

fmt_files=$(cargo fmt --check -- -l 2>/dev/null | tr '\\' '/' | sed "s|^.*/bfg-prolog/||" | sort -u | tr '\n' ' ')
clippy=$(cargo clippy -q --all-targets --message-format=short 2>&1)
clippy_rc=$?

FMT="$fmt_files" CLIPPY="$clippy" RC="$clippy_rc" python -c '
import json, os, re
parts = []
fmt = os.environ["FMT"].strip()
if fmt:
    parts.append("fmt: unformatted -> " + fmt)
lines = os.environ["CLIPPY"].splitlines()
diags = [l for l in lines if re.search(r":\d+:\d+: (warning|error)", l)]
errors = [l for l in diags if ": error" in l]
if os.environ["RC"] != "0":
    parts.append("clippy FAILED (%d errors):\n  " % len(errors) + "\n  ".join((errors or lines)[:5]))
elif diags:
    parts.append("clippy: %d warnings" % len(diags))
print(json.dumps({"systemMessage": "[rust-check] " + (" | ".join(parts) if parts else "fmt + clippy clean")}))
'
exit 0
