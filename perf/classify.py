"""Count completed jobs and the first outcome after post-diff evaluation."""
from collections import Counter
from pathlib import Path
import json
import re
import sys


def classify(log):
    for job in re.split(r"(?m)^\[options\] ", log)[1:]:
        if len(re.findall(r"(?m)^\[result\] (?:Failed to update|Success updating) \S+", job)) != 1:
            yield "incomplete"
            continue
        yield "complete"
        diff = job.partition("\nDiff after rewrites:\n")[2]
        _, found, tail = diff.partition("\n[outpaths] eval start\n")
        if not found:
            continue
        yield "post_diff"
        _, ended, after = ("\n" + tail).partition("\n[outpaths] eval end\n")
        if not ended:
            yield "eval_unfinished"
        elif after.startswith("Successfully finished processing\n"):
            yield "build_pass"
        elif after.startswith("Python package with too many package rebuilds"):
            yield "python_skip"
        elif after.startswith("Update edits cause no rebuilds."):
            yield "zero_rebuilds"
        elif re.match(r"Received ExitFailure [0-9]+ when running\nRaw command: nix-build ", after):
            yield "build_failure"
        else:
            yield "other"


if __name__ == "__main__":
    if not sys.argv[1:]:
        raise SystemExit("pass the six worker stdout files for one UTC day")
    totals = Counter()
    for filename in sys.argv[1:]:
        totals.update(classify(Path(filename).read_text(errors="replace")))
    print(json.dumps(totals, sort_keys=True))
