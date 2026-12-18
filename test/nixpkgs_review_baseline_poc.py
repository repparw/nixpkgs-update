#!/usr/bin/env python3
"""Research-only synthetic counterexample and reference model for nixpkgs-review baseline caching.

NOTE: This script is a synthetic research model only and does NOT establish worker-path
savings. Pinned `nixpkgs-review 4.0.0` exposes no CLI interface to consume a cached
baseline evaluation. A native cache interface must first be validated in `nixpkgs-review`
itself (covering revision invalidation on resolved `branch_rev` and inventory invalidation
across evaluation options, tool versions, schema, and integrity checks) before revisiting
`nixpkgs-update` integration.

Uses a tiny synthetic 4-package Git repository (no full-tree Nixpkgs evaluations) to:
1. Reproduce the failing counterexample showing why caching on `mergeBase` or
   approximating review with `--package` (`-p`) breaks `nixpkgs-review rev` 4.0.0 parity.
2. Model the invalidation contract required for a future native `nixpkgs-review` baseline
   cache keyed on the resolved baseline commit (`branch_rev = fetch_refs(remote, branch)`),
   normalized eval options, and tool identity, with atomic writes, integrity checks,
   corrupt-entry fallback, changed-settings invalidation, and concurrent writers.
"""
from __future__ import annotations

import concurrent.futures
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

SCHEMA_VERSION = 1


def git(repo: Path, *args: str) -> str:
    res = subprocess.run(
        ["git", *args],
        cwd=repo,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=True,
    )
    return res.stdout.strip()


def eval_synthetic_tree(repo: Path, rev: str, extra_config: str) -> dict[str, str]:
    """Deterministic synthetic package evaluator modeling nixpkgs-review list_packages()."""
    raw = git(repo, "show", f"{rev}:packages.json")
    spec = json.loads(raw)
    allow_broken = "allowBroken = true" in extra_config
    outpaths: dict[str, str] = {}
    for name, meta in sorted(spec.items()):
        if meta.get("broken", False) and not allow_broken:
            continue
        dep_hashes = [
            f"{dep}:{spec[dep]['version']}" for dep in sorted(meta.get("deps", []))
        ]
        material = f"{name}|{meta['version']}|{','.join(dep_hashes)}|{extra_config}"
        digest = hashlib.sha256(material.encode()).hexdigest()[:16]
        outpaths[name] = f"/nix/store/{digest}-{name}-{meta['version']}"
    return outpaths


def diff_packages(old: dict[str, str], new: dict[str, str]) -> list[str]:
    """Identical to nixpkgs_review.review.differences(): new or changed store_path."""
    return sorted(
        attr for attr, path in new.items() if attr not in old or old[attr] != path
    )


def render_report_md(commit: str, changed: list[str], only_packages: list[str] | None = None) -> str:
    cmd = "nixpkgs-review"
    if only_packages:
        cmd += " --package " + " --package ".join(only_packages)
    lines = [
        "## `nixpkgs-review` result",
        f"Command: `{cmd}`",
        f"Commit: `{commit}`",
        f"Built: {', '.join(changed)}",
    ]
    return "\n".join(lines) + "\n"


def cache_key(base_rev: str, options: dict[str, str], tool_id: str) -> str:
    canonical = json.dumps(
        {
            "schemaVersion": SCHEMA_VERSION,
            "baseRev": base_rev.lower(),
            "options": sorted(options.items()),
            "toolIdentity": tool_id,
        },
        sort_keys=True,
        separators=(",", ":"),
    ).encode()
    return hashlib.sha256(canonical).hexdigest()


def write_cache_atomic(
    cache_dir: Path, base_rev: str, options: dict[str, str], tool_id: str, payload: dict[str, str]
) -> Path:
    cache_dir.mkdir(parents=True, exist_ok=True)
    payload_str = json.dumps(payload, sort_keys=True, separators=(",", ":"))
    entry = {
        "schemaVersion": SCHEMA_VERSION,
        "status": "complete",
        "baseRev": base_rev.lower(),
        "options": sorted(options.items()),
        "toolIdentity": tool_id,
        "payloadSha256": hashlib.sha256(payload_str.encode()).hexdigest(),
        "payload": payload_str,
    }
    target = cache_dir / f"{cache_key(base_rev, options, tool_id)}.json"
    fd, tmp_name = tempfile.mkstemp(prefix="baseline-", suffix=".json.tmp", dir=cache_dir)
    tmp_path = Path(tmp_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            json.dump(entry, fh, sort_keys=True)
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp_path, target)
    except Exception:
        tmp_path.unlink(missing_ok=True)
        raise
    return target


def read_cache_checked(
    cache_dir: Path, base_rev: str, options: dict[str, str], tool_id: str
) -> tuple[str, dict[str, str] | None]:
    target = cache_dir / f"{cache_key(base_rev, options, tool_id)}.json"
    if not target.exists():
        return ("miss", None)
    try:
        entry = json.loads(target.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return ("corrupt", None)
    if entry.get("schemaVersion") != SCHEMA_VERSION:
        return ("stale", None)
    if entry.get("status") != "complete":
        return ("incomplete", None)
    if (
        entry.get("baseRev") != base_rev.lower()
        or entry.get("options") != [list(x) for x in sorted(options.items())]
        or entry.get("toolIdentity") != tool_id
    ):
        return ("metadata-mismatch", None)
    payload_str = entry.get("payload", "")
    if hashlib.sha256(payload_str.encode()).hexdigest() != entry.get("payloadSha256"):
        return ("checksum-mismatch", None)
    return ("hit", json.loads(payload_str))


def build_synthetic_repo(root: Path) -> tuple[str, str, str, str]:
    repo = root / "nixpkgs"
    repo.mkdir()
    git(repo, "init", "-qb", "master")
    git(repo, "config", "user.name", "poc")
    git(repo, "config", "user.email", "poc@example.invalid")

    # Commit M (mergeBase): demo=1.0, unrelated=1.0, leaf=1.0
    (repo / "packages.json").write_text(
        json.dumps(
            {
                "demo": {"version": "1.0", "deps": []},
                "unrelated": {"version": "1.0", "deps": []},
                "leaf": {"version": "1.0", "deps": []},
                "brokenpkg": {"version": "1.0", "deps": ["demo"], "broken": True},
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    git(repo, "add", "packages.json")
    git(repo, "commit", "-qm", "mergeBase M")
    merge_base = git(repo, "rev-parse", "HEAD")

    # Commit T (upstream master tip ahead of M):
    # adds reverse dependency `revdep` depending on `demo`, and bumps `unrelated` to 1.1
    (repo / "packages.json").write_text(
        json.dumps(
            {
                "demo": {"version": "1.0", "deps": []},
                "revdep": {"version": "1.0", "deps": ["demo"]},
                "unrelated": {"version": "1.1", "deps": []},
                "leaf": {"version": "1.0", "deps": []},
                "brokenpkg": {"version": "1.0", "deps": ["demo"], "broken": True},
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    git(repo, "commit", "-am", "upstream master T: add revdep and bump unrelated")
    master_tip = git(repo, "rev-parse", "HEAD")

    # PR 1 commit C1 branched from mergeBase M: updates demo 1.0 -> 2.0
    git(repo, "checkout", "-qb", "pr-demo", merge_base)
    pkgs_c1 = json.loads((repo / "packages.json").read_text(encoding="utf-8"))
    pkgs_c1["demo"]["version"] = "2.0"
    (repo / "packages.json").write_text(json.dumps(pkgs_c1, indent=2) + "\n", encoding="utf-8")
    git(repo, "commit", "-am", "demo: 1.0 -> 2.0")
    commit_c1 = git(repo, "rev-parse", "HEAD")

    # PR 2 commit C2 branched from mergeBase M: updates leaf 1.0 -> 2.0
    git(repo, "checkout", "-qb", "pr-leaf", merge_base)
    pkgs_c2 = json.loads((repo / "packages.json").read_text(encoding="utf-8"))
    pkgs_c2["leaf"]["version"] = "2.0"
    (repo / "packages.json").write_text(json.dumps(pkgs_c2, indent=2) + "\n", encoding="utf-8")
    git(repo, "commit", "-am", "leaf: 1.0 -> 2.0")
    commit_c2 = git(repo, "rev-parse", "HEAD")

    return merge_base, master_tip, commit_c1, commit_c2


def merge_synthetic(repo: Path, base_rev: str, head_rev: str, branch_name: str) -> str:
    """Create the merged tree that nixpkgs-review rev evaluates (merge head into branch_rev)."""
    base_pkgs = json.loads(git(repo, "show", f"{base_rev}:packages.json"))
    parent_pkgs = json.loads(git(repo, "show", f"{head_rev}^1:packages.json"))
    head_pkgs = json.loads(git(repo, "show", f"{head_rev}:packages.json"))
    merged = dict(base_pkgs)
    for k, v in head_pkgs.items():
        if parent_pkgs.get(k) != v:
            merged[k] = v
    git(repo, "checkout", "-qb", branch_name, base_rev)
    (repo / "packages.json").write_text(json.dumps(merged, indent=2) + "\n", encoding="utf-8")
    git(repo, "commit", "-am", f"merge {head_rev[:7]} into {base_rev[:7]}")
    return git(repo, "rev-parse", "HEAD")


def main() -> None:
    with tempfile.TemporaryDirectory(prefix="npr-poc-") as tmp:
        root = Path(tmp)
        repo = root / "nixpkgs"
        cache_dir = root / "baseline-cache"
        merge_base, master_tip, c1, c2 = build_synthetic_repo(root)
        merged_c1 = merge_synthetic(repo, master_tip, c1, "merged-c1")
        merged_c2 = merge_synthetic(repo, master_tip, c2, "merged-c2")

        prod_opts = {
            "extra-nixpkgs-config": "{ allowBroken = false; }",
            "num-eval-workers": "3",
            "max-memory-size": "4096",
        }
        tool_id = "nixpkgs-review-4.0.0"

        # ------------------------------------------------------------------
        # 1. Failing counterexamples
        # ------------------------------------------------------------------
        stock_base = eval_synthetic_tree(repo, master_tip, prod_opts["extra-nixpkgs-config"])
        stock_c1_merged = eval_synthetic_tree(repo, merged_c1, prod_opts["extra-nixpkgs-config"])
        stock_c1_changed = diff_packages(stock_base, stock_c1_merged)
        assert stock_c1_changed == ["demo", "revdep"], stock_c1_changed

        # Counterexample A: keying/evaluating on mergeBase M vs commit C1 misses `revdep`
        naive_m_base = eval_synthetic_tree(repo, merge_base, prod_opts["extra-nixpkgs-config"])
        naive_c1_only = eval_synthetic_tree(repo, c1, prod_opts["extra-nixpkgs-config"])
        naive_m_vs_c1 = diff_packages(naive_m_base, naive_c1_only)
        assert naive_m_vs_c1 == ["demo"], naive_m_vs_c1
        assert naive_m_vs_c1 != stock_c1_changed

        # Counterexample B: comparing cached mergeBase M against merge(T, C1) falsely includes `unrelated`
        naive_m_vs_merged = diff_packages(naive_m_base, stock_c1_merged)
        assert "unrelated" in naive_m_vs_merged
        assert naive_m_vs_merged != stock_c1_changed

        # Counterexample C: passing `-p demo` changes report.md and drops `revdep`
        stock_report = render_report_md(c1, stock_c1_changed)
        approx_report = render_report_md(c1, ["demo"], only_packages=["demo"])
        assert approx_report != stock_report

        # ------------------------------------------------------------------
        # 2. Isolated Proof of Concept keyed on resolved branch_rev (master_tip)
        # ------------------------------------------------------------------
        eval_calls = 0

        def run_cached_review(branch_rev: str, head_rev: str, merged_rev: str, opts: dict[str, str]) -> tuple[list[str], str, str]:
            nonlocal eval_calls
            status, cached = read_cache_checked(cache_dir, branch_rev, opts, tool_id)
            if status == "hit" and cached is not None:
                base_pkgs = cached
            else:
                eval_calls += 1
                base_pkgs = eval_synthetic_tree(repo, branch_rev, opts["extra-nixpkgs-config"])
                write_cache_atomic(cache_dir, branch_rev, opts, tool_id, base_pkgs)
            eval_calls += 1
            merged_pkgs = eval_synthetic_tree(repo, merged_rev, opts["extra-nixpkgs-config"])
            changed = diff_packages(base_pkgs, merged_pkgs)
            return changed, render_report_md(head_rev, changed), status

        t0 = time.monotonic()
        c1_changed, c1_report, c1_status = run_cached_review(master_tip, c1, merged_c1, prod_opts)
        c2_changed, c2_report, c2_status = run_cached_review(master_tip, c2, merged_c2, prod_opts)
        elapsed_ms = (time.monotonic() - t0) * 1000

        stock_c2_changed = diff_packages(
            stock_base, eval_synthetic_tree(repo, merged_c2, prod_opts["extra-nixpkgs-config"])
        )
        assert c1_status == "miss"
        assert c2_status == "hit"
        assert eval_calls == 3, f"expected 3 evals (2 cold + 1 warm), got {eval_calls}"
        assert c1_changed == stock_c1_changed
        assert c1_report == stock_report
        assert c2_changed == stock_c2_changed
        assert c2_report == render_report_md(c2, stock_c2_changed)

        # Changed settings must miss cache and evaluate with new config (including brokenpkg)
        broken_opts = dict(prod_opts, **{"extra-nixpkgs-config": "{ allowBroken = true; }"})
        c1_broken_changed, _, c1_broken_status = run_cached_review(master_tip, c1, merged_c1, broken_opts)
        assert c1_broken_status == "miss"
        assert c1_broken_changed == ["brokenpkg", "demo", "revdep"]

        # Corrupt cache entry must fall back cleanly
        target = cache_dir / f"{cache_key(master_tip, prod_opts, tool_id)}.json"
        target.write_text("{corrupt", encoding="utf-8")
        c2_after_corrupt, _, corrupt_status = run_cached_review(master_tip, c2, merged_c2, prod_opts)
        assert corrupt_status == "corrupt"
        assert c2_after_corrupt == stock_c2_changed

        # Simultaneous writers must never produce partial/corrupt reads
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            futs = [
                pool.submit(write_cache_atomic, cache_dir, master_tip, prod_opts, tool_id, stock_base)
                for _ in range(16)
            ]
            for fut in futs:
                fut.result()
        status_after_conc, _ = read_cache_checked(cache_dir, master_tip, prod_opts, tool_id)
        assert status_after_conc == "hit"
        assert not list(cache_dir.glob("*.tmp"))

        print("COUNTEREXAMPLE_1_M_VS_C1:", naive_m_vs_c1, "!= stock", stock_c1_changed)
        print("COUNTEREXAMPLE_2_M_VS_MERGED:", naive_m_vs_merged, "!= stock", stock_c1_changed)
        print("COUNTEREXAMPLE_3_PACKAGE_FLAG: report.md differs and drops revdep")
        print(
            f"POC_VERIFIED: 2 PRs on shared branch_rev -> evals=3/4 (25% saved across 2 PRs, 50% on warm hit), "
            f"parity=100%, changed_settings=miss, corrupt=fallback, concurrent_writers=ok ({elapsed_ms:.2f}ms)"
        )


if __name__ == "__main__":
    main()
