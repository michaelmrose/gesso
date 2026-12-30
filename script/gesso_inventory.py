"""Python reference for migration checks against the Babashka inventory."""
import argparse
import ast
from collections import defaultdict
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
GUIDE = "doc/gesso-inventory.txt"
ICONS = "resources/icons/lucide/"
# Explain files whose names alone do not tell a reader where to start.
NOTES = {
    "script/inventory.edn": "Curated file descriptions and cross-cutting topic routes for the Babashka inventory.",
    GUIDE: "File guide and final topic index. Regenerate with bb codex:inventory.",
    ".codex/hooks.json": "Runs the context restoration hook on Codex session compaction.",
    ".gitignore": "Excludes local builds, dependencies, run state and private controller files from Git.",
    "AGENTS.md": "Required plan and source reading, REPL choices, testing and Git delivery rules for Codex.",
    "CHANGELOG.md": "Template change log with example widget releases. Use Git for actual revision history.",
    "LICENSE": "License terms for the Gesso repository.",
    "README.org": "Framework introduction, setup and usage. Start here for project conventions.",
    "bb.edn": "Babashka entry points for builds, REPLs, tests, assurance, qualification and Codex.",
    "deps.edn": "Classpath, dependency versions and CLI aliases for development, tests and deployment.",
    "build.clj": "Builds and publishes the library with release dependency policy checks.",
    "doc/intro.md": "Placeholder for introductory documentation.",
    "doc/claim-proof-obligation-ledger.org": "Revision history of Claim obligations, evidence, controls and open limits. Search by v-number.",
    "doc/single-node-projected-work.md": "Profile scope, operational checkpoint, blockers and proposed implementation order.",
    "doc/claim-profile-selection.md": "Describes Claim profile boundaries, deployment writer duties and review sequence.",
    "doc/gesso-types-r5.1-proposal.org": "Proposed choreographic type system for R5.1. Check implementation separately.",
    "doc/codex-next.md": "Operator instructions for preview, revision batches, private history, resumption and publication.",
    "examples/downstream-note/deps.edn": "Dependency and launch configuration for the standalone downstream note example.",
    "examples/downstream-note/src/downstream/note_browser.cljs": "Configures browser realization for the downstream note application.",
    "formal/PropositionalV1.lean": "Independent Lean syntax, Boolean interpretation and reasoning for the v1 propositional kernel.",
    "resources/.keep": "Keeps the resources directory in version control.",
    "resources/gesso/theme-utilities.css": "Semantic utility classes backed by CSS theme variables.",
    "resources/public/gesso/themes.css": "Assembled theme selectors and variables served to browsers.",
    "resources/public/js/gesso-live.js": "Compiled browser runtime for Gesso Live. Edit the ClojureScript sources.",
    "resources/public/js/gesso-theme.js": "Applies theme choices to the document root in the browser.",
    "script/prepare_qualification_deps.sh": "Prepares qualification dependencies in CI before executing gates.",
    "script/qualify_operational.sh": "Orchestrates the Profile O release build, managed Shard execution and evidence collection.",
    "script/repo_integrity.fish": "Checks repository layout and source versus test namespace boundaries.",
    "script/test_codex_next.py": "Exercises checkout selection, prompts, compaction, session recovery and Git delivery in disposable repos.",
    "src/gesso/assurance/example/claim_release_admission.clj": "Decides whether a qualified Claim candidate may enter private installation. Rechecks source evidence and handles completion reviews.",
    "src/gesso/assurance/operational_database_owner.clj": "Prepares the database owner duty and checks live owner binding against the installed store. Does not prove continuous exclusion.",
    "src/gesso/live/outbox/host.clj": "Starts and tears down the checked single-node Biff handler, XTDB, Live and managed outbox worker in dependency order.",
    "src/gesso/live/token.clj": "Extracts subscription and consistency tokens from request parameters and headers.",
    "src/gesso/live/htmx.clj": "Merges HTMX attributes and SSE subscriptions onto Live fragment owners.",
    "src/gesso/live/core.clj": "Orchestrates Gesso Live creation, subscriptions, dispatch and shutdown.",
    "script/gesso_test.clj": "Selects Gesso test gates and launches the configured test commands.",
    "script/test_manage_repl.py": "Exercises managed nREPL lifecycle and process ownership controls.",
    "script/check_operational_stop.clj": "Checks evidence that interrupted Shard work has stopped before recovery.",
    "script/check_operational_successor.clj": "Checks successor run bindings, source identity and passing outcomes.",
    "script/interrupt_operational.clj": "Supervises a deliberate interruption of active Shard work for recovery testing.",
    "script/measure_operating_envelope.clj": "Runs selected outbox pressure, backlog and slow reader measurements.",
    "script/operational_summary.clj": "Summarizes qualification diagnostics without exposing raw logs or commands.",
    "script/recover_operational.clj": "Coordinates adverse attempt collection, cleanup and recovery.",
    "src/gesso/build/find_path.clj": "Resolves the parent directory of a classpath resource.",
    "src/gesso/build/themes.clj": "Assembles individual theme styles into the public CSS bundle.",
    "src/gesso/core.clj": "Public framework entry points for rendering, responses and component helpers.",
    "src/gesso/theme.clj": "Sets theme attributes and document head resources for server-rendered pages.",
    "src/gesso/hyperscript.clj": "Compiles hs forms to Hyperscript and attaches scripts to Hiccup nodes.",
    "src/gesso/util.clj": "Normalizes component arguments, CSS classes, vectors and keywords.",
    "src/gesso/components/icon.clj": "Loads SVG icons by name from classpath resources and renders them with attributes.",
    "test/gesso/assurance/example/claim_candidate_evidence_fixture.clj": "Constructs candidate evidence and matching Claim boot controls for tests.",
    "test/gesso/assurance/proof/portable_rule_job_runner.cljs": "Runs portable rule tests in ClojureScript and reports results.",
    "test/gesso/assurance/proof/role_execution_corpus.cljc": "Supplies shared role execution observations across runtimes.",
    "test/gesso/assurance/proof/xtdb_gateway_issued_erasure_audit_segment_test.clj": "Exercises signed XTDB gateway erasure audit segments at the history discharge boundary.",
    "test/gesso/test/hiccup.clj": "Traverses Hiccup elements, attributes and children for assertions.",
    "vendor/biff-xtdb/LICENSE": "License for the vendored Biff XTDB adapter.",
    "vendor/biff-xtdb/deps.edn": "Pins dependencies of the vendored Biff XTDB adapter.",
}

VENDOR = {
    "xtdb": "Biff XTDB adapter entry points for configuration, queries and transactions.",
    "authorize": "Computes transaction differences used for Biff authorization.",
    "kv": "Maintains the adapter key-value schema and values.",
    "resolver": "Derives resolvers and schema from column mappings.",
    "system": "Integrates XTDB startup and lifecycle with Biff.",
    "tx": "Translates Biff transaction operations into XTDB writes.",
    "util": "Formats queries and converts table, column and SQL identifiers.",
}

# Start with curated cross-cutting routes. Add narrower path-derived subjects below.
ROUTES = {
    "invalidation": "invalidation dispatch fragment htmx sse model_publication outbox",
    "preflight": "application_preflight acquisition_preflight operation_acquisition_preflight preflight semantic_audit rendered_surface",
    "deployment": "operational_claim_deployment operational_reservation_deployment claim_deployment claim_boot claim_operational claim_release_admission",
    "installation": "operational_installation_inventory installed_source claim_release_evidence claim_release_admission",
    "completion": "claim_completion_observation claim_release_admission claim_operational operational_store_custody claim-profile-selection",
    "dependencies": "deps extract_deps prepare_qualification_deps release_dependency_policy",
    "traffic-fencing": "traffic_fence fenced_biff_http aleph_sse_lease aleph_write_lease decision",
    "assurance": "admission claim assumption rule transition subject dependency report diagnostic kernel claim-profile-selection claim-proof-obligation-ledger",
    "proof": "kernel proposition derivation application_induction unified_preservation PropositionalV1 gesso-assurance-kernel-soundness-checkpoint",
    "testing": "bb deps gesso_test repo_integrity prepare_qualification_deps qualify_operational check_choreo_node_inventory",
    "workflow": "AGENTS codex-next codex_next gesso_inventory bb repo_integrity",
    "release-admission": "claim_release_admission claim_release_evidence claim_operational operational_release_requirements operational_release_build claim-profile-selection",
    "store-custody": "local_store_owner local_custody host operational_store_custody operational_database_owner check_mapped_host_closed_store",
    "browser-recovery": "recovery_checkpoint continuity acquisition shell http_recovery bootstrap operational_claim_deployment",
    "server-sent-events": "sse http_sse http_aleph_live http_aleph_pipeline htmx token",
    "command-authority": "command_authority_owner reference_command_authority reference_command_attribution_argument",
    "type-system": "type rule_type gesso-types-r5.1-proposal typed-clojure typed_binding_pilot typed_identity_pilot",
    "authentication": "checked_biff_request_principal checked_authorization_assembly",
    "database-ownership": "local_store_owner operational_database_owner operational_in_process_writer operational_external_writer operational_store_custody operational_host_lifecycle_qualification claim_operational claim_release_admission local_custody host",
    "writer-isolation": "writer_isolation operational_store_custody operational_external_writer operational_in_process_writer operational_database_owner check_mapped_host_process_custody check_mapped_host_network_isolation",
    "profile-o": "claim-profile-selection single-node-projected-work claim-proof-obligation-ledger qualify_operational operational_summary claim_operational claim_release_admission operational_release_build operational_release_requirements",
    "interruption-recovery": "interrupt_operational recover_operational check_operational_stop check_operational_successor operational_summary qualify_operational",
    "codex": "AGENTS codex-next codex_next codex_history hooks gesso_inventory gesso-inventory",
    "repl": "manage_repl bb AGENTS",
    "qualification": "qualify_operational prepare_qualification_deps operational_summary claim-reservation-qualification bb",
    "obligations": "claim-proof-obligation-ledger single-node-projected-work claim-profile-selection obligation",
    "icons": "icon",
    "build": "bb build deps themes gesso-source",
}

NS = re.compile(r'^\(ns\s+(?:\^\{[^}]*\}\s*)?([^\s()]+)(?:\s+"((?:[^"\\]|\\.)*)")?', re.M)
TEST = re.compile(r'^\s*\((?:[\w.-]+/)?deftest\s+(?:\^\S+\s+)*([\w.!?+*-]+)', re.M)
DEF = re.compile(r'^\(def(?:n|macro|protocol|record|multi|once)\s+(?:\^:[\w-]+\s+)*([\w!?+*<>.=/-]+)', re.M)


def summary(text):
    paragraph = " ".join(text.strip().split("\n\n")[0].split())
    first = re.split(r'(?<=\.)\s+(?=[A-Z])', paragraph, maxsplit=1)[0]
    if len(first) > 220:
        return first[:217].rsplit(" ", 1)[0] + "…"
    return first


def component(path):
    name = (path.parent.name if path.parent.name != "components" else path.stem).replace("_", " ")
    return {
        "attr": f"Builds HTML attributes and classes for the {name} component.",
        "scripts": f"Defines client interaction scripts for the {name} component.",
        "patterns": "Defines background image patterns for light and dark themes.",
    }.get(path.stem, f"Renders the {name} component as Hiccup.")


def describe(name, text):
    path = Path(name)
    note = NOTES.get(name)
    if name.startswith(ICONS):
        return f"Lucide {path.stem} icon for gesso.components.icon."
    if name.startswith("resources/themes/"):
        return f"Defines {path.stem} variables for the {path.parent.name} theme axis."
    if name.startswith(".github/workflows/"):
        return "GitHub Actions workflow for " + re.search(r'^name: (.+)', text, re.M)[1] + "."
    if path.suffix == ".py":
        return note or summary(ast.get_docstring(ast.parse(text)) or "")
    if path.suffix == ".css" and name.startswith("src/gesso/components/"):
        return f"Styles the {path.parent.name.replace('_', ' ')} component."
    if path.suffix in (".md", ".org") and not note:
        title = re.search(r'^(?:#\+title:|#|\*)\s+(.+)', text, re.I | re.M)
        if title:
            return "Documents " + title[1].strip() + "."
    if path.suffix not in (".clj", ".cljc", ".cljs"):
        return note

    ns = NS.search(text)
    tests = TEST.findall(text)
    if name.startswith("vendor/"):
        note = VENDOR.get(path.stem)
    if not note and ns and ns[2]:
        note = summary(ns[2])
    if not note and name.startswith("src/gesso/components/"):
        note = component(path)
    if tests:
        cases = " / ".join(t.replace("-", " ") for t in tests[:2])
        note = (note + " " if note else "") + "Tests " + cases + "."
    if not note:
        return None
    symbols = [] if tests else list(dict.fromkeys(DEF.findall(text)))
    if symbols:
        note += " | " + ", ".join(symbols[:4])
    return note + (" | " + ns[1] if ns else "")


def topics(name):
    path = Path(name)
    if name.startswith(ICONS):
        return {"lucide-" + path.stem[0]}
    stem = path.stem.removesuffix("_test").removeprefix("test_")
    result = {topic for topic, stems in ROUTES.items()
              if {stem, path.stem}.intersection(stems.split())}
    if path.parent.as_posix() in ("src/gesso/live", "test/gesso/live"):
        result.add("live")
    if name.startswith("vendor/biff-xtdb/"):
        result.add("biff")
    if name.startswith("integration/"):
        result.add("integration")
    if name.startswith("src/gesso/components/") or name.startswith("test/gesso/components/"):
        comp = path.parts[3].split(".")[0].removesuffix("_test")
        result.add("components")
        result.add("component-" + comp.replace("_", "-"))
    if name.startswith("resources/themes/") or stem in {"theme", "themes", "theme-utilities", "gesso-theme"}:
        result.add("themes")
    # Pair implementation and tests using the same filename vocabulary.
    words = re.findall("[a-z0-9]+", stem.lower())
    if words and words[0] in ("gesso", "operational", "reference", "claim", "reservation", "xtdb"):
        words = words[1:]
    words = [w for w in words if w not in {"and", "of", "for", "the", "to"} and not re.fullmatch("v[0-9]+", w)]
    if words:
        if words[0].isdigit():
            words.insert(0, "xtdb" if stem.startswith("xtdb") else "version")
        result.add("-".join(words[:2]))
    vocabulary = set(re.split("[^a-z0-9]+", name.lower()))
    for word in ("biff", "ansatz", "recife", "xtdb", "optimistic", "sse", "htmx", "aleph", "outbox", "acquisition",
                 "replay", "recovery", "admission", "typed", "authorization", "choreo",
                 "projection", "browser", "custody", "induction", "propositional",
                 "validation", "kernel", "transaction", "assumption", "correspondence",
                 "claim", "reservation", "invalidation", "writer", "command", "envelope"):
        if word in vocabulary:
            result.add(word)
    if name.startswith(".github/"):
        result.add("ci")
    if name.startswith("doc/"):
        result.add("documentation")
    return result


def inventory(root):
    raw = subprocess.check_output(["git", "ls-files", "-z", "--cached"], cwd=root)
    names = sorted(set(raw.decode().split("\0")) - {""})
    rows, index = {}, defaultdict(list)
    missing = []
    for name in names:
        path = root / name
        if path.is_symlink() or not path.is_file():
            raise ValueError(f"Expected a regular tracked file: {name}")
        skip = name.startswith(ICONS) or (name in NOTES and path.suffix not in (".clj", ".cljc", ".cljs"))
        note = describe(name, "" if skip else path.read_text(encoding="utf-8"))
        if not note:
            missing.append(name)
            continue
        rows[name] = note
        for topic in topics(name) or {"other"}:
            index[topic].append(name)
    if missing:
        raise ValueError("Supply a purpose in NOTES for " + ", ".join(missing))
    return rows, index


def render(rows, index):
    yield "GESSO FILE INVENTORY"
    yield f"{len(rows)} tracked files. Paths are relative to the checkout root."
    yield "Search for a path or for $topic: in the final index. Try $database-ownership: or $profile-o:."
    yield "List topics with bb codex:inventory --topics. Use bb codex:inventory TOPIC for current descriptions. Read the actual files before editing."
    yield "Descriptions use project notes, namespace documentation, representative tests and document titles."
    yield "Fields after | show selected definitions or the namespace. Topics are navigation hints."
    yield "Lucide icons are grouped by first character. Run bb codex:inventory --check to compare with this snapshot."
    group = None
    for name, note in rows.items():
        directory = str(Path(name).parent)
        if directory != group:
            yield ""
            yield "[" + directory + "]"
            group = directory
        yield f"{name} — {note}"
    yield ""
    yield "TOPIC INDEX"
    for topic in sorted(index):
        yield f"${topic}: " + ", ".join(index[topic])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    options = parser.add_mutually_exclusive_group()
    options.add_argument("topic", nargs="?", help="show descriptions for one topic")
    options.add_argument("--topics", action="store_true", help="list available topics and file counts")
    options.add_argument("--check", action="store_true", help="compare the tracked snapshot")
    options.add_argument("--write", action="store_true", help="refresh the tracked snapshot")
    args = parser.parse_args()
    rows, index = inventory(ROOT)
    if args.topics:
        for name in sorted(index):
            print(f"{name} ({len(index[name])})")
        return
    if args.topic:
        topic = args.topic.lower().strip("$:")
        if topic not in index:
            parser.error("Unknown topic. Search the TOPIC INDEX in " + GUIDE)
        for name in index[topic]:
            print(f"{name} — {rows[name]}")
        return
    data = ("\n".join(render(rows, index)) + "\n").encode()
    if args.check:
        if (ROOT / GUIDE).read_bytes() != data:
            sys.exit("Inventory changed. Review bb codex:inventory and refresh with --write.")
    elif args.write:
        (ROOT / GUIDE).write_bytes(data)
    else:
        sys.stdout.buffer.write(data)


if __name__ == "__main__":
    main()
