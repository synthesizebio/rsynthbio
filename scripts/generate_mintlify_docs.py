#!/usr/bin/env python3

from __future__ import annotations

import json
import re
import shutil
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
OUTPUT_DIR = ROOT / "docs-external"
REPO_PREFIX = "/rsynthbio"

VIGNETTE_PAGES = [
    {
        "source": ROOT / "vignettes" / "getting-started.Rmd",
        "target": OUTPUT_DIR / "getting-started.mdx",
        "title": "Getting started",
        "description": "Authenticate, list models, and make your first prediction with rsynthbio.",
        "remove_sections": ["How to install", "Session info", "Additional Resources"],
    },
    {
        "source": ROOT / "vignettes" / "available-metadata.Rmd",
        "target": OUTPUT_DIR / "available-metadata.mdx",
        "title": "Available metadata",
        "description": "Browse and download the metadata vocabularies that each Synthesize Bio model accepts.",
        "remove_sections": [],
    },
    {
        "source": ROOT / "vignettes" / "baseline.Rmd",
        "target": OUTPUT_DIR / "models" / "baseline.mdx",
        "title": "Baseline models",
        "description": "Generate synthetic gene expression data from metadata alone.",
        "remove_sections": [],
    },
    {
        "source": ROOT / "vignettes" / "reference-conditioning.Rmd",
        "target": OUTPUT_DIR / "models" / "reference-conditioning.mdx",
        "title": "Reference conditioning",
        "description": "Generate expression data conditioned on a real reference sample.",
        "remove_sections": [],
    },
    {
        "source": ROOT / "vignettes" / "metadata-prediction.Rmd",
        "target": OUTPUT_DIR / "models" / "metadata-prediction.mdx",
        "title": "Metadata prediction",
        "description": "Infer biological metadata from observed expression data.",
        "remove_sections": [],
    },
    {
        "source": ROOT / "vignettes" / "self-hosted.Rmd",
        "target": OUTPUT_DIR / "self-hosted.mdx",
        "title": "Self-hosted models",
        "description": "Run Synthesize Bio models in your own environment via synchronous Apache Arrow streaming.",
        "remove_sections": ["Installation", "Session info"],
    },
]

REFERENCE_GROUPS = {
    "Predictions": [
        "predict_query",
        "get_example_query",
        "list_models",
    ],
    "Authentication": [
        "set_synthesize_token",
        "load_synthesize_token_from_keyring",
        "has_synthesize_token",
        "clear_synthesize_token",
    ],
    "VERDICT": [
        "verdict_client",
        "Trial",
        "TrialSet",
        "Treatment",
        "trial_from_list",
        "trial_from_import",
        "load_trial_design",
        "load_trial",
        "load_trial_result",
        "trial_fields",
        "trial_vocabulary",
    ],
    "Constants": [
        "API_BASE_URL",
        "DEFAULT_TIMEOUT",
        "DEFAULT_POLL_INTERVAL_SECONDS",
        "DEFAULT_POLL_TIMEOUT_SECONDS",
        "SELF_HOSTED_TIMEOUT",
    ],
}

LINK_REPLACEMENTS = {
    "baseline.html": f"{REPO_PREFIX}/models/baseline",
    "reference-conditioning.html": f"{REPO_PREFIX}/models/reference-conditioning",
    "metadata-prediction.html": f"{REPO_PREFIX}/models/metadata-prediction",
    "getting-started.html": f"{REPO_PREFIX}/getting-started",
    "available-metadata.html": f"{REPO_PREFIX}/available-metadata",
}


def read_text(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def write_text(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content.rstrip() + "\n", encoding="utf-8")


def normalize_newlines(text: str) -> str:
    return text.replace("\r\n", "\n").replace("\r", "\n")


def strip_frontmatter(text: str) -> str:
    text = normalize_newlines(text)
    if text.startswith("---\n"):
        end = text.find("\n---\n", 4)
        if end != -1:
            return text[end + 5 :]
    return text


def remove_setup_chunk(text: str) -> str:
    pattern = re.compile(
        r"```{r[^}]*include\s*=\s*FALSE[^}]*}\n.*?knitr::opts_chunk\$set\(.*?\n```\n*",
        re.DOTALL,
    )
    return re.sub(pattern, "", text, count=1)


def remove_section(text: str, heading: str) -> str:
    pattern = re.compile(
        rf"\n## {re.escape(heading)}\n.*?(?=\n## [^\n]+\n|\Z)",
        re.DOTALL,
    )
    return re.sub(pattern, "\n", text)


def convert_code_fences(text: str) -> str:
    return re.sub(r"```{r[^}]*}", "```r", text)


def replace_links(text: str) -> str:
    for source, target in LINK_REPLACEMENTS.items():
        text = text.replace(f"({source})", f"({target})")
    return text


def replace_note_blocks(text: str) -> str:
    """Turn a `> **Note:**` blockquote, one line or several, into <Note>."""
    pattern = re.compile(r"^> \*\*Note:\*\* (.+(?:\n>.*)*)$", re.MULTILINE)

    def repl(match: re.Match[str]) -> str:
        lines = [re.sub(r"^>\s?", "", line).strip() for line in match.group(1).splitlines()]
        body = "\n".join(f"  {line}" for line in lines if line)
        return f"<Note>\n{body}\n</Note>"

    return re.sub(pattern, repl, text)


def cleanup_vignette_text(text: str) -> str:
    text = re.sub(r"\n{3,}", "\n\n", text).strip()
    text = text.replace("Alternatively, you can AI generate datasets from our", "To generate datasets without code, use our")
    return text


def frontmatter(title: str, description: str) -> str:
    return f'---\ntitle: "{title}"\ndescription: "{description}"\n---\n'


def convert_vignette(source: Path, title: str, description: str, remove_sections: list[str]) -> str:
    text = read_text(source)
    text = strip_frontmatter(text)
    text = remove_setup_chunk(text)
    for section in remove_sections:
        text = remove_section(text, section)
    text = convert_code_fences(text)
    text = replace_links(text)
    text = replace_note_blocks(text)
    text = cleanup_vignette_text(text)
    return frontmatter(title, description) + "\n" + text


def read_balanced(text: str, open_index: int) -> tuple[str, int]:
    if text[open_index] != "{":
        raise ValueError("Expected opening brace")
    depth = 1
    i = open_index + 1
    while i < len(text):
        char = text[i]
        if char == "{":
            depth += 1
        elif char == "}":
            depth -= 1
            if depth == 0:
                return text[open_index + 1 : i], i + 1
        i += 1
    raise ValueError("Unbalanced braces")


def extract_macro(text: str, command: str) -> str:
    token = "\\" + command + "{"
    index = text.find(token)
    if index == -1:
        return ""
    content, _ = read_balanced(text, index + len(token) - 1)
    return content.strip()


def replace_command(text: str, command: str, formatter) -> str:
    token = "\\" + command + "{"
    result: list[str] = []
    i = 0
    while i < len(text):
        index = text.find(token, i)
        if index == -1:
            result.append(text[i:])
            break
        result.append(text[i:index])
        content, end = read_balanced(text, index + len(token) - 1)
        result.append(formatter(content))
        i = end
    return "".join(result)


def replace_href(text: str) -> str:
    token = r"\href{"
    result: list[str] = []
    i = 0
    while i < len(text):
        index = text.find(token, i)
        if index == -1:
            result.append(text[i:])
            break
        result.append(text[i:index])
        url, next_index = read_balanced(text, index + len(token) - 1)
        if next_index >= len(text) or text[next_index] != "{":
            result.append(text[index:next_index])
            i = next_index
            continue
        label, end = read_balanced(text, next_index)
        result.append(f"[{latex_to_markdown(label)}]({latex_to_markdown(url)})")
        i = end
    return "".join(result)


def extract_items(block: str, named: bool) -> list[tuple[str, str]]:
    items: list[tuple[str, str]] = []
    token = r"\item{"
    i = 0
    while i < len(block):
        index = block.find(token, i)
        if index == -1:
            break
        first, next_index = read_balanced(block, index + len(token) - 1)
        if named:
            if next_index >= len(block) or block[next_index] != "{":
                break
            second, end = read_balanced(block, next_index)
            items.append((first.strip(), second.strip()))
            i = end
        else:
            items.append(("", first.strip()))
            i = next_index
    return items


def convert_item_block(block: str) -> str:
    bullets = extract_items(block, named=False)
    if not bullets:
        return latex_to_markdown(block)
    lines = [f"- {latex_to_markdown(item).strip()}" for _, item in bullets]
    return "\n".join(lines)


def convert_describe_block(block: str) -> str:
    """Turn a \\describe block's named items into a bullet list."""
    lines = []
    for term, description in extract_items(block, named=True):
        term = re.sub(r"\s+", " ", latex_to_markdown(term))
        description = re.sub(r"\s+", " ", latex_to_markdown(description))
        lines.append(f"- {term}: {description}")
    return "\n".join(lines)


def extract_sections(text: str) -> list[tuple[str, str]]:
    """Return the (title, markdown body) of each \\section in an Rd file."""
    sections: list[tuple[str, str]] = []
    token = r"\section{"
    index = text.find(token)
    while index != -1:
        title, body_index = read_balanced(text, index + len(token) - 1)
        body, end = read_balanced(text, body_index)
        sections.append((latex_to_markdown(title), latex_to_markdown(body)))
        index = text.find(token, end)
    return sections


def latex_to_markdown(text: str) -> str:
    text = normalize_newlines(text).strip()
    if not text:
        return ""
    text = replace_href(text)
    text = replace_command(text, "dontrun", lambda content: latex_to_markdown(content))
    # \code{\link{x}} would otherwise come out as ``x``.
    text = replace_command(text, "code", lambda content: f"`{latex_to_markdown(content).strip('`')}`")
    text = replace_command(text, "link", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "pkg", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "env", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "kbd", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "samp", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "eqn", lambda content: f"`{latex_to_markdown(content)}`")
    text = replace_command(text, "strong", lambda content: f"**{latex_to_markdown(content)}**")
    text = replace_command(text, "emph", lambda content: f"*{latex_to_markdown(content)}*")
    text = replace_command(text, "url", lambda content: latex_to_markdown(content))
    text = replace_command(text, "describe", convert_describe_block)
    text = replace_command(text, "itemize", convert_item_block)
    text = replace_command(text, "enumerate", convert_item_block)
    text = text.replace(r"\cr", "\n")
    text = text.replace(r"\dots", "...")
    text = text.replace(r"\%", "%")
    text = re.sub(r"\\[a-zA-Z]+", "", text)
    text = re.sub(r"[{}]", "", text)
    text = re.sub(r"\n{3,}", "\n\n", text)
    return text.strip()


def parse_arguments(block: str) -> list[tuple[str, str]]:
    return [(name, latex_to_markdown(description)) for name, description in extract_items(block, named=True)]


def exported_symbols() -> list[str]:
    exports = []
    namespace = read_text(ROOT / "NAMESPACE")
    for line in namespace.splitlines():
        match = re.match(r"export\(([^)]+)\)", line.strip())
        if match:
            exports.append(match.group(1))
    return exports


def help_topics() -> dict[str, str]:
    """Map each documented name to its help topic, the man/ file it lives in.

    roxygen can document several functions on one page (@rdname), so a name
    is not always its own file: load_trial_design is in trial_from_list.Rd.
    """
    topics = {}
    for path in sorted((ROOT / "man").glob("*.Rd")):
        for alias in re.findall(r"\\alias\{([^}]+)\}", read_text(path)):
            topics[alias] = path.stem
    return topics


def check_exports(exports: list[str], topics: dict[str, str]) -> None:
    """Stop, before any file is written, if an export can't be placed."""
    grouped = {symbol for symbols in REFERENCE_GROUPS.values() for symbol in symbols}
    problems = [f"{symbol}: no help page in man/; run devtools::document()" for symbol in exports if symbol not in topics]
    problems += [
        f"{symbol}: not in REFERENCE_GROUPS in scripts/generate_mintlify_docs.py; add it to a group"
        for symbol in exports
        if symbol not in grouped
    ]
    if problems:
        raise SystemExit("Cannot generate docs-external/:\n" + "\n".join(problems))


def symbol_doc(symbol: str, topic: str) -> dict[str, object]:
    raw = read_text(ROOT / "man" / f"{topic}.Rd")
    source_match = re.search(r"Please edit documentation in ([^\n]+)", raw)
    source_path = source_match.group(1).strip() if source_match else "R/"
    title = latex_to_markdown(extract_macro(raw, "title")) or symbol
    usage = latex_to_markdown(extract_macro(raw, "usage"))
    description = latex_to_markdown(extract_macro(raw, "description"))
    value = latex_to_markdown(extract_macro(raw, "value"))
    details = latex_to_markdown(extract_macro(raw, "details"))
    sections = extract_sections(raw)
    examples = latex_to_markdown(extract_macro(raw, "examples"))
    arguments = parse_arguments(extract_macro(raw, "arguments"))
    return {
        "symbol": symbol,
        "topic": topic,
        "title": title,
        "usage": usage,
        "description": description,
        "value": value,
        "details": details,
        "sections": sections,
        "examples": examples,
        "arguments": arguments,
        "source_path": source_path,
    }


def group_topics(group_symbols: list[str], topics: dict[str, str]) -> list[str]:
    """The group's help topics in order, each once, for the exported symbols."""
    return list(dict.fromkeys(topics[symbol] for symbol in group_symbols if symbol in topics))


def build_docs_json(symbols: list[str], topics: dict[str, str]) -> dict[str, object]:
    pages: list[object] = [
        "index",
        "installation",
        "getting-started",
        "available-metadata",
        {
            "group": "Models",
            "pages": [
                "models/baseline",
                "models/reference-conditioning",
                "models/metadata-prediction",
            ],
        },
        "self-hosted",
        {
            "group": "Reference",
            "pages": [
                "reference",
                *[
                    {
                        "group": group_name,
                        "pages": [
                            f"reference/{topic}"
                            for topic in group_topics([s for s in group_symbols if s in symbols], topics)
                        ],
                    }
                    for group_name, group_symbols in REFERENCE_GROUPS.items()
                ],
            ],
        },
        "license",
    ]
    return {
        "name": "rsynthbio",
        "description": "Mintlify navigation for the rsynthbio R SDK docs.",
        "navigation": {
            "groups": [
                {
                    "group": "R SDK",
                    "pages": pages,
                }
            ]
        },
    }


def build_index_page() -> str:
    return frontmatter(
        "R SDK",
        "rsynthbio — the official R client for the Synthesize Bio platform.",
    ) + f"""

`rsynthbio` is an R package that provides a convenient interface to the [Synthesize Bio](https://www.synthesize.bio/) API. It lets you generate realistic gene expression data for specified biological conditions, work with reference samples, and predict metadata from observed expression, all from R.

If you'd prefer 1-click dataset generation and analysis, try the [web platform](https://app.synthesize.bio/datasets/).

<CardGroup cols={{2}}>
  <Card title="Installation" icon="download" href="{REPO_PREFIX}/installation">
    Install from CRAN, GitHub, or a local source build.
  </Card>
  <Card title="Getting started" icon="rocket" href="{REPO_PREFIX}/getting-started">
    Authenticate, list models, and make your first prediction.
  </Card>
  <Card title="Baseline models" icon="dna" href="{REPO_PREFIX}/models/baseline">
    Generate synthetic expression from metadata alone.
  </Card>
  <Card title="Reference conditioning" icon="microscope" href="{REPO_PREFIX}/models/reference-conditioning">
    Anchor generation to a real reference sample.
  </Card>
  <Card title="Metadata prediction" icon="magnifying-glass" href="{REPO_PREFIX}/models/metadata-prediction">
    Infer biological metadata from observed expression.
  </Card>
  <Card title="Function reference" icon="code" href="{REPO_PREFIX}/reference">
    Generated from the package help pages in this repo.
  </Card>
</CardGroup>

## Quickstart

```r
library(rsynthbio)

# use_keyring = TRUE needs the optional keyring package, installed once:
# install.packages("keyring")
set_synthesize_token(use_keyring = TRUE)

query <- get_example_query(model_id = "gem-1-bulk")$example_query
result <- predict_query(query, model_id = "gem-1-bulk")

metadata <- result$metadata
expression <- result$expression
```

## Source and support

- [Source code](https://github.com/synthesizebio/rsynthbio)
- [CRAN package page](https://cran.r-project.org/package=rsynthbio)
- Email [support@synthesize.bio](mailto:support@synthesize.bio)
"""


def build_installation_page() -> str:
    return frontmatter(
        "Installation",
        "Install rsynthbio from CRAN, GitHub, or a local source build.",
    ) + f"""

## Prerequisites

To use `rsynthbio`, first create an account at [app.synthesize.bio](https://app.synthesize.bio/).

## From CRAN

The recommended way to install:

```r
install.packages("rsynthbio")
```

## Development version from GitHub

For the latest unreleased changes:

```r
if (!("remotes" %in% installed.packages())) {{
  install.packages("remotes")
}}
remotes::install_github("synthesizebio/rsynthbio")
```

## Verify the install

```r
library(rsynthbio)

packageVersion("rsynthbio")
```

<Card title="Next: Get started" icon="arrow-right" href="{REPO_PREFIX}/getting-started">
  Authenticate and make your first prediction.
</Card>
"""


def build_reference_index(docs: dict[str, dict[str, object]]) -> str:
    lines = [
        frontmatter(
            "Function reference",
            "Generated reference pages for exported rsynthbio functions and constants.",
        ),
        "",
        "`rsynthbio` ships its function-level docs with the package itself. The pages below are generated from the package help files in `man/` so the shared docs site can mirror the current exported reference.",
        "",
        "<CardGroup cols={2}>",
        '  <Card title="In R" icon="terminal">',
        "    ```r",
        "    ?predict_query",
        "    ?set_synthesize_token",
        '    help(package = "rsynthbio")',
        "    ```",
        "  </Card>",
        '  <Card title="CRAN reference manual (PDF)" icon="file-pdf" href="https://cran.r-project.org/web/packages/rsynthbio/rsynthbio.pdf">',
        "    The full reference for the latest CRAN release, in one file.",
        "  </Card>",
        "</CardGroup>",
        "",
    ]
    for group_name, symbols in REFERENCE_GROUPS.items():
        lines.append(f"## {group_name}")
        lines.append("")
        for symbol in symbols:
            if symbol not in docs:
                continue
            title = str(docs[symbol]["title"])
            description = str(docs[symbol]["description"]).splitlines()[0]
            topic = docs[symbol]["topic"]
            lines.append(f'- [`{symbol}`]({REPO_PREFIX}/reference/{topic}) — {title}. {description}')
        lines.append("")
    return "\n".join(lines).strip() + "\n"


def build_reference_page(doc: dict[str, object], symbols: list[str]) -> str:
    lines = [
        frontmatter(
            str(doc["topic"]),
            f'{doc["title"]}.',
        ),
        "",
    ]
    others = [symbol for symbol in symbols if symbol != doc["topic"]]
    if others:
        names = ", ".join(f"`{symbol}`" for symbol in others)
        lines.extend([f"This page also documents {names}.", ""])
    lines.extend([str(doc["description"]), ""])
    if doc["usage"]:
        lines.extend(
            [
                "## Usage",
                "",
                "```r",
                str(doc["usage"]),
                "```",
                "",
            ]
        )
    arguments = list(doc["arguments"])
    if arguments:
        lines.extend(["## Arguments", ""])
        for name, description in arguments:
            lines.append(f"- **`{name}`**: {description}")
        lines.append("")
    if doc["value"]:
        lines.extend(["## Returns", "", str(doc["value"]), ""])
    if doc["details"]:
        lines.extend(["## Details", "", str(doc["details"]), ""])
    for title, body in doc["sections"]:
        lines.extend([f"## {title}", "", body, ""])
    if doc["examples"]:
        lines.extend(["## Examples", "", "```r", str(doc["examples"]), "```", ""])
    lines.extend(
        [
            "## Source",
            "",
            f'Generated from [`{doc["source_path"]}`](https://github.com/synthesizebio/rsynthbio/blob/main/{doc["source_path"]}) and the package help files in `man/`.',
        ]
    )
    return "\n".join(lines).strip() + "\n"


def build_license_page() -> str:
    license_text = read_text(ROOT / "LICENSE").strip()
    return frontmatter(
        "License",
        "rsynthbio is licensed under the MIT License.",
    ) + f"""

`rsynthbio` is licensed under the MIT License.

```text
{license_text}
```
"""


def write_docs(out: Path) -> None:
    """Write every docs-external page into `out`."""
    exports = exported_symbols()
    topics = help_topics()
    check_exports(exports, topics)
    docs = {symbol: symbol_doc(symbol, topics[symbol]) for symbol in exports}

    write_text(out / "docs.json", json.dumps(build_docs_json(exports, topics), indent=2))
    write_text(out / "index.mdx", build_index_page())
    write_text(out / "installation.mdx", build_installation_page())
    write_text(out / "reference.mdx", build_reference_index(docs))
    write_text(out / "license.mdx", build_license_page())

    for page in VIGNETTE_PAGES:
        content = convert_vignette(
            source=page["source"],
            title=page["title"],
            description=page["description"],
            remove_sections=page["remove_sections"],
        )
        write_text(out / page["target"].relative_to(OUTPUT_DIR), content)

    by_topic: dict[str, list[str]] = {}
    for symbol in exports:
        by_topic.setdefault(topics[symbol], []).append(symbol)
    for topic, symbols in by_topic.items():
        doc = docs[symbols[0]]
        write_text(out / "reference" / f"{topic}.mdx", build_reference_page(doc, symbols))


def regenerate_docs() -> None:
    """Rebuild docs-external/ in a temporary folder, then swap it in.

    Building elsewhere first means an error leaves the existing docs alone,
    rather than an empty or half-written folder. The old docs are moved aside,
    not deleted, until the new ones are in place, and moved back if that fails.
    """
    build_dir = Path(tempfile.mkdtemp(prefix=".docs-external-", dir=ROOT))
    try:
        write_docs(build_dir)
        backup_dir = build_dir.with_name(f"{build_dir.name}-old")
        had_docs = OUTPUT_DIR.exists()
        if had_docs:
            OUTPUT_DIR.rename(backup_dir)
        try:
            build_dir.rename(OUTPUT_DIR)
        except BaseException:
            if had_docs:
                backup_dir.rename(OUTPUT_DIR)
            raise
        if had_docs:
            shutil.rmtree(backup_dir)
    finally:
        if build_dir.exists():
            shutil.rmtree(build_dir)


if __name__ == "__main__":
    regenerate_docs()
