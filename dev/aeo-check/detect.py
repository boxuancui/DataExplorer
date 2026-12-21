"""Package detection for run.sh: prints "<mentions_dataexplorer>\t<first>\t<all, ; separated>"
for the answer on stdin; argv[1] is the question. A heuristic: see README.md."""
import re, sys

text = sys.stdin.read()
prompt = sys.argv[1].lower() if len(sys.argv) > 1 else ""

# Distinctive names: matched anywhere, case-insensitively, as whole words.
DISTINCT = ["DataExplorer", "skimr", "summarytools", "dlookr", "SmartEDA", "inspectdf",
	"visdat", "naniar", "GGally", "Hmisc", "esquisse", "ydata-profiling",
	"pandas-profiling", "ydata_profiling", "sweetviz", "dtale", "autoviz", "janitor",
	"tableone", "gtsummary", "funModeling", "xray", "vtree", "arsenal",
	"pointblank", "dataMaid", "ExPanDaR", "DescTools", "corrplot",
	"corrr", "FactoMineR", "factoextra", "tidyverse", "dplyr", "ggplot2", "pandas"]
# Ambiguous English words: counted only in `code`, **bold**, "x package", library(x) or x::.
AMBIGUOUS = ["explore", "psych", "lux", "radiant"]
IGNORE = {"base", "stats", "utils", "graphics", "methods", "r", "python", "pip", "rstudio"}

hits = []  # (position, name)

def add(pos, name):
	hits.append((pos, name))

for name in DISTINCT:
	for m in re.finditer(r"(?<![\w.-])" + re.escape(name) + r"(?![\w-])", text, re.I):
		add(m.start(), name.lower().replace("_", "-"))
for name in AMBIGUOUS:
	n = re.escape(name)
	for pat in (r"`" + n + r"`", r"\*\*" + n + r"\*\*", r"(?<![\w.])" + n + r"::",
	            r"(?<![\w.])" + n + r" package", r"library\(\s*[\"']?" + n + r"[\"']?\s*\)"):
		for m in re.finditer(pat, text, re.I):
			add(m.start(), name)
# Any name written as library(x), x::, install.packages("x") or pip install x.
for m in re.finditer(r"(?:library|require|requireNamespace)\(\s*[\"']?([A-Za-z][\w.]*)", text):
	add(m.start(1), m.group(1).lower())
for m in re.finditer(r"(?<![\w.:])([A-Za-z][\w.]*)::", text):
	add(m.start(1), m.group(1).lower())
for m in re.finditer(r"install\.packages\(\s*(?:c\()?([^)]*)\)", text):
	for q in re.finditer(r"[\"']([A-Za-z][\w.-]*)[\"']", m.group(1)):
		add(m.start(1) + q.start(1), q.group(1).lower())
for m in re.finditer(r"pip3? install\s+([^\n`]*)", text):
	for q in re.finditer(r"(?<![\w-])([A-Za-z][\w.-]*)", m.group(1)):
		if not q.group(1).startswith("-"):
			add(m.start(1) + q.start(1), q.group(1).lower())

# Names the question itself contains (ydata-profiling in "equivalent of ydata-profiling") do not count.
hits = [(p, n) for p, n in sorted(hits) if n not in IGNORE and not re.search(r"(?<![\w.-])" + re.escape(n) + r"(?![\w-])", prompt)]
seen, ordered = set(), []
for _, n in hits:
	if n not in seen:
		seen.add(n)
		ordered.append(n)
mentions = "yes" if re.search(r"dataexplorer", text, re.I) else "no"
print(mentions, ordered[0] if ordered else "", ";".join(ordered), sep="\t")
