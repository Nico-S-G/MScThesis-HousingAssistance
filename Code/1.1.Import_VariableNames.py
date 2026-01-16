import subprocess
import re
from pathlib import Path
import json
import csv

# Read Codebook file
pdf_path = "../Data/AHS_DictionaryCodebook.pdf"
r_vec_path = Path("R/0.ahs_vars.R")

# Step 1: Run "pdfannots" to extract highlights
result = subprocess.run(
    ["pdfannots", str(pdf_path)],
    check=True,
    stdout=subprocess.PIPE,
    text=True
)
highl_var = result.stdout

# Step 2: Get the literal text of each highlight
quoted_var = re.findall(r'"([^"]+)"', highl_var)

if quoted_var:
    # Assume each quoted highlight is exactly one variable name
    raw_vars = [q.strip() for q in quoted_var if q.strip()]
else:
    # Fallback: extract word-like tokens (letters/digits/underscores, length>=2)
    raw_vars = re.findall(r"\b[A-Za-z][A-Za-z0-9_]{1,}\b", highl_var)

# Step 3: Export as language-neutral file (for R, Python and Julia)
with open("../Output/Datasets/1.1.ahs_vars.json", "w") as f:
    json.dump(raw_vars, f, indent=2)
