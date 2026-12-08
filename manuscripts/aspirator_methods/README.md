# Manuscript draft: low-cost mechanical aspirator for adult mosquito surveillance

Methods-and-results manuscript on the lab-built aspirators: design, cost, field use, and collection efficiency in Costa Rica, Puerto Rico, Colombia, and Las Vegas, NV.

| File | What it is |
|---|---|
| `manuscript.docx` | Draft for editing in Word. Yellow = values/details to fill in; green = author notes to resolve and delete. Line-numbered, double-spaced. |
| `manuscript.md` | Source text. Edit here and run `python3 build_docx.py` to regenerate the .docx (needs pandoc and python-docx). |
| `data_templates/` | CSV templates (collections, specimens, bill of materials, commercial comparators) with column definitions in `data_templates/README.md`. |
| `analysis/aspirator_summary.R` | Produces Table 1 and Table 3 values, cost comparison, reliability, the GLMM rate ratios, and Figures 2–3 (PNG + PDF for Illustrator). `Rscript analysis/aspirator_summary.R data_templates outputs` |
| `analysis/simulate_example_data.R` | Writes invented data in template format, only for testing the summary script. Never report these numbers. |

All references in the draft were checked against PubMed (titles, volumes, pages, DOIs).
