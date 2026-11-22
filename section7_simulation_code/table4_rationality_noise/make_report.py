"""Render newly fitted joint results and the clearly labeled archived MLE table."""

import argparse
import json
from pathlib import Path
from xml.sax.saxutils import escape

import pandas as pd
from reportlab.lib import colors
from reportlab.lib.pagesizes import A4
from reportlab.lib.styles import getSampleStyleSheet, ParagraphStyle
from reportlab.platypus import SimpleDocTemplate, Paragraph, Spacer, Table, TableStyle, PageBreak

ROOT = Path(__file__).resolve().parent
TERMS = {
    "higher_ccei": "Higher CCEI",
    "lower_noise": "Lower estimated noise",
    "ccei_gap": "CCEI difference",
    "log_noise_ratio_sd": "Std. log noise ratio",
    "log_noise_ratio_std": "Std. log noise ratio",
    "M_ccei": "Placebo benchmark",
}
STYLES = getSampleStyleSheet()
STYLES.add(ParagraphStyle(name="SmallNote", fontName="Helvetica", fontSize=9, leading=13, spaceAfter=8))
STYLES.add(ParagraphStyle(name="Cell", fontName="Helvetica", fontSize=8, leading=10))


def paragraph(text, style="SmallNote"):
    return Paragraph(escape(str(text)), STYLES[style])


def cell(value, error, stars=""):
    return f"{value:.3f}{stars}\n({error:.3f})"


def format_table(data, label_width=175):
    width = (A4[0] - 72 - label_width) / (len(data[0]) - 1)
    table = Table(data, colWidths=[label_width] + [width] * (len(data[0]) - 1))
    table.setStyle(TableStyle([
        ("FONTNAME", (0, 0), (-1, -1), "Helvetica"),
        ("FONTSIZE", (0, 0), (-1, -1), 8),
        ("LEADING", (0, 0), (-1, -1), 11),
        ("VALIGN", (0, 0), (-1, -1), "MIDDLE"),
        ("ALIGN", (1, 0), (-1, -1), "CENTER"),
        ("LINEABOVE", (0, 0), (-1, 0), 0.8, colors.black),
        ("LINEBELOW", (0, 0), (-1, 0), 0.5, colors.black),
        ("LINEBELOW", (0, -1), (-1, -1), 0.8, colors.black),
        ("TOPPADDING", (0, 0), (-1, -1), 7),
        ("BOTTOMPADDING", (0, 0), (-1, -1), 7),
    ]))
    return table


def new_results(results, summary):
    joint = results[results.model.eq("joint")]
    specs = list(joint.specification.drop_duplicates())
    columns = [(form, spec) for form in ("indicator", "continuous") for spec in specs]
    labels = {
        "class_fe": "Class FE\nNo controls",
        "individual_fe_no_controls": "Individual FE\nNo controls",
        "class_fe_controls": "Class FE\nWith controls",
        "individual_fe_controls": "Individual FE\nWith controls",
    }
    rows = [["Dependent variable: distance"] + [labels[spec] for _, spec in columns]]
    for term in ("higher_ccei", "lower_noise", "ccei_gap", "log_noise_ratio_sd", "M_ccei"):
        values = []
        for form, spec in columns:
            selected = joint[joint.form.eq(form) & joint.specification.eq(spec) & joint.term.eq(term)]
            if selected.empty:
                values.append("")
            else:
                r = selected.iloc[0]
                stars = "**" if r.p_normal < .01 else "*" if r.p_normal < .05 else "+" if r.p_normal < .1 else ""
                values.append(cell(r.coefficient, r.std_error, stars))
        rows.append([TERMS[term]] + values)
    for label, variable in (("Observations", "n"), ("Classes", "n_clusters")):
        rows.append([label] + [str(int(joint[joint.form.eq(f) & joint.specification.eq(s)].iloc[0][variable])) for f, s in columns])
    return [
        Paragraph("CCEI and estimated noise", STYLES["Title"]),
        paragraph("Newly fitted joint regressions - " + summary["estimator"]),
        paragraph(summary["scope"]),
        format_table(rows),
        Spacer(1, 16),
        paragraph("Noise SD = 1 / sqrt(precision). The lower-noise indicator equals the higher-precision indicator, including ties. The standardized log-noise ratio is the negative of the standardized log-precision ratio."),
        paragraph("Both measures enter each column together. Negative CCEI or lower-noise coefficients mean closer alignment with collective choices. A positive log-noise-ratio coefficient means noisier individuals have a larger distance."),
        paragraph("Class-clustered standard errors are in parentheses. + p<0.10; * p<0.05; ** p<0.01. Normal-reference inference follows the original supplied script. All models use the same sample and include the placebo benchmark."),
        paragraph("The CSV also contains the CCEI-only and noise-only fits. The code uses supplied precision estimates; it does not re-estimate member parameters."),
    ]


def archived_results(path):
    data = pd.read_csv(path, keep_default_na=False)
    specs = ("class_fe", "class_fe_controls", "individual_fe_controls")
    columns = [(form, spec) for form in ("indicator", "continuous") for spec in specs]
    labels = ("Class FE\nNo controls", "Class FE\nWith controls", "Individual FE\nWith controls")
    rows = [["Dependent variable: distance"] + list(labels) * 2]
    for term in ("higher_ccei", "lower_noise", "ccei_gap", "log_noise_ratio_std", "M_ccei"):
        values = []
        for form, spec in columns:
            selected = data[data.form.eq(form) & data.specification.eq(spec) & data.term.eq(term)]
            if selected.empty:
                values.append("")
            else:
                r = selected.iloc[0]
                values.append(cell(r.estimate, r.std_error, r.significance_original))
        rows.append([TERMS[term]] + values)
    rows.append(["Observations"] + ["2560"] * 6)
    return [
        Paragraph("Archived joint MLE results", STYLES["Title"]),
        paragraph("Previously estimated control specifications; not refitted from the current panel"),
        format_table(rows),
        Spacer(1, 16),
        paragraph("Source: reference/archived_joint_mle.tex. Coefficients and standard errors were supplied rounded to three decimals. The continuous noise coefficient has its sign reversed from the original precision coefficient; all other cells and original significance markers are preserved."),
        paragraph("In these archived specifications, CCEI remains significant in all six columns. The noise proxy remains significant with class fixed effects, but not with individual fixed effects and controls."),
        paragraph("These are older MLE results. They are not the current manuscript's MM Table 4 and do not establish what the joint MM estimates will be."),
        paragraph("Joint inclusion compares correlated measurements from the same choices. It does not identify a structural separation between latent rationality and noise."),
    ]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path, default=ROOT / "results")
    parser.add_argument("--output", type=Path, default=ROOT / "results" / "joint_analysis_report.pdf")
    args = parser.parse_args()
    results = pd.read_csv(args.results / "regression_results.csv")
    summary = json.loads((args.results / "summary.json").read_text())
    story = new_results(results, summary)
    story += [PageBreak()] + archived_results(ROOT / "results" / "archived_joint_mle.csv")
    args.output.parent.mkdir(parents=True, exist_ok=True)
    document = SimpleDocTemplate(str(args.output), pagesize=A4, leftMargin=36, rightMargin=36, topMargin=36, bottomMargin=36)
    document.build(story)
    print(args.output)


if __name__ == "__main__":
    main()
