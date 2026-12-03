"""Builds glossary.qmd and assets/glossary.json from the list below.

Run from the repository root: python3 tools/glossary.py
Each entry: (term, aliases, week, definition, mirtverse glossary anchor or None).
The site script highlights the first use of each term (or alias) in the big idea
and Topics of every lecture page and shows the definition on hover.
"""
import json, re

MV = "https://www.okanbulut.com/mirtverse/articles/glossary.html#"
T = [
 ("Construct", ["constructs"], 1, "The trait or attribute a test is meant to measure, such as numeracy or anxiety. It cannot be observed directly, so we infer it from responses.", None),
 ("Scale of measurement", ["scales of measurement"], 1, "How numbers relate to the property measured: Nominal, ordinal, interval or ratio. It decides which summaries make sense.", None),
 ("Validity", ["validity"], 1, "The degree to which evidence and theory support a specific interpretation and use of test scores. It is a property of a use, not of a test.", "validity-argument"),
 ("Norm-referenced", ["norm-referenced"], 1, "A score interpretation that compares a person with a reference group, such as a percentile rank.", None),
 ("Criterion-referenced", ["criterion-referenced"], 1, "A score interpretation that compares a person with a defined standard of performance, such as a cut score.", None),
 ("True score", ["true score"], 2, "In CTT, the average score a person would get over endless independent repetitions of the same test. Observed score = true score + error.", "classical-test-theory"),
 ("Measurement error", ["error score"], 2, "The difference between an observed score and the true score. In CTT it is random, averages zero and is unrelated to the true score.", None),
 ("Parallel tests", ["parallel"], 2, "Tests that give every person the same true score and have equal error variances. Their scores correlate at the level of the reliability.", "parallel-forms"),
 ("Tau-equivalent", ["tau-equivalent"], 2, "Measures with the same true score for each person but possibly different error variances. Coefficient alpha equals reliability only under this condition.", None),
 ("Congeneric", ["congeneric"], 2, "Measures of the same construct whose true scores are linear functions of each other. Items may differ in strength and in error.", None),
 ("Reliability", ["reliability"], 2, "The share of observed-score variance that is true-score variance. It runs from 0 (all error) to 1 (no error).", "marginal-reliability"),
 ("Coefficient alpha", ["coefficient alpha", "alpha"], 2, "An internal-consistency estimate of reliability based on how strongly items covary. A lower bound when items are not tau-equivalent.", None),
 ("Omega", ["omega"], 2, "A reliability estimate from a factor model that lets items differ in how strongly they reflect the trait.", None),
 ("Spearman-Brown formula", ["spearman-brown"], 2, "Predicts the reliability of a longer or shorter test built from parallel items.", None),
 ("Standard error of measurement (SEM)", ["standard error of measurement"], 2, "The typical size of measurement error in score points: SD times the square root of (1 - reliability). Used to put a band around a score.", "standard-error-of-measurement"),
 ("Item difficulty (p-value)", ["item difficulty"], 3, "In CTT, the proportion of people who answer an item correctly. Higher p means an easier item.", "p-value"),
 ("Item discrimination", ["item discrimination", "discrimination"], 3, "How well an item separates people with high and low scores. In CTT, often the item-rest correlation; in IRT, the a parameter.", "discrimination"),
 ("Item-rest correlation", ["item-rest"], 3, "The correlation between an item and the total of the other items. Items below about .20 deserve a second look.", "item-total-correlation"),
 ("Distractor analysis", ["distractor analysis"], 3, "Checks who chose each wrong option. A good distractor attracts more low scorers than high scorers.", None),
 ("Correction for attenuation", ["correction for attenuation"], 3, "Estimates the correlation between true scores by dividing the observed correlation by the square root of the product of the reliabilities.", None),
 ("Item characteristic curve (ICC)", ["item characteristic curve"], 4, "The S-shaped curve that gives the probability of a correct (or higher) response at each trait level.", "item-characteristic-curve"),
 ("Rasch model", ["rasch"], 4, "An IRT model with one difficulty parameter per item and the same discrimination for all items. The sum score holds all the information about the trait.", "rasch-model"),
 ("2PL model", ["2pl"], 4, "An IRT model with a difficulty (b) and a discrimination (a) parameter for each item.", "two-pl"),
 ("3PL model", ["3pl"], 4, "The 2PL model plus a lower asymptote (c) for each item, so low-ability examinees can still answer correctly, for example by guessing.", "three-pl"),
 ("Unidimensionality", ["unidimensionality"], 4, "The assumption that one latent trait explains the item responses.", "dimensionality"),
 ("Local independence", ["local independence"], 4, "The assumption that item responses are unrelated once the trait is taken into account.", "local-independence"),
 ("Item parameters", ["item parameters"], 5, "The numbers that describe an item in an IRT model, such as difficulty (b), discrimination (a) and lower asymptote (c).", "item-parameters"),
 ("Item fit", ["item fit"], 5, "Whether an item's observed responses match what the model predicts. S-X2 and RMSEA are common checks.", "item-fit"),
 ("Q3", ["q3"], 5, "The correlation between two items' residuals after the trait is taken out. Large values flag local dependence.", "q3"),
 ("Test information", ["test information", "information"], 5, "How precisely a test measures at each trait level. The standard error is 1 over the square root of information.", "test-information"),
 ("Wright map", ["wright map"], 5, "A picture that puts people and items on the same scale, so you can see whether the items target the people.", "wright-map"),
 ("Graded response model (GRM)", ["grm"], 5, "An IRT model for ordered categories, such as rating scales, that models the chance of reaching each category or higher.", "graded-response-model"),
 ("EAP", ["eap"], 6, "Expected a posteriori: A trait estimate that is the mean of the person's posterior distribution. Works for every response pattern.", "eap"),
 ("Conditional standard error", ["conditional standard errors"], 6, "The standard error of a trait estimate at a given trait level. In IRT it changes along the scale.", "standard-error"),
 ("Rapid guessing", ["rapid guessing"], 6, "Answers given too quickly to reflect real effort. Response times help flag them.", "rapid-guessing"),
 ("Test blueprint", ["blueprint"], 7, "A plan that lists the content and skills a test covers and how many items each gets.", None),
 ("Field test", ["field testing"], 7, "Trying new items on a sample from the target population to collect item statistics before the items count.", None),
 ("Item bank", ["item bank", "item banks"], 7, "A collection of calibrated items, with their content codes and statistics, from which forms are built.", "item-bank"),
 ("Differential item functioning (DIF)", ["dif"], 8, "An item works differently for groups of people with the same trait level. A statistical flag, not proof of bias.", "dif"),
 ("Impact", ["impact"], 8, "A real difference in the trait between groups. Unlike DIF, impact does not mean an item is unfair.", None),
 ("Mantel-Haenszel", ["mantel-haenszel"], 8, "A DIF method for 0/1 items that compares groups at each total score. ETS classes A, B and C describe its size.", None),
 ("Computerized adaptive testing (CAT)", ["computerized adaptive testing", "cat"], 9, "A test that picks each next item for the person from an item bank, based on the answers so far.", "computerized-adaptive-test"),
 ("Multistage testing", ["multistage testing"], 9, "An adaptive test that routes people between preassembled modules instead of single items.", "multistage-test"),
 ("Exposure control", ["exposure control"], 9, "Limits on how often an item is used in adaptive testing, to protect test security.", "exposure"),
 ("Cut score", ["cut scores", "cut score"], 10, "The score that separates two performance levels, such as pass and fail.", "cut-score"),
 ("Angoff method", ["angoff"], 10, "A standard-setting method in which panelists estimate the chance that a borderline examinee answers each item correctly.", "standard-setting"),
 ("Bookmark method", ["bookmark"], 10, "A standard-setting method in which panelists place a bookmark in a booklet of items ordered by IRT difficulty.", "standard-setting"),
 ("Response probability (RP)", ["response probability"], 10, "The chance of success that defines mastery of an item in the Bookmark method, often .67.", "response-probability"),
]
T.sort(key=lambda t: t[0].lower())
data = []
for term, alias, wk, d, a in T:
    data.append({"term": term, "aliases": alias, "week": wk, "def": d, "more": (MV + a) if a else None,
                 "avoid": ["impact data"] if term == "Impact" else [], "id": re.sub(r"[^a-z0-9]+", "-", term.lower()).strip("-")})
json.dump(data, open("assets/glossary.json", "w"), indent=1, ensure_ascii=False)

out = ['---', 'title: "Glossary"', 'subtitle: "Short definitions of the terms used in EDPY 507"', 'toc: false', '---', '',
       'Each term links to the lecture where it first comes up. On the lecture pages, terms with a dotted underline show this definition when you hover over or tap them. Where the mirtverse glossary has a longer entry with pictures and R code, "More" links to it.', '',
       '::: {.glossary-list}']
for e in data:
    more = f' [More]({e["more"]})' if e["more"] else ''
    out.append(f'[{e["term"]}]{{#{e["id"]} .gl-term}}\n: {e["def"]} *[Lecture {e["week"]}](weeks/week-{e["week"]:02d}.qmd)*{more}\n')
out.append(':::')
open("glossary.qmd", "w").write("\n".join(out) + "\n")
print(len(data), "terms")
