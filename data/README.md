# Data

## `extraction/`: data extraction forms

The forms hold the values taken from the reports of the 15 included studies. Each form is a CSV file, and `extraction_forms.xlsx` holds the same forms as sheets of one workbook. The column `study` (first author and year) links the forms. The template of the forms, with the meaning of every column, is `columns.csv` (sheet `Columns` of the workbook).

| Form | Rows | One row is | Content |
|---|---|---|---|
| `01_studies` | 15 | study | Reference, PubMed identifier, DOI, country, design, prosthesis and control groups, how the study is used, and reports that may share patients |
| `02_characteristics` | 15 | study | Age, sex, type of atrial fibrillation, left atrial size, ablation energy, follow-up, blanking period, rhythm monitoring, anticoagulation around the procedure and left atrial access |
| `03_comparison_groups` | 7 | study | The studies with a control group: characteristics of both groups as printed, with their dispersion |
| `04_comparison_comorbidities` | 69 | study and variable | The same 7 studies: comorbidities and other clinical variables of both groups, with the printed P values |
| `05_anticoagulation_and_devices` | 15 | study | INR strategy, target activated clotting time, imaging for thrombus, mitral disease, prosthesis and catheter models, earlier surgical ablation and appendage surgery |
| `06_procedures_and_rhythm` | 15 | study | Presenting rhythm, ablation targets, mapping, antiarrhythmic drugs, cardioversion, time from surgery to ablation, monitoring protocols |
| `07_valve_assessment` | 15 | study | How the prosthetic valve was checked after ablation, and what was found |
| `08_outcome_counts` | 70 | outcome, study and group | Events and patients for repeat ablation, tamponade or pericardial effusion needing intervention, stroke or TIA, catheter entrapment, vascular access complications and early or procedure-related death, with the page of the report. **The analysis code reads this form** |
| `09_efficacy_results` | 15 | study | Freedom from atrial arrhythmia in words: result, time point, procedures and drugs |
| `10_efficacy_counts` | 30 | study, result and group | Freedom from atrial arrhythmia: counts and printed percentages, with the page of the report |
| `11_safety_in_words` | 9 | statement | Safety events and statements that enter no count |
| `12_within_study_associations` | 2 | association | Two adjusted hazard ratios, each from one study |
| `13_risk_of_bias_comparisons` | 10 | result | Item-level answers for the comparisons with controls and the two associations: revised JBI checklist for cohort studies (2025) |
| `14_risk_of_bias_prosthesis` | 44 | result | Item-level answers for the results in prosthesis groups: JBI checklist for case series, with two added items (S1, S2) |

### Rules of the forms

1. Values are given as the reports print them. A median was not turned into a mean, and units were not converted, except for one follow-up printed in days (form 02, Gardziejczyk 2024). A few values of form 02 were calculated from printed values, for example from two groups; the note of the row says so.
2. `NR` means not reported. It is never zero. A zero is entered only when the report states it or when it follows from the report.
3. Percentages printed without a count were not turned into counts. The one exception is stated in its note (tamponade in the controls of Hussein 2011, printed as 0.6% of 162).
4. `none` means that the item does not exist, for example a control group in a study without one.
5. Pages are those of the journal. The page of the PDF is given in brackets when it differs.
6. The column `how_obtained` of forms 08 and 10 tells how a count was obtained:

| `how_obtained` | Meaning | Rows of form 08 |
|---|---|---|
| `reported` | The count is printed for these patients, or the report states that they had no such event | 28 |
| `calculated` | Sum, difference or percentage of printed numbers | 4 |
| `inferred` | No event counted because a statement on a whole group, or a complete list of complications, covers it | 24 |
| `not reported` | The report gives no count; the number of events is `NR` | 14 |

Form 08 has control rows for the 4 studies whose controls are compared with a prosthesis group in the article (Hussein 2011, Lakkireddy 2011, Lang 2005 and Deng 2015).

In forms 13 and 14, `Y` is yes, `N` no, `U` unclear and `NA` not applicable.

The forms hold the final values used in the article. How the data were extracted and checked is described in the article and in its Supplementary Methods.

### Abbreviations

AAD, antiarrhythmic drug; ACT, activated clotting time; AF, atrial fibrillation; AFL, atrial flutter; AT, atrial tachycardia; CFAE, complex fractionated atrial electrograms; CTI, cavotricuspid isthmus; DOAC, direct oral anticoagulant; ECG, electrocardiogram; ICE, intracardiac echocardiography; INR, international normalized ratio; IQR, interquartile range; JBI, Joanna Briggs Institute; LA, left atrium; LVEF, left ventricular ejection fraction; MI, mitral isthmus; MR, mitral regurgitation; MS, mitral stenosis; MV, mitral valve; MVR, mitral valve replacement; NA, not applicable; PFA, pulsed field ablation; PV, pulmonary vein; PVAI, pulmonary vein antrum isolation; PVI, pulmonary vein isolation; RF, radiofrequency; SD, standard deviation; SVC, superior vena cava; TEE, transesophageal echocardiography; TIA, transient ischemic attack; TTE, transthoracic echocardiography; VKA, vitamin K antagonist.

## `analysis_sets.csv`

The studies that enter each pooled analysis and each sensitivity analysis (46 sets). `code/01_prosthesis_groups.R` runs every row.

| Column | Meaning |
|---|---|
| `set` | Name of the set, used in the output files |
| `outcome` | Outcome, as named in form 08 |
| `description` | What the set is. "Both reports" are Bai 2014 and Lakkireddy 2011, which probably share patients. "Mixed-group studies" are Almorad 2022 and Scacciavillani 2025 |
| `studies` | Studies of the set |
| `events_changed` | Count used instead of the count of form 08. `Bai 2014=1`: only the tamponade is counted, not the pericardial effusion |
| `extra_intervals` | `yes`: a t-based and a profile-likelihood interval are added |
| `shown_in` | Where the result is printed in the article or its Supplement |

## `entrapment_exploratory_sets.csv`

The main analysis found no catheter entrapment. Two excluded reports, Wang 2009 and Liu 2010, each described one entrapment at a mechanical mitral valve, but the number of their patients with such a valve is uncertain. Enriquez 2017 does not mention entrapment. Each of the 28 rows adds one or more of these reports to the main set, with one of the possible numbers of patients. "One shared event" allows for the two reports describing the same event. "Worst case" assumes one entrapment in Enriquez 2017; this event was not observed. None of these sets is a main analysis.

| Column | Meaning |
|---|---|
| `set`, `description` | Name and content of the set |
| `studies_added`, `events_added`, `patients_added` | What is added to the main set (5 studies, 0 events, 318 patients) |

## `prisma_flow_counts.csv`

The counts of the PRISMA 2020 flow diagram (Figure 1): `item` (name used in the code), `description` and `n`.

## License

These files are released under the Creative Commons Attribution 4.0 International License; see [`LICENSE-DATA.md`](../LICENSE-DATA.md).
