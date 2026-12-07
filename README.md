# Open Data: Medical Students' Response to AI Feedback next to Supervisor Feedback on Clinical Clerkship Logs

This repository contains the pseudonymised data, the analysis code, and the prompts for:

> Kondo T, Kimura T, Donkers J, Nishigori H, Rovers S, Heeneman S. Valid but not a reason to act: AI feedback in clerkships, a mixed methods study. (manuscript in preparation)

The study allocated fifth-year medical students in a four-week clerkship rotation at Nagoya University, Japan, at random to receive weekly feedback from a large language model (GPT-4o) on their log entries next to supervisor feedback (intervention), or supervisor feedback only (control). Sixteen physicians from other institutions rated the first- and fourth-week weekly logs of 74 students, blind to group and week, with a rubric of three domains (experience, learning, goals; 1 to 5). Seven students in the intervention group were interviewed, and the interviews were analysed with reflexive thematic analysis.

## Repository structure

```
data/
  quantitative/
    scores_by_record.csv      # One row per weekly log: group, week, and the mean score of its ratings
    ratings_long.csv          # One row per rating (408 ratings by 16 raters)
    text_features.csv         # How much and how often students wrote, per weekly log
    student_departments.csv   # Each student's department, in three categories
    entry_days.csv            # For each student and working day: whether an entry was made, and when
    ai_feedback_times.csv     # When each weekly AI feedback was delivered (intervention group)
    LOCK.json                 # Record of the data lock (2026-09-07)
  qualitative/
    code_list.csv             # The 155 codes of the thematic analysis (Japanese and English)
    theme_definitions.md      # Themes, subthemes, and the codes attached to each (English)
analysis/
  run_analysis.R              # Reproduces the main quantitative results from data/quantitative/
  study4.R                    # All analysis functions used for the paper
  exploratory_results.csv     # Summary values of the exploratory analyses of the decline
  entry_timing.R              # Derivation of entry_days.csv and ai_feedback_times.csv (needs the raw logs)
  text_features.R             # Derivation of text_features.csv (needs the raw logs)
prompt/
  prompts.md                  # The system messages used to generate the AI feedback (Japanese and English)
```

## Data description

Students are identified by pseudonymous codes (`S001` ...), weekly logs by `entry_id` (student code and the Monday of the week) and `rating_id` (`R001` ...), and raters by `r01` ... . The tables linking these codes to persons are held by the research team and are not shared. The text of the logs, the feedback, and the interview transcripts are not shared, to protect the participants.

### `scores_by_record.csv`

| Column | Description |
|---|---|
| rating_id | Weekly log identifier used in the rating |
| entry_id | Student code and the Monday of the week |
| student_id | Pseudonymous student code |
| week_monday | Monday of the week (2025-01-13 is week 1, 2025-02-03 is week 4) |
| group | `intervention` or `control` |
| n_raters | Number of raters who scored the log (16 for the eight logs of the common set, otherwise 2) |
| exp, learn, goal | Mean score of the ratings on each rubric domain (1 to 5) |
| composite, exp_learn | Means of the three domains and of experience and learning (not used in the paper) |

### `ratings_long.csv`

One row per rating: `rating_id`, `rater_id`, and the integer scores `exp`, `learn`, `goal` (1 to 5).

### `text_features.csv`

| Column | Description |
|---|---|
| entry_id, rating_id, student_id, week_monday, group | As above |
| week | `pre` (week 1) or `post` (week 4) |
| n_chars_total | Number of characters in the weekly log |
| log_chars_total | Natural logarithm of n_chars_total |
| n_days_documented | Number of working days with an entry |
| chars_per_documented_day | Characters per documented day (analysed on the logarithmic scale) |
| n_chars_all_days, n_days_with_row, idx_* | Intermediate values used to check the counts |

The documentation rate is `n_days_documented` divided by the number of working days in the week (4 in week 1, 5 in week 4).

### `student_departments.csv`

`student_id` and `department_category` (`medical`, `surgical`, or `other`). Department names are not given.

### `entry_days.csv` and `ai_feedback_times.csv`

`entry_days.csv` gives, for each student and each working day of the four weeks, whether an entry was made (`documented`) and when it was first created (`first_created`). `ai_feedback_times.csv` gives when each weekly AI feedback reached a student in the intervention group (`delivered_at`). Both were added at the integration stage to follow up the discordant finding on the regular arrival of AI feedback.

## Reproducing the analysis

From the repository root, with R and the packages listed at the top of `analysis/run_analysis.R`:

```
Rscript analysis/run_analysis.R
```

This prints the numbers of students, raters, and ratings, the difference between the groups in the change from week 1 to week 4 on each rubric domain and text measure (linear mixed models, intervention minus control), and the analysis of entry timing. The comments in `study4.R` are in Japanese.

## License

This dataset is made available under the [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) license.

## Contact

Takeshi Kondo (ncukondo@gmail.com)
Center for Medical Education, Nagoya University Graduate School of Medicine
