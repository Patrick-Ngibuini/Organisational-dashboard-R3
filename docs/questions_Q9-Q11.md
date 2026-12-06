# Addendum: questions Q9–Q11

[`Asking_right_questions.pdf`](Asking_right_questions.pdf) is our homework for
lecture 2 and stops at Q8. While building the app we added three more questions,
each with its own view. They are written up here in the same format as the PDF:
the question with its variable parts in [brackets], its type, the user story it
comes from, and one acceptance criterion. Like Q1–Q8, every criterion uses the
course seed data (`data/seed.json`).

## A user story for Q9

The PDF leaves S9 unused. Step 1's decision includes "who to contact at a
partner organisation and *through which colleague*", and no story covered that
yet:

| # | User | As a [role], I want to [action in the app] so that I can [decision or outcome]. |
|---|---|---|
| S9 | Business developer | As a business developer, I want to locate the chain of colleagues, projects and contacts between one of our people and a partner contact, so that I know who can introduce me. |

## Questions

### Q9 · Shortest path

**Question:** Through which chain of colleagues, research groups, projects and
contacts is [person A] connected to [person B], when a path is defined as
[fewest steps / shared projects only / closest ties]?

**Type:** Diagnostic (*why* are these two people connected?) · **Story:** S9

**Acceptance criterion**

- **Given** the Network tab is open on the Shortest path view
- **When** the user picks From *An Claes* and To *Anke Janssens (partner)*, path
  definition *Fewest steps*, and clicks *Find path*
- **Then** the app shows the chain An Claes → DSAI (member, 100%) → CITYPULSE
  (funded with EUR 180,000) → Anke Janssens (partner contact, funding partner)
  in 3 steps, drawn as a small network and listed step by step. With *Through
  shared projects only* the chain becomes An Claes → XAICARE → Ilse Mertens →
  SENIORLINK → Anke Janssens (4 steps). *Closest ties* picks that same chain
  (cost 4: four project links of 1, against 5 through the group: 2 + 2 + 1).
  The rejected project SHELFVISION is never part of a path.

Covered by `test-insights.R` ("Q9 acceptance: An Claes to Anke Janssens",
"rejected projects are never used in a path").

### Q10 · Skills in use, and expertise that sits idle

**Question:** Which skills in [skill category] are held by people of
[research groups] who work on a project that runs on [reference date], and
which holders are on no running project?

**Type:** Descriptive · **Story:** S8 (where expertise sits), and Step 1's
decision of which people are free for the next proposal

The data does not link projects to the skills they need, so a skill counts as
*in use* when someone who holds it works on a running project.

**Acceptance criterion**

- **Given** the People tab is open on the Skills view, with all three research
  groups selected
- **When** the user sets the reference date to 1 June 2025 and the category to
  *energy*
- **Then** the chart shows Energy monitoring (Lars Hendrickx, Marie Lambrechts,
  Olivia De Coninck) and Building physics (Lars Hendrickx, Niels Van den
  Berghe) as in use, coloured by research group, through WARMWIJK and
  SENSEHOME, and the title reads "On 2025-06-01, 2 of 2 energy skills are in
  use on running projects; every holder is on one". When the reference date is
  set to 29 November 2026, after both projects ended, both bars turn grey (on no
  running project) and the title reads "On 2026-11-29, none of the 2 energy
  skills is in use: no holder is on a running project".

Covered by `test-insights.R` ("Q10 acceptance: energy skills in use on
2025-06-01, per group", "skill_use_headline handles no holders and no running
projects").

### Q11 · KPIs and the Excel report

**Question:** What is the budget, how many applications were approved and how
many external contacts are involved for [research groups] in [year range],
per year, and can I take those numbers to the head of department?

**Type:** Descriptive · **Story:** S5

Rejected projects add no budget. A project counts in the year it starts (or
the year it was applied for, if it has no start date). An application counts in
the year it was approved.

**Acceptance criterion**

- **Given** the Overview tab is open
- **When** the user selects only research group SET and the years 2023 to 2025
- **Then** the cards show a budget of EUR 530,000, 2 approved applications and
  5 external contacts; the budget per year shows EUR 320,000 in 2023
  (WARMWIJK), EUR 210,000 in 2024 (SENSEHOME) and nothing in 2025; and
  *Download report (Excel)* gives a file with the sheets KPIs, Per year and
  Projects that hold the same numbers.

Covered by `test-mod_kpis.R` ("Q11 acceptance: SET in 2023-2025", "overview
outputs render and the report downloads").
