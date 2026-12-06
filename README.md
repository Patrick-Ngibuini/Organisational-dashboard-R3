# R3 ReE Research Network

An R Shiny dashboard that turns a research department's informal network
knowledge — who worked on what, with which partners, with which skills — into a
graph you can explore, check and trust.

## Why this app

When a new call for proposals opens, the same questions come back, and today
they are answered by asking around:

1. *Who in our department has done something with X, and which companies did we
   work with on it?*
2. *Which partners do we already know in the energy sector, and through which
   projects?*
3. *Who is the right colleague to ask about explainable AI in healthcare?*

The app answers them from data. It stores projects, employees, research groups,
skills, external contacts and companies as a **graph**: everything you can click
is a node, and every relation (works on, funds, participates in, member of, has
skill) is an edge that carries its own numbers — budget, role, percentage,
skill level.

A second goal is **trust**. The dataset's stored project status is out of date
for 7 of the 10 projects (a project marked *running* that ended a year ago).
The app never shows a stored value blindly: it derives the real status from the
dates and flags every record that needs correcting.

## What the app shows, and why

The app opens on those three questions and every screen exists to answer one
of them, or to go one step deeper. Twelve views in five tabs:

| Tab | What you see | Why it is there |
|---|---|---|
| **Start** | The three questions as cards, each one click from its answer, **Find an expert**, and the size of the dataset at a glance. Find an expert: type any topic and get the colleagues who know about it (ranked, with the skill, project or bio text that matched), the projects on it, and the companies we worked with on them. A link like `…/?q=dashboards` opens with that search | Questions 1 and 3 answered directly; question 2 jumps to the network |
| **Overview** | One-sentence headline (projects really running, idle staff, records to correct), KPI cards, budget and approved applications per year, key contacts (in at least N projects, with their role in each; click one to select them, **Show in the network** to open their neighbourhood) and partners with no running project, Excel export | The state of the department at a glance, and which partners to keep warm (Q1) |
| **Network** · Network | Interactive graph (visNetwork) with view presets (people & projects, partners with our research groups, people & skills). Click a node for its details; double-click for its neighbourhood (a company: its departments, their contacts, those contacts' projects and the research groups funding them, also listed in the details panel) | Question 2: research group SET + the Partners view shows the energy partners and the projects that link us |
| **Network** · Shortest path | The chain of people, projects and contacts between two people (in plain words: “works on as researcher”, “funded with EUR 90,000”), by fewest steps, shared projects only, or closest ties. Opens with an example | “Who can introduce me to …?” — our definition of network distance |
| **Network** · What if a project ends? | Which partners lose their last link with us when a project ends on a given date. Opens with the first project at its planned end | The network as something that changes, not a snapshot |
| **Projects** · Timeline | Dated projects per research group, coloured by real status, with a “today” line at the reference date | When things run and overlap |
| **Projects** · Budget split | Budget per research group, stacked by project, each block named | Budget lives on the funding edges, so a project funded by two groups is split correctly |
| **Projects** · Status check | Every project whose stored status contradicts its dates: stored and real status side by side, the correction and the reason, and an **Apply** button per row (approve or reject for a submitted project whose start has passed) that writes the new status to the database after a confirmation | The trust goal: what to correct in the source data, and correcting it in one click (Q3) |
| **Projects** · Edit project | A form to add, change or delete a project: its fields and dates, the budget per research group, and the team (responsible, researchers, support). A project selected elsewhere opens here; saving checks the business rules first, then the app reloads on the project | Keeping the records right in the app, so the answers on the other tabs can be trusted |
| **People** · Who could step in | Arc diagram of who shares projects, and the best stand-ins for a person: match in %, what they already know and what they would need to learn | If someone leaves: which knowledge is lost and who can take over |
| **People** · Skills | A list of the skills held by few people and who holds them (Q5), next to one bar per skill: holders on a running project coloured by research group, holders on no running project in grey (Q10); one category filter | Where knowledge is fragile, where it is needed now, and which expertise sits idle |
| **People** · Free staff | For the research groups in the sidebar: one bar per person up to the planned end of their last running or approved project, with the end of a look-ahead window (1–12 months) marked, and a table of who is free by then and their next project | Question 8: who becomes available in the coming months, based on planned end dates |

After the intermediate presentation we cut two separate views (key contacts,
suggested collaborations) to keep the dashboard focused: key contacts moved to
the Overview. The calculations stay in `R/insights.R` and stay tested. Free staff
was cut too and then brought back as a forecast, because only that view answers
question 8 (who is free in the next N months); who is free now is also shown in
the search results and the stand-ins.

The sidebar filters (reference date, research group, project status, period)
apply to every tab, and only the filters that act on the current tab are shown.
On the Overview, project status and period only act on the key contacts; the
KPIs and charts there follow the tab's own year slider.
Colours are the same everywhere (Okabe–Ito, readable for colour-blind users):
one colour per research group, one per project status.

How the inputs, calculations and outputs connect is drawn in
[`docs/app_diagram.mmd`](docs/app_diagram.mmd) (Mermaid). Each output in the
diagram is tagged with the question it answers (Q1–Q11). Q1–Q8 come from
[`docs/Asking_right_questions.pdf`](docs/Asking_right_questions.pdf); Q9
(shortest path), Q10 (skills in use and idle holders) and Q11 (KPIs and the
Excel report) were added while building and are written up in the same
format in [`docs/questions_Q9-Q11.md`](docs/questions_Q9-Q11.md).

## How to run

### With Docker

You need Docker (Docker Desktop on Windows and macOS) and the dataset
**`seed.json`** (see [Data](#data)).

1. Copy `seed.json` into the `data/` folder: `data/seed.json`.
2. From the repository folder, run:
   ```sh
   docker compose up
   ```
   The first time, Docker builds the image and installs the packages pinned in
   `renv.lock`. This takes a few minutes; later starts reuse the image.
3. Open <http://localhost:3838>.

`data/` and `db/` are mounted from the repository folder. On the first start
the app builds `db/app.sqlite` from `data/seed.json`, and the database stays
there between runs. It is the same file the app uses when you start it from R.
After you change the code, run `docker compose up --build`.

### Without Docker

To run the app from R, which you also need for the tests:

#### Requirements

- **R 4.6.2** — <https://cran.r-project.org>
- **Rtools 4.6** (Windows only) — a few packages are built from source
- **RStudio** (recommended) — <https://posit.co/download/rstudio-desktop/>
- The dataset **`seed.json`** (see [Data](#data))

All R packages and their exact versions are pinned in `renv.lock` (shiny,
bslib, visNetwork, plotly, DT, r2d3, igraph, RSQLite, dplyr, writexl, testthat,
…). You do not install them one by one.

#### Steps

1. Clone the repository and copy `seed.json` into the `data/` folder:
   `data/seed.json`.
2. Open `Organisational-dashboard-R3.Rproj` in RStudio. renv activates itself
   through `.Rprofile`.
3. In the R console, install the packages (first time only, takes a few
   minutes):
   ```r
   renv::restore()
   ```
4. Start the app:
   ```r
   shiny::runApp()
   ```
   On the first start the app builds the database `db/app.sqlite` from
   `data/seed.json`. Later starts read the database directly.

### Other data

To load other data, use **Import / export** at the right of the navbar: export
saves everything as a JSON file in the `seed.json` format, import replaces all
data with such a file. The import is checked first and only replaces the
database when the whole file is valid; then the page reloads with the new data.
To go back to the course dataset, import `data/seed.json`, or delete
`db/app.sqlite` and start the app again.

To change one project, use **Projects · Edit project** (or Apply on the Status
check for its status). Changes are written to `db/app.sqlite` straight away;
export first if you want to keep the data as it was.

### Tests

```r
testthat::test_dir("tests/testthat")
```

The tests cover the import (including rollback on invalid data and an
export → import round trip), the business rules, all derived values and
insight calculations, and the server logic of the tabs. They need
`data/seed.json`.

## Data

### Source

The data is the fictional seed dataset of the course assignment (*Research CRM
Network Graph*, UCLL): `seed.json`, available on Toledo with the assignment.
**It is not included in this repository**, as the course asks. Every person,
company and project in it is invented.

It holds 3 research groups, 20 employees, 16 skills, 10 projects, 6 companies
with 8 departments, 15 external contacts and about 150 relations.

### From JSON to dashboard

1. **Read** — `import_seed()` (`R/db.R`) parses `seed.json`. Records refer to
   each other by natural key (email, project acronym, group abbreviation,
   company name, skill name), never by an id.
2. **Clean** — skill names are trimmed and case-folded, so `Python` and
   ` python ` are the same skill; an unknown skill name creates a new skill. A
   company without departments gets one called `General`.
3. **Store** — everything goes into a **SQLite** database, `db/app.sqlite`: one
   table per node type and one per edge type. The schema enforces the
   enumerations (status, roles, levels, company types), percentages between 0
   and 100, budgets ≥ 0, and the delete rules (deleting a node deletes its
   edges; deleting a company that still has departments is refused).
4. **Validate** — `validate_data()` (`R/validate.R`) checks the business rules:
   at most one responsible person per project, end date after start date,
   approval not before application (errors), and more than 100 % group
   membership (a warning). The whole import runs in one transaction: one error
   and nothing is stored.
5. **Read back** — `read_all()` (`R/read.R`) returns one clean table per node
   and edge type, with real dates and ordered skill levels. The app reads the
   database once at start-up.
6. **Derive** — `projects_eff()` (`R/derive.R`) adds the values that are never
   stored: total budget (sum of the funding edges), duration in months, the
   *effective status* from the dates and the reference date, and a mismatch
   flag with its reason. `build_graph()` turns the tables into one node table
   and one edge table for the network; `filter_graph()` applies the sidebar
   filters.
7. **Analyse** — `R/insights.R` computes what the tabs show: skill similarity,
   stand-ins, rare skills, key contacts, free staff, shortest paths,
   the what-if simulation, partner runway and collaboration suggestions;
   `R/search.R` does the expert search.

`export_seed()` writes the database back in exactly the `seed.json` format;
`replace_database()` imports a file into a scratch database and only swaps it in
when it is valid. Both are behind **Import / export** in the navbar.

## Decisions

- **Effective status instead of stored status.** The status filter and all
  charts use the status derived from the dates; the stored status is shown
  next to it in the Status check.
- **Keyword search instead of an embedding model.** Find an expert matches the
  query words against skills, bios and project texts, forgiving enough to find
  “home-care” for “healthcare” (shared prefixes and parts of compound words). It
  runs locally, so no personal data leaves the machine, and every hit says why
  it matched. The trade-off: it does not know that “energy” and “heat pump” are
  related, which is why the energy question goes through the research group.
- **No trained model.** With 20 employees and no labelled examples there is
  nothing to train on. Similarity is a weighted cosine similarity on skill
  levels (basic 1 … expert 4, rare skills weigh more); network distance is a
  shortest path with explicit edge costs (a shared project costs 1, a shared
  group 2, a shared skill 3). Both are explainable: the app shows the shared
  skills and the actual path. The collaboration suggestions are backtested on
  the projects before 2024.
- **SQLite** — a local, single-file database is all a single-user app at this
  scale needs, and edges are ordinary tables with their own attributes.
- **visNetwork** for the graph — click, double-click, hover and zoom out of the
  box, and highlights can be updated without redrawing. igraph does the graph
  calculations (shortest path, communities).
- **Edit forms for projects, the rest through import.** Projects are what
  goes out of date (status, dates, team, budget), so they get a form:
  Projects · Edit project adds, changes or deletes one, with its funding and
  team. `save_project()` writes it in one transaction and runs
  `validate_data()` before it commits, so a change that breaks a business rule
  (end before start, two people responsible) changes nothing and says why.
  Saving reloads the app, like an import, because every tab reads the data
  once. The acronym of an existing project cannot be changed (other tables
  refer to it), and a project's external contacts are not edited in the form.
  The Status check can also write the status its dates give (or approve /
  reject a submitted project); the status written is the one at the sidebar's
  reference date.
- **Differences from the assignment brief** — only projects have an edit
  form (people, companies, contacts and skills change through JSON import);
  the search is keyword-based rather than semantic, and the grounded chat
  (optional in the brief) is not built.

## Project layout

| Path | Purpose |
|---|---|
| `app.R` | Loads the data once, builds the page (navbar, sidebar) and wires the tabs |
| `R/db.R` | Database schema, `db_connect()`, `import_seed()`, `export_seed()`, `replace_database()`, `set_project_status()`, `save_project()`, `delete_project()` |
| `R/read.R` | `read_*()` functions: one clean table per node and edge type |
| `R/validate.R` | Business-rule checks, `validate_data()` |
| `R/derive.R` | Derived values and the graph: `projects_eff()`, `build_graph()`, `filter_graph()`, `ego_graph()`, `company_ego()`, `node_details()` |
| `R/insights.R` | The calculations behind every tab |
| `R/search.R` | Find an expert: `expert_search()` |
| `R/theme.R` | The one colour palette and chart style used on every tab |
| `R/mod_start.R` | Start tab |
| `R/mod_kpis.R` | Overview tab |
| `R/mod_network.R` | Network tab |
| `R/mod_projects.R` | Projects tab |
| `R/mod_edit.R` | Projects · Edit project: the project form |
| `R/mod_people.R` | People tab |
| `R/mod_data.R` | Import / export dialog (navbar) |
| `www/arc_diagram.js` | D3 arc diagram used on the People tab (through r2d3) |
| `tests/testthat/` | Unit and server tests |
| `docs/app_diagram.mmd` | Mermaid diagram of inputs → calculations → outputs |
| `docs/Asking_right_questions.pdf` | Our analysis questions (Q1–Q8): users, stories, acceptance criteria |
| `docs/questions_Q9-Q11.md` | Addendum: Q9–Q11 and story S9, in the same format |
| `presentation/R3_ReE_Research_Network_final_presentation.pptx` | Final presentation (20 min): the story, the five demo steps with screenshots, the model and its limits; speaker notes included |
| `Dockerfile`, `docker-compose.yml` | The image (R 4.6.2, packages from `renv.lock`) and `docker compose up` on port 3838, with `data/` and `db/` mounted |
| `data/build_csv.py` | Course script that flattens `seed.json` into CSVs (not used by the app) |

Each tab is a Shiny *module*: the UI and server code of one tab live together in
one `R/mod_*.R` file, so a tab can be changed without touching the others.
