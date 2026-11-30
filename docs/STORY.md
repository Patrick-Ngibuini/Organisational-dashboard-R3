# Dashboard story (R3 ReE)

## Audience and message

- **Audience:** business developer (weekly), project administrator (when data changes), head of department (overviews). New researchers use it to find colleagues.
- **Message (one sentence):** *Where are we exposed, and what should we do about it?*
  Exposed = projects that ended without anyone noticing, partners we are about to lose, skills and projects that depend on one person.

## Three acts

| Act | View | What it shows |
|---|---|---|
| Beginning | **Overview** | Headline from the data: "On paper N projects are running; by their dates, M." Few big numbers, yearly budget chart, Excel export. |
| Middle | **Network**, **Projects**, **People** | Who is connected, when projects end, who holds which skills. Details on click. |
| End | **Actions** (on Overview or People) | Partners to contact, skills to cross-train with a suggested stand-in, records to correct. |

## Scenarios ("what if")

1. **Trust gap:** stored status vs status derived from dates (built: `projects_eff()`).
2. **Someone leaves:** skills that drop to zero holders, projects that lose their lead, contacts that lose their link.
3. **Who could step in:** similarity-based recommendation (see below).
4. **Partners cooling off:** months since our last running project per company (builds on Q7, Q1).
5. **Capacity runway:** people on running projects per month, with a toggle "treat AIAUDIT as approved" (builds on Q8).

## "Who could step in" (ML element)

- Each employee is a vector over the 16 skills, level basic 1 to expert 4, weighted by skill rarity.
- Cosine similarity between the leaver and each colleague, computed once at start-up.
- Every result is explained: shared skills, and skills the stand-in would still lack or hold at a lower level.
- Availability and group are shown next to the score, not mixed into it.
- Honest framing: a similarity-based recommendation, not a trained model (20 employees, nothing to train on).

## D3 visual

Arc diagram of people (`r2d3`): people on a line grouped by research group, one arc per shared project, thickness = number of shared projects. Selecting a leaver fades the arcs that break and highlights stand-ins. Click writes `selected_node`.

## Decisions

| Topic | Decision |
|---|---|
| Presentation date | 14 December; feature freeze 11 December |
| D3 | Arc diagram of people |
| Q3 "link to edit" | Replace with a "what to correct" column (stored status -> effective status). Editing is out of scope; the data layer is read-only. |
| Export | Excel only |
| Scope | Must and Should first; Could tier (Q9, Q10) dropped if time runs short |

## Priority

- **Must:** declutter, Q11 gaps (approved applications per year, external contacts), Q1, Q5, leaver impact + stand-ins, arc diagram
- **Should:** Q8, Q7
- **Could:** Q9, Q10

## Limits to state openly

- `fte_percentage` is empty, so capacity counts people, not FTE.
- No cost data: budget views show distribution and dependency, not what money buys.
- Results depend on the reference date.
- Data is fictional.
