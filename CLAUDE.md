# Project context

Course materials and public website for **NRES 470/670: Applied
Population Ecology** (UNR), taught every spring by Kevin Shoemaker.
This file was first written Dec. 5, 2026, at the start of a
semester-long update for **Spring 2027**; the same process will repeat
each spring.

- **Students:** about 45 in most years (about 35 expected for Spring
  2027), mostly undergraduates (wildlife ecology and
  conservation majors; prerequisites are an ecology course and NRES 310).
  A few graduate students enroll through the cross-listed NRES 670 and
  have extra expectations (see the syllabus, `index.Rmd`). Many students
  are uneasy with math and new to R. Most have taken one calculus
  course and one descriptive statistics course, but their working
  skills are thin (instructor, Dec. 18, 2026). See "Math in the
  course" under "Level and tone" for what they are asked to do.
- **TA:** the course has one teaching assistant, who helps run labs and
  does much of the grading. Name and office hours for 2027: to be added.
- **Scale is a design constraint.** Every activity, assignment and exam
  has to work for ~45 students with one instructor and one TA. See
  "Designing for 45 students".
- **Content:** exponential and logistic growth, Allee effects,
  age-structured and matrix models, stochasticity and uncertainty, small-
  and declining-population paradigms, PVA, metapopulations and
  source-sink dynamics, parameter estimation (mark-recapture), competition
  and predation.
- **Textbook (instructor, Dec. 13, 2026):** Gotelli, *A Primer of
  Ecology*, is out of print. The syllabus lists it as the textbook
  with no purchase link and asks students to try to find a used
  physical copy; any edition is acceptable. The syllabus does not
  mention the WebCampus chapters (the instructor announces those).
  Stevens' free online *Primer of Ecology
  using R* (https://hankstevens.github.io/Primer-of-Ecology/) is
  listed as optional and more advanced. The web pages and handouts
  are the main materials. The Gotelli chapters used in the course are
  already posted on WebCampus (instructor, Dec. 13), so the schedule
  can keep assigning them. Other readings are assigned on WebCampus
  (Canvas). Don't link to third-party copies of books.
- **Software students use:** InsightMaker (web-based systems models),
  Excel or Google Sheets, and R. Top Hat was dropped for 2027; printed
  weekly handouts replace it.
- **Schedule (Spring 2027, instructor, Dec. 5, 2026):** Monday and
  Wednesday lectures at 10am (50 min), Friday lab 3 to 5:45pm, all in
  FA 337. Instructor office hours as in 2026 (Wed. 11am to noon, FA
  220e; may change). TA not finalized; listed as TBD on the
  syllabus. The
  schedule of record is `CourseSchedule.csv`, rendered by `schedule.Rmd`.
  Spring 2027 instruction runs Jan. 19 to May 4, with spring break Mar.
  20-28, prep day May 5 and finals May 6-12 (UNR academic calendar; check
  it again before building the schedule).
- **Assessment (instructor, Dec. 10, 2026; on the syllabus):** labs 20%
  (7 labs as of Dec. 13; the in-lab paper part is at least half of each lab's
  points), weekly handouts 10% (completion, checked by the TA, lowest
  two dropped; replaces Top Hat), group PVA project 30%, three equally
  weighted midterms 40%. The final exam is optional and cumulative: it
  replaces the lowest midterm score if higher, and stands in for a
  missed midterm. Each midterm focuses on its own block with a few
  questions reaching back. Still being considered by the instructor
  (not adopted): dropping the final and dropping the lowest midterm.
- **About the instructor:** R is home base. Background in ecology and
  conservation biology.

# Where things live

| What | Where | Public? |
|:-----------------------------|:-------------------------------------|:--------|
| Website source and rendered pages | this repo, `gh-pages` branch | yes |
| Exams, exam keys, gradebooks | `C:\Users\kshoemaker\Box\NRES 470\Exams` | no |
| Lab answer keys, worked files | `C:\Users\kshoemaker\Box\NRES 470\Lab1` ... `Lab8` | no |
| Student work | `C:\Users\kshoemaker\Box\NRES 470\Student_work`, `Final Projects` | no |
| TA documents | `C:\Users\kshoemaker\Box\NRES 470\` | no |

- **The repo is public** (https://github.com/kevintshoemaker/NRES-470,
  served at https://kevintshoemaker.github.io/NRES-470/). Anything
  committed here, this file included, can be read by students.
- **Never put in the repo:** exams or exam drafts, question banks, answer
  keys, grading rubrics that give answers away, grades, student names,
  student work, or notes about individual students. These go in Box.
- The Box folder is attached through `.claude/settings.local.json`
  (local only, excluded from git). If a thread can't reach it, ask the
  instructor to attach the folder; don't fall back to the repo.
- **Copyrighted material stays out of the repo** (instructor, Dec. 5,
  2026: "I was not careful enough in the past"). Published papers and
  book chapters live in Box under `Readings` and reach students through
  WebCampus. Pages cite a reading as plain text, with "(available on
  WebCampus)" where it helps; they do not link to a PDF of it. All
  papers and the Gotelli chapters were moved out on Dec. 5. `pdf/` now
  holds only `im_reference.pdf` (Fortmann-Roe 2014, the InsightMaker
  paper, open access under CC BY, so it can stay).
- Never `git add -A`; add paths by name.
- **Related repos, for reference only** (same instructor, same way of
  working with Claude): `E:\GIT\NRES-746` (graduate Advanced Analysis;
  its `CLAUDE.md` is the fullest record of conventions that worked) and
  `E:\GIT\Causal-Inference` (NRES 701A, Spring 2027). Don't edit them
  from this project.

# How threads are organized

The instructor starts a new thread for each week of lectures and labs,
and one for each exam (two midterms and the final). Every thread should:

1. Read "Development status" at the bottom of this file first.
2. Do the week's or exam's work.
3. Before ending, update "Development status" (what was built, what was
   taught, what is still open) and any rule in this file that the
   instructor changed or added during the thread. Date each change.

Record new conventions here when the instructor states them, with the
date. Don't promote a one-off choice into a rule without asking.

# The website

An R Markdown site at the repo root (`_site.yml`, `output_dir: "."`),
`spacelab` theme, rendered HTML committed alongside the source. GitHub
Pages serves the `gh-pages` branch; `master` is not the working branch.

- **Pages:** `index.Rmd` (syllabus), `schedule.Rmd`, `INTRO.Rmd`,
  `LECTURE1.Rmd` to `LECTURE18.Rmd`, `LAB1.Rmd` to `LAB7.Rmd`,
  `FINAL_PROJECTS.Rmd`, `EXTRA_CREDIT.Rmd`, `Links.Rmd`, and three
  `PVA*_421.Rmd` pages written for NRES 421. Lecture numbers are not week
  numbers; `CourseSchedule.csv` maps them to dates.
- **Render** one page with `rmarkdown::render_site("<page>.Rmd")` so it
  gets the navbar. Each page's navbar is baked in at render time, so a
  menu change in `_site.yml` reaches other pages only when they are
  re-rendered.
- **R:** `Rscript` isn't on the bash PATH; use
  `"/c/Program Files/R/R-4.5.1/bin/Rscript.exe"`. The pandoc on PATH is
  1.17; render with RStudio's pandoc 3 by setting
  `Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools")`
  before `render_site()` (this is how `index.html` was rebuilt Dec. 5).
- **Companion scripts:** `code/<PAGE>.R`, made from the page by
  `rmd2rscript()` (defined at the bottom of `index.Rmd`; it writes into
  `code/`). Pages link to them.
- **Syllabus PDF (Dec. 10, 2026):** `pdf/NRES470_syllabus.pdf` is built
  from `index.Rmd` by `code/make_syllabus_pdf.R` (LaTeX via MiKTeX;
  run it from the repo root with `RSTUDIO_PANDOC` set as above).
  Rebuild it whenever the syllabus changes. The navbar has a
  "Schedule and syllabus" dropdown: course schedule, syllabus web
  page, syllabus PDF. On Dec. 10 only `index.html` and `schedule.html`
  were re-rendered; the other pages' navbars were patched in place.
- **Widgets (instructor, Dec. 13, 2026):** same convention as NRES 746
  and NRES 701A. Each interactive widget is a standalone HTML/JavaScript
  file in `widgets/`, placed by an R chunk that calls
  `widget("name.html")`, so running that chunk in RStudio opens the
  widget in the Viewer. Never put a widget in a `{=html}` raw block.
  Plain JavaScript, no Shiny (no server on GitHub Pages).
  - The helper `_widget.R` is at the repo root (copied Dec. 13 from
    the NRES 701A repo, paths adjusted). `source("_widget.R")` in the
    page's setup chunk. First widget, to use as the model:
    `widgets/lambda_growth.html` on `exponential_growth` (one slider
    for Lambda, the bighorn example, fixed axes so curves can be
    compared; wrapper class `w470exp`, ids prefixed `exp-`). Built
    Dec. 13.
  - `widgets/linear_growth.html` on `why_models` (Dec. 18): one
    Simulate button that steps N + c year by year. It uses made-up
    numbers (10 cranes, 3 a year) because students work out the real
    crane numbers by hand on the week 1 handout. Class `w470lin`, ids
    prefixed `lin-`.
  - `widgets/birth_death.html` on `exponential_growth`, after Eq. 8
    (Dec. 21; the instructor's design): sliders for b and d, B = bN
    and D = dN against N with the gap shaded green or red, r = b - d
    as a derived value, and a time-unit menu (year, month, day) that
    converts b and d. No population-over-time panel (instructor, Dec.
    21): it shows only what all exponential growth shares, before
    discrete versus continuous. Class `w470bd`, ids prefixed `bd-`.
  - **Widget or InsightMaker? (instructor, Dec. 13, 2026):** a simple
    demo that illustrates one specific learning objective is an
    embedded widget; a more complex demo with many sliders is an
    InsightMaker model.
  - Use them wherever one helps illustrate a key point, for lecture
    and for students to try outside class. Keep each one simple: one
    clear point and only the controls that point needs.
  - A widget that shows numbers computed on the page gets them from the
    page's own R code: `widget("name.html", data = d)` writes `d` into
    the page as JSON and the widget reads `window.widgetData["name"]`.
  - Scope each widget's CSS under a wrapper class and prefix its element
    ids, so several widgets can share a page.
- **Model diagrams (Dec. 18, 2026):** `_diagrams.R` at the repo root
  has base R helpers; `source("_diagrams.R")` in the setup chunk.
  `stock_flow()` draws one stock with its flows, plus optional rate
  variables and feedback links (the exponential growth diagram).
  `life_cycle(A)` draws a life cycle from a transition matrix (FROM
  the column, TO the row), with numbers or symbols such as `"F[3]"`.
  `step_loop()` draws steps in a cycle (the modeling loop).
  Use these so diagrams look the same across pages, and give the
  chunk a `fig.alt`. First use: `why_models` (bathtub, then
  cranes; the instructor added the crane one).
- **Notation for the first model (instructor, Dec. 18, 2026):** start
  from N_{t+1} = N_t + Delta N, true for any population, then state
  the assumption Delta N = c. Use c after that, so the constant is
  not mistaken for a general rule. Each later model replaces the
  Delta N line (week 2: Delta N = r N_t).
- **License (instructor, Dec. 13, 2026):** text, figures made for the
  course and widgets are CC BY-NC-SA 4.0; R code is MIT (`LICENSE.md`).
  Every page carries a footer notice from `_footer.html`, set through
  `output: html_document: includes: after_body` in `_site.yml`, and
  the syllabus has a "Reuse of course materials" section. On Dec. 13
  only `index.html` was re-rendered; the footer was patched into the
  other pages' HTML. The footer links to `LICENSE.md` on `gh-pages`,
  which resolves once this branch is published. Still to do (January
  pass): credit or replace third-party images in `figures/`, which the
  license does not cover. The instructor was pointed to UNR's
  intellectual property policy; not checked by Claude.
  - **Image sources checked so far (Dec. 18):** all images on
    `why_models` (kept, with credits; the prairie dogs photo was CC0
    on Pixabay in 2015) and on `exponential_growth`. On the latter,
    the Elton portrait (Tyler Prize site, all rights reserved) and the
    feedback diagram (no source found) were replaced, along with the
    human population graph; the two drawn figures come from
    `code/make_growth_figures.R`. `PVA1_421` got the same new figures,
    but its other images have not been checked. No openly licensed
    portrait of Elton was found on Wikimedia Commons.
  - **How to check one:** compare the file's SHA-1 with Wikimedia
    Commons and English Wikipedia (API `list=allimages`, `aisha1`),
    then TinEye for the rest. The credit goes in italics under the
    image.
- **Hidden "where to land" notes (instructor, Dec. 13, 2026; as in
  NRES 746 and NRES 701A):** right under each discussion question or
  in-page prompt on a topic page, a ```` ```{asis, echo=FALSE} ````
  chunk holds a *Land:* note with the points the discussion should
  reach. The instructor reads and edits them in the `.Rmd` when
  rewriting or judging a question, without opening the instructor
  guide; they never reach the HTML.
  - Never use `<!-- -->` comments for this: they end up in the public
    HTML source.
  - The `.Rmd` is in the public repo, so the notes can be found on
    GitHub. Keep answers that must stay private (lab and exam keys)
    out of them.
  - The Box instructor guide keeps its own copy. When a question
    changes, update its hidden note and flag the guide.
  - After rendering, check that "Land:" does not appear in the page's
    HTML.
- **Year roll-over:** pages carry "Spring 2026" in their YAML and the
  syllabus has 2026 dates, TA and Top Hat join code. Updating these for
  2027 is part of the first threads.
- Check a page in the browser before committing: launch config `site`
  in `.claude/launch.json` (local only) serves the repo on port 8470. Commit and push only
  when the instructor asks.

**Structure (instructor, Dec. 5, 2026):** one lecture page per topic,
not one page per week as in NRES 746. A topic can span more or less
than a week.

**Page names (instructor, Dec. 13, 2026):** rebuilt pages are named by
topic, with no numbers (`why_models.Rmd`, `exponential_growth.Rmd`;
labs as `lab_<topic>.Rmd`, with the lab number only in the title, the
navbar and the schedule). When a topic page or lab has been fully
rebuilt from the legacy page, the legacy `.Rmd` and `.html` move to
`archive/` with `git mv`, and links to them in other pages, `_site.yml`
and `CourseSchedule.csv` are pointed at the new page (other pages'
HTML is patched in place, navbar included).

**What a weekly thread produces (instructor, Dec. 13, 2026):** the
topic page(s) and lab page in the repo; and in Box, never in the repo,
a weekly handout with key and a short instructor guide
(`Weekly/Week<NN>/`), plus the lab's paper sheet and keys
(`Lab<N>/2027/`). The Box documents are written in R Markdown and knit
to PDF next to their sources. The guide gives a minute-by-minute plan
with the breaks for activities, materials, the TA's grading with time
estimates, and an "As taught" section to fill in. Student-facing
wording is "part 1" (paper, in lab) and "part 2" (computer, due the
next week), matching the syllabus; "Act 1/Act 2" is used only in this
file. The paper sheet is not posted on the site, and the public lab
page must not give away its answers.

**Pushing:** `git push` from the command line worked on Dec. 8, 2026
(it had failed on Dec. 5 with a stale credential). Push only when the
instructor asks; if it fails again, ask the instructor to push from
GitHub Desktop.

# Repository layout

Reorganized Dec. 5, 2026 on branch `reorg-2027` (before that, about 290
supporting files sat loose at the root). `rmarkdown::render_site()`
only renders `.Rmd` files at the root, so pages stay there; everything
they use lives in a folder.

| Folder | Holds |
|:-----------------|:-------------------------------------------------------|
| root | page sources (`*.Rmd`), rendered pages (`*.html`), `_site.yml`, `CourseSchedule.csv`, knitr output folders (`<PAGE>_files/`), `site_libs/` |
| `figures/` | every image a page shows (photos, diagrams, screenshots) |
| `pdf/` | the instructor's own PDFs only (no published papers; see "Where things live") |
| `data/` | CSV, Excel, MARK input files and zips that pages read or students download (`data/lab1_stuff/`, `data/lab3/` are older lab bundles) |
| `code/` | companion R scripts for pages |
| `docs/` | Word and PowerPoint files: rubrics, handouts, slides, old syllabus exports |
| `archive/` | nothing live: scratch scripts, `test` page, email attachments; `archive/rendered/` has old PDF/Word exports of pages and LaTeX logs |

Rules going forward:

- A new image goes in `figures/`, a new reading in `pdf/`, a new data
  file in `data/`, and is referenced with that prefix
  (`![](figures/x.png)`, `read.csv("data/x.csv")`). Nothing new at the
  root except a page.
- `<PAGE>_files/` folders are knitr figure output and must stay tracked
  (the HTML points at them). `<PAGE>_cache/`, `.Rproj.user/`,
  `.Rhistory`, `*.log`, `*.tex` and Word lock files are ignored.
- When instructor-only material is added (lecture guides, as in NRES
  746), give it its own folder, `lecture_notes/`, and remember the repo
  is public.
- Ask before deleting anything in `archive/`.
- After moving or renaming a file, run a link check over the rendered
  HTML (every local `src`/`href` must resolve, with matching case,
  since GitHub Pages is case-sensitive and Windows is not).

How the Dec. 5 move was done, in case something turns up broken: files
were moved with `git mv`; references were rewritten by text replacement
in the `.Rmd`, `.html`, `_site.yml`, `CourseSchedule.csv` and `code/*.R`
files. Only `index.html` was re-rendered. The other pages' HTML was
patched in place, so their HTML has not been rebuilt from source since
Spring 2026. The companion scripts in `code/` were patched too, not
regenerated.

# Course map

The order topics are taught (Spring 2026 schedule). Lecture numbers
are page names, not weeks.

| Weeks | Topic | Lecture pages | Lab | Gotelli |
|:------|:-------------------------------|:---------------------|:-----------------------------|:------|
| 1-2 | Course intro; why we model populations; what a population is; exponential growth | `why_models`, `exponential_growth` (rebuilt Dec. 13 from `INTRO`, `LECTURE1`, `LECTURE2`) | Lab 1 (`lab_growth_math`: exponents, logs, rates of change; first InsightMaker model); Lab 2 (`lab_exponential_growth`: wild horses) | Ch. 1 |
| 3-4 | Malthus and limits to growth; density dependence and logistic growth; Allee effects (passenger pigeon) | `LECTURE3`, `LECTURE4`, `LECTURE5` | Lab 2: density dependence, maximum sustainable yield (anchovy) | Ch. 2 |
| 5-7 | Age structure and life tables; matrix population models (teasel, loggerhead) | `LECTURE6`, `LECTURE7` | Lab 3: life tables and age-structured models; Lab 4: matrix models in R and InsightMaker | Ch. 3 |
| 8 | Review and Midterm 1 | | Lab 5: stochasticity and uncertainty | |
| 9 | Stochasticity and uncertainty (demographic, environmental, parameter) | `LECTURE8` | project work | |
| 11 | Small-population paradigm (extinction vortex, MVP, PVA); declining-population paradigm (Caughley) | `LECTURE9`, `LECTURE11` | Lab 6: metapopulations in InsightMaker | |
| 12-13 | Metapopulations; sources and sinks; parameter estimation | `LECTURE13`, `LECTURE15` | Lab 7: mark-recapture (optional, ungraded in 2026) | Ch. 4 |
| 14 | Review and Midterm 2 | | peer review of project drafts | |
| 15 | Competition; predator-prey (Lotka-Volterra, phase planes) | `LECTURE16`, `LECTURE17` | student presentations | Ch. 5-6 |
| 16-17 | Presentations; wrap-up (`LECTURE18`); final exam; final papers | | | |

- **Pages listed under the Labs menu that are really lecture material:**
  `LECTURE12` (overview of PVA, a demonstration PVA in R), `LECTURE14`
  (worked case study: prairie dogs, plague and black-footed ferrets),
  `LECTURE10` (individual-based models). They support the project.
- **Final project** (`FINAL_PROJECTS`): a group PVA with five graded
  steps in order: proposal, initial PVA model (the Methods section),
  written paper (draft, then final), peer review, oral presentation.
  Proposal is due around Week 7, the model around Week 12, drafts in
  Week 14.
- **Extra credit** (`EXTRA_CREDIT`): a journal article response or
  attending a population ecology talk.
- **Each lecture page** usually ends with an in-class exercise, most
  often an InsightMaker model built live.
- **`PVA1_421`, `PVA2_421`, `PVA3_421`** are a PVA short course written
  for NRES 421 (grizzly and loggerhead examples). They share material
  with `LECTURE7`, `LECTURE8` and `LECTURE12`.
- **Tools by lab:** Excel (Labs 1, 3, 7), InsightMaker (Labs 1, 2, 3,
  4, 5, 6), R (Labs 1, 4, 5, 7), Program MARK via R (Lab 7).

# InsightMaker and AI (noted Dec. 5, 2026)

InsightMaker (https://insightmaker.com/) is the course's main modeling
tool; most final-project PVAs are built in it. It now documents its own
AI integration (https://insightmaker.com/docs/ai):

- An **MCP server** (`https://insightmaker.com/mcp`, OAuth sign-in) that
  lets an assistant such as Claude or ChatGPT list, read, create and
  edit the models in a user's account.
- A downloadable **Simulation Modeling skill** with the model format,
  equation reference, examples and a local simulation engine, so the
  assistant can build and test a model in a loop.
- Scripting routes (https://insightmaker.com/docs/scripting): the
  `simulation` npm package (builds and runs models in Node, loads
  exported InsightMaker models) and the R package `sdbuildR`
  (`insightmaker_to_sfm()` pulls a model by URL and simulates it in R).

**Tested Dec. 5, 2026 (local engine only, no connector yet):** the
skill was downloaded and read, and its engine run with Node. A logistic
model and a three-stage model written in the skill's ModelJSON format
both passed the checker on the first attempt and matched the analytic
logistic curve and a matrix projection to the printed precision. A
stock-flow model reproduces a discrete matrix model only with the Euler
solver (`RK1`) and a time step of 1; that choice is easy to get wrong.
The connector (creating models in an InsightMaker account) is untested;
it needs the instructor to add it as a custom connector and sign in.
The skill is not installed; the copy used was in a temporary folder.

The working assumption for course design: a student with a free account and
a chat assistant can get a complete, running InsightMaker model from a
one-sentence prompt. The instructor wants the course made "AI aware",
and is open to changing labs, in-class activities and the final project
(stated Dec. 5, 2026). Never type the instructor's password anywhere;
sign-ins are done by the instructor.

# Designing for 45 students

These follow from the class size and the TA; treat them as defaults
until the instructor says otherwise.

- **Grading load comes first.** Before proposing an activity, say how it
  is graded, by whom, and roughly how long 45 submissions take. Prefer
  responses that can be graded fast and consistently: numeric answers,
  a named figure, one or two sentences, multiple choice, Top Hat or
  WebCampus auto-graded questions.
- **Every graded item gets a rubric the TA can apply without the
  instructor in the room:** point values, the expected answer,
  acceptable alternatives, and the common wrong answers with the partial
  credit each earns. Rubrics and keys go in Box.
- **Limit open-ended writing** to where it earns its grading time (the
  final project, a few exam questions). Group submissions are a
  legitimate way to cut grading volume.
- **In-class activities must run without the instructor at every
  table:** clear written instructions, work in pairs or small groups,
  and a whole-class check (Top Hat, show of hands, one group reporting)
  in place of individual check-ins.
- **Logistics count:** printing 45 copies, a room of 45 laptops, shared
  InsightMaker models, group formation and lab time for 45 all need a
  plan. Flag anything that assumes a small seminar.
- **Graduate students (NRES 670)** need an added component; note what it
  is whenever an assignment is designed.
- **Accommodations:** exams need versions for students with Disability
  Resource Center accommodations (see `Exams\DRC` in Box).

# Level and tone

**Pacing (instructor, Dec. 18, 2026).** The amount of content covered
in each class meeting has been honed over ten years of teaching this
course. The redesign changes what is taught, not how much: keep the
pace about the same. When adding something to a lecture or lab (math,
a new example, an exercise), say what it replaces or what is trimmed
to make room, and use the legacy pages in `archive/` and the 2026
schedule as the gauge of how much fits in one 50-minute lecture or
one lab period.

**Math in the course (instructor, Dec. 18, 2026).** In past years the
course leaned on qualitative intuition, pictures and simulation to get
around weak math. For 2027 the rigorous math is taught alongside the
intuition. This is a population ecology class, not a math class, but
population ecology is a mathematical field and the course does not
hide that.

- **Skills students perform, on labs and on exams:** working with
  exponents and logarithms by hand with a calculator (growth by a
  percentage, roots, solving for time, log scales, converting between
  Lambda and r), and rates of change as slopes. The instructor:
  "log and exponent manipulation is a skill that they should have,
  and is fundamental to the field." Exams include some basic math
  worked out by hand.
- **Ideas students follow and explain:** the derivative as an
  instantaneous rate of change, integration as its reverse, and the
  solution of dN/dt = rN as a guided derivation. Claude's proposal,
  not yet confirmed by the instructor: students are not asked to
  integrate cold on an exam.
- **Midway through the course,** with matrix population models:
  matrix operations, matrices as transformations, and geometric
  intuition for eigenvalues and eigenvectors.
- **Every piece of math arrives because a population question needs
  it.** No math section without a species and a question attached.
- **Paper sheets carry a box of the rules students may use** (laptops
  are closed), and `math_review.Rmd` ("The math we use in this
  course", in the navbar as "Math review") is the standing reference:
  exponents, logs, rates of change, the derivative, the derivation of
  exponential growth, practice problems with answers. Add to it as new
  math comes up (the matrices section is a placeholder).

- Upper-division undergraduate. Lead with the ecological question and
  the intuition; bring in notation after students can say the idea in
  words. Keep every equation tied to a species and a management problem.
- More scaffolding than in the graduate courses: worked examples before
  independent problems, and steps spelled out for anything involving R.
  Students should still have to think; don't hand over the answer in the
  prompt.
- R is a tool here, not the subject. Give students working code to run
  and modify more often than a blank script. InsightMaker and
  spreadsheets carry much of the modeling.
- Use real wildlife and conservation examples (the course already uses
  loggerhead turtles, grizzlies, prairie dogs and ferrets, passenger
  pigeons, mule deer).

# Writing style

Applies to all student-facing prose. Students know AI helped make the
materials, but writing that signals it makes them take the work less
seriously. These rules come from NRES 746 and are assumed to hold here.

- **No em-dashes in text you write**, and no `--` in knitted `.Rmd`
  files. Use a comma, period, or parentheses. Dashes the instructor
  wrote stay; don't flag or "fix" them. The existing pages are in the
  instructor's own voice (first person, informal, exclamation points);
  keep it when editing.
- **Avoid AI tics:** "it's not just X, it's Y"; rule-of-three lists;
  throat-clearing ("It's worth noting that", "Furthermore"); hedging
  ("arguably", "in many ways"); intensifiers ("exactly", "precisely",
  "genuinely") unless they do real work.
- **Plain headers** that say what the section is. Label in-class prompts
  "Question:" or "Discussion:".
- **Concise:** if a shorter phrasing says the same thing, use it.
- **Public pages:** no answers to graded questions, and no day-specific
  references that go stale next year.
- **Define jargon on first use.** Many students meet these terms here
  for the first time.

More AI tics to avoid (instructor, Dec. 13, 2026; same list in the
NRES 746 and NRES 701A CLAUDE.md files):

- **Stop when the content stops.** No closing line that restates the
  paragraph or sounds like a motto.
- **People are the subject, not concepts.** "We add a stock", not "the
  model tells us" or "feedback drives".
- **Don't announce what's coming:** no "This tells you two things:",
  "The answer is to...", "Here's the key:". Give the content.
- **No pointer sentences.** These are short sentences that only promise
  an explanation is coming: "The dot colors show why." "Here's the
  catch." "The figure tells the story." "That's where density dependence comes in."
  Delete the sentence and start with the explanation itself. If a
  figure or widget carries the point, tell the reader what to look at
  and what they will see: "The curve flattens near 500: births and deaths balance there." Two checks: the sentence can be deleted
  with nothing lost, or it ends on a bare "why", "how" or "what
  happens".
- **Links to other topics are where the AI sound piles up.** Say
  concretely what the link is, once, or leave it out. Avoid connective
  metaphors: bridge, lens, toolkit, map, language, "builds on".
- **Bold sparingly:** a term where it's defined, not a lead-in phrase
  on every bullet.
- **Read it aloud.** If the instructor wouldn't say it that way in
  class, rewrite it. Plain compound sentences are fine; strings of
  short punchy sentences aren't.

# R style

- Base R by default; `ggplot2` and `dplyr`/`tidyr` where clearly simpler.
- Student-facing code is short, commented at each major step, and runs
  as pasted. `set.seed()` before any randomness.
- Modern idiom in anything new or cleaned up: `<-`, `TRUE`/`FALSE`,
  snake_case, no names that shadow base R.

# Exams

Each exam gets its own thread. Everything lives in Box under `Exams`
(past exams back to 2017, keys, gradebooks, and `Final.Rmd` /
`Final_2026.Rmd` as R Markdown sources). Nothing about an exam goes in
the repo, including in this file's status section beyond "Midterm 1
drafted" level of detail.

- **Format so far:** multiple choice, short answer, and a few essay
  questions requiring synthesis. Cumulative.
- **From 2027, exams include some basic math worked by hand**
  (instructor, Dec. 18, 2026), mainly exponents and logarithms; see
  "Math in the course".
- **Start from the past exams** and from what was taught this year (the
  as-taught notes in "Development status"), not from the planned
  schedule. Don't reuse a recent question unchanged; students pass old
  exams around.
- **Build the key and the point-by-point rubric with the exam,** written
  so the TA can grade short answers consistently. Verify every numeric
  answer with executed R code.
- **Check length** against the period (50 minutes for a midterm, two
  hours for the final) for an undergraduate working at a normal pace.
- **After an exam:** item-level results (which questions most students
  missed) feed the next review session and the next year's teaching.
  Record the lessons here without student names or scores.

# Student work and grades

- Student work, names and grades are confidential (FERPA). Read them
  only for the task asked, keep them in Box, and never copy them into
  the repo, this file, memory notes, or any outside service.
- When helping review or grade: apply the rubric as written, show the
  reasoning for each score, and flag borderline cases for the instructor
  or TA. The instructor and TA assign grades; Claude drafts.
- Feedback to students should be specific, brief and usable, in the
  instructor's voice.

# Before considering a task done

**Development phase (instructor, Dec. 5, 2026):** until shortly before
classes start (Jan. 20, 2027), planning and development come first.
Temporarily broken pages or links on the site are acceptable, and
checking that everything works at every step is not a good use of time.
Do the checks below for the thing being built when it is cheap, skip
site-wide verification, and keep a running list of known breakage in
"Development status" for a full pass in early to mid January. The full
checklist applies again once the semester is under way.

- **Render** every new or changed `.Rmd` and look at the output.
- **Look at figures** before settling on parameter values.
- **Verify numerically** any quantitative claim, worked example or exam
  answer, with code that was run.
- **Flag ugly numbers** where students compute by hand; change the
  example instead.
- **Test student instructions as a student would:** click through the
  InsightMaker steps, open the spreadsheet, run the R code from a clean
  session, follow every link.
- **Check nothing private is staged** before any commit.

# Course redesign: computers and AI (instructor, Dec. 5, 2026)

In earlier years students kept laptops open all class. That changes for
2027, because AI can now stand in for the thinking.

- **Lectures and lab periods are computer-free where feasible.**
  In-class exercises are on paper, laptops closed, unless the activity
  says otherwise. When laptops are closed, phones are put away too:
  pen, paper and calculator only.
- **Calculators:** each lab group needs one for basic calculations
  (the instructor has some and may buy more). Students are asked to
  bring their own. Design in-class numbers for a scientific calculator,
  not a spreadsheet.
- **Most labs have two acts.** Act 1 is done during the lab period
  (paper, closed laptops) and handed in by the group. Laptops open only
  after a group has handed in Act 1; the group then starts Act 2
  together in lab, and some groups may finish both. Act 2 allows AI and
  is due the following week (probably at the start of the next lab).
- **Every question is labeled AI discouraged or AI encouraged.** Core
  skills (setting up a model, calculating, interpreting) are done
  without AI; peripheral skills (making figures and the like) are fine
  to do with AI.
- Labs will likely be redone on this pattern: more labs turned in,
  fewer two-week labs. Not final.
- **Act 1 format (instructor, Dec. 13, 2026):** every student has
  their own sheet and hands in their own. It opens with a section
  done alone and in silence (about 10 minutes; the instructor calls
  time, and the instructor and TA walk the room). The first group
  step is always to go over the answers to the solo questions
  together; students may correct their solo answers. Then the group
  finishes the rest. One score per student for the whole sheet, on
  correctness; no separate attempt score and no initialing of sheets.
  This replaces the earlier "handed in by the group" wording here and
  on the syllabus (syllabus not yet edited).
- **Old Lab 1 becomes two labs (instructor, Dec. 13, 2026),** each
  with an in-class part and a part due the following week, so the
  lab count goes from six to seven (syllabus not yet edited).
- **TA time (instructor, Dec. 13, 2026):** 20 hours a week. The TA
  attends lectures and labs, meets the instructor for 30 to 60
  minutes a week and holds one office hour; the rest (about 13
  hours) goes to grading and WebCampus prep.
- **Top Hat is likely being dropped for 2027** (instructor, Dec. 5; not
  final). Replacement under discussion: a printed weekly handout of
  in-class questions, turned in at the start of Friday lab and checked
  for completion by the TA; multiple-choice answers are numbered so
  students can vote by holding up fingers.
- The text of the Spring 2026 Top Hat pages (14 topic pages, Labs 1-3,
  the NRES 421 PVA page; instructor wording and questions, no student
  responses, no answer keys) is saved in Box under `Top Hat/2026_pages`
  for reuse. Also saved (Dec. 5): 17 older per-lecture questions that
  are not on the topic pages (`Top Hat/older_question_bank.txt`), and
  the text of the three online exams from the remote-teaching years
  (`Exams/TopHat_online_exams`). Not captured: the practice exams and
  one IBM question, which Top Hat would not open by link. The handouts
  can take over the role of the topic pages: a student who misses class
  can still follow along and hand one in (instructor, Dec. 5). The
  topic pages hold about 41 questions in all
  (16 multiple choice, 13 numeric, 9 discussion, 2 matching, 1
  click-on-image); roughly a third need a model open on a laptop.
- The schedule will be revised continuously until classes start; the
  current `CourseSchedule.csv` is the 2026 order on 2027 dates.

# Final project redesign (instructor, Dec. 8, 2026; in discussion)

The instructor likes the group PVA project but does not want to read
and comment on AI-generated text. Direction so far, none of it final:

- **Enrollment for 2027 looks closer to 35** than 45. Groups of 3
  (the instructor's preferred size), so about 12 groups.
- **A "recovery team" meeting replaces conference-style talks:**
  constructive debate, not adversarial. Classmates sit as the panel.
- **Dueling models:** about 6 species, at most two groups per species;
  the two groups build independently and compare recommendations.
- **Groups are likely assigned by the instructor** from students'
  ranked species preferences. Two routes under discussion: an anonymous
  form, or a lab period of short elevator pitches (species, concern,
  why a PVA helps) followed by each student ranking a top 5.
- **Game species** are an open question: some students want to model
  hunted or fished species, and the meeting format has to fit them.
- **Agreed by the instructor (Dec. 8):** pitch day builds the species
  menu (60 to 90 seconds each, one data source named), students rank a
  top 5, the instructor checks feasibility, announces six species and
  assigns groups. Game species are allowed; the event is a "management
  team meeting" with two flavors, a recovery team (listed species) and
  a commission meeting (harvest strategy against a population
  objective). The two groups on a species face the same decision and
  build independently.
- **Graduate students (one enrolled so far):** as in past years, an
  individual PVA on their study species or one of their choosing,
  acting as a group of one, with a full manuscript, a one-on-one model
  defense and a solo briefing. Comparing two versions of their own
  model and an R sensitivity analysis are suggested, not required. The
  added requirement is a role in the undergraduates' dueling-model
  meeting, such as chairing a panel (exact role not yet chosen).
- **Lab groups rotate weekly** (assigned), so students get to know one
  another; wanted regardless of how project groups form.
- **Draft timeline (Claude, Dec. 8; not yet reviewed by the
  instructor, `CourseSchedule.csv` not yet changed):** Fri. Feb. 19
  pitch day and ranking (instructor, Dec. 10: an online form the TA
  builds during lab from the species pitched, filled out before
  students leave; not a paper ballot); Mon. Feb. 22 species and groups
  announced; Fri. Mar. 5 group contract, one-page proposal form and
  10-minute group meetings; Fri. Mar. 19 parameter table with sources;
  Mon. Apr. 5 working model and short written methods; Fri. Apr. 9
  model defense; Fri. Apr. 16 replication check (takes the slot of the
  optional Lab 7); Fri. Apr. 23 draft memo and figures, rival groups
  compare models; Fri. Apr. 30 and Mon. May 3 management team meeting;
  Wed. May 12 final memo (grad manuscript). Suggested split of the 30%:
  pitch 2, proposal and contract 3, parameter table 3, model defense 6,
  replication check 3, rival comparison 2, meeting 7, final memo 4.
- **Changed (instructor, Dec. 10): the Mar. 19 parameter table is
  replaced by a handwritten "model plan"** filled out in lab, laptops
  closed, on a worksheet with one box per modeling decision (stages,
  survival, birth rates, initial abundance, density dependence,
  stochasticity, catastrophes, how each management alternative changes
  the model). Students bring sources on paper; the TA checks for
  completion. Reason: some decisions don't fit a spreadsheet, and the
  instructor does not want to read AI-generated text. The parameter
  table moves into the Apr. 5 written methods ("use tables wherever
  they help"). The model plan keeps the 3 points for now (Claude's
  default, not confirmed).
- **Replication check in two acts (instructor, Dec. 10):** Act 1 on
  paper, laptops closed, about 25 minutes: the group lists every place
  in the other group's methods where they would have to guess, and
  hands the list in. Act 2, laptops open, AI encouraged: rebuild the
  model, with AI if they like, asking it to list its unstated
  assumptions. Only one person per group needs AI access and a no-AI
  rebuild earns the same grade, so nothing assumes every student has
  an account (free tiers have caps; the InsightMaker connector is not
  assumed).
- **Graduate projects (instructor, Dec. 10):** a graduate student may
  center the project on a statistical analysis (for example, survival
  from capture-recapture data), but it must still include a population
  model, even a simple one, to test what the estimates imply. The 670
  section of `FINAL_PROJECTS.Rmd` says so. Claude's additions there,
  not confirmed: grad species stay off the pitch-day menu; data in
  hand by the proposal date; grads join the replication check as a
  group of one (population model only); with no counterpart group,
  they go over figures with the instructor on Apr. 23.
- **Project page links (Dec. 10):** the old list of about 40 data
  portals (many dead, most unrelated to PVA) was replaced by about 20
  links grouped by what a PVA needs (papers, status, vital rates,
  trends, game species, data archives). Each was requested on Dec. 10;
  IUCN, NOAA and eBird block scripted requests, so those three were not
  machine-checked. Recheck all of them in the January pass.
- **The instructor tentatively adopted this timeline on Dec. 8**
  ("let's tentatively plan on this schedule"); the lectures have not
  been revised yet, so content and dates can still move.
- **Heavy spots to resolve as the schedule is revised:** Apr. 19-23
  (Midterm 2 on Apr. 21, draft memo and rival comparison on Apr. 23);
  Apr. 5-9 (model and methods due, model defense, metapopulation
  lectures); any week where a lab's Act 2 is due alongside a project
  milestone. Fixes under consideration for April: ask only for figures
  and a one-sentence recommendation on Apr. 23 (no draft memo), or
  move the midterm.
- **Decided (instructor, Dec. 8): no draft memo.** On Apr. 23 groups
  bring figures and a one-sentence recommendation for the rival
  comparison; the two-page memo is written once, after the meeting.
- **Lecture rebalancing (instructor, Dec. 8):** introduce competition
  and predation earlier, possibly before metapopulations. Pay for it by
  trimming: Allee effects no longer get a whole lecture; less time on
  life tables; the small- and declining-population paradigm lectures
  are condensed (they belong more in conservation biology) but still
  covered briefly.
- **Lecture sequence accepted (instructor, Dec. 8: "I like the
  sequence, let's go with it")** and written into
  `CourseSchedule.csv`; `schedule.html` re-rendered. Three midterms
  (Feb. 17, Mar. 17, Apr. 19), no separate review days. Order: growth,
  density dependence and Allee; age structure and matrix models;
  stochasticity; policy lecture and PVA (all before spring break);
  then competition, predation, metapopulations, source-sink, parameter
  estimation. Metapopulations after the model deadline is fine: most
  groups build single-population models (instructor). Still loose:
  Lab 6 (metapopulations) sits on Apr. 2, before its lectures, and
  there is no species-interactions lab; the syllabus still describes
  two midterms and the old project; `FINAL_PROJECTS.Rmd` is the old
  version; the course map table above is the 2026 order.
- **Hard constraint (instructor, Dec. 8):** everything a PVA needs, at
  least the key concepts including probability and stochastic models,
  is taught in time for groups to build their models.
- **"Population models for policy decisions" (instructor's idea, Dec.
  8):** one lecture replacing the small- and declining-population
  paradigm lectures. It ends by defining PVA as the general tool that
  brings population ecology to bear on species-level policy decisions.
  Case study: the instructor's gopher tortoise work, recent and
  earlier, including minimum viable population estimates. Claude has
  not seen these papers; ask for them (Box `Readings`) before drafting.
- **Exam structure:** decided Dec. 10; see "Assessment" under Project
  context.
- Other ideas on the table (Claude's suggestions, liked but not
  adopted): one-page proposal form, a live model defense with
  "predict, then run" questions, a replication check of the written
  methods, a two-page decision memo in place of the manuscript, a
  final exam question on the student's own project.
- Source material: the instructor's May 2026 teaching workshop folder,
  `E:\Dropbox\My teaching\WSID` (`KTS final submission.docx` is a
  redrafted assignment sheet; `WSID_notes.docx` has notes on graded
  discussions, peer review and group contracts).

# Open questions for the instructor

Assumptions above that have not been confirmed:

- Whether the grading weights and seven-lab structure carry over (tied
  to the redesign above); TA name and office hours; Top Hat.
- Which NRES 746 practices carry over: weekly web page plus instructor
  guide, warm-up problems, pen-and-paper-first activities, AI-use
  labels on coding questions, "as taught" notes after each lecture.
- The course's AI policy for students, and how labs should state it.
- Whether lab keys are ever posted to students, and where.
- (Resolved Dec. 5, 2026) `GroupAssignments.csv`, a 2019 roster of
  student names and project groups, was tracked here by mistake. It was
  moved to Box (`Final Projects\2019\GroupAssignments_2019.csv`) and
  deleted from the current version; the instructor chose not to scrub
  git history. Rosters and group lists always go in Box.

# Development status (update at the end of each thread)

Snapshot: Sun., Dec. 13, 2026.

- **Site-wide changes from the planning thread (Dec. 10 to 13, all
  committed and pushed to `redesign-2027`, through `9a8a3bf`):**
  syllabus grading scheme and PDF with the "Schedule and syllabus"
  menu; no required textbook (Gotelli as reference, Stevens online
  book optional); widget helper and the first widget (Lambda slider,
  stair steps) on `exponential_growth`, with a paragraph saying the
  discrete and continuous models are both simplifications; license
  file, page footer and syllabus section. Details are under "Project
  context" and "The website". The instructor has not yet read the
  new syllabus wording. To-do notes asking for the same license were
  left in the NRES 746 and NRES 701A `CLAUDE.md` files at the
  instructor's request (uncommitted there).
- **Open from that thread:** drop the final and the lowest midterm,
  or keep the optional final (instructor undecided); credits for
  third-party images.

- **Links page rebuilt (Dec. 18; not yet read by the instructor):** `Links.Rmd` now has sections for this site's own
  reference pages, campus help, population ecology, InsightMaker, math
  refreshers, R, and going further. It leaves out InsightMaker's AI
  page on purpose (instructor, Dec. 18: students should build models
  from scratch, at least at first). All 47 external links loaded on
  Dec. 18; recheck them in the January pass. The online MARK book
  (phidot.org) did not respond, so the page links to Gary White's
  Program MARK site. When pages it links to are rebuilt or renamed
  (`LECTURE10`, `LECTURE12`, `LECTURE14`, `PVA2_421`, `PVA3_421`),
  update it.
- **Week 1 pacing review (Dec. 18):** the kick-off lecture was
  compared with the 2026 first day (`INTRO` plus `LECTURE1` in one
  50-minute meeting: two response points and a live moose build). The
  draft ran about 53 minutes with no slack, so it was trimmed with
  the instructor's approval: the handout lost "the year the flock
  reaches 100", the written answer under the graph and the written
  "was it useful?" (both now asked aloud), leaving 10 items; variables
  and links moved to `exponential_growth` (lecture 1 uses only a
  stock and two flows); the lynx-hare model is described, not run;
  the table of models is shown, not walked through. Estimate after
  trimming: about 43 minutes. Lab 1's paper sheet is estimated at
  about 105 minutes with the mini-lecture, which fits the period if
  part 2 is small (aim for 30 to 45 minutes of computer work per lab,
  since the paper part now takes the time that used to go to computer
  work with help in the room).
- **Week 1 instructor guide rebuilt (Dec. 19):** Box
  `Weekly/Week01/Week01_instructor_guide` now matches the crane
  lecture (the instructor's edits to `why_models` included: the table
  of models at the end is gone, the modeling loop schematic is in)
  and the paper Lab 1, with a 20-minute mini-lecture plan (Claude's
  draft, not yet reviewed by the instructor).
- **Lab 1 part 2 drafted (Dec. 19; not yet read by the instructor):**
  `lab_growth_math.Rmd` is the public Lab 1 page. Exercise 1: ln of
  all 77 crane counts in a spreadsheet, a fitted line, growth rate
  from the slope. Exercise 2: the straight-line model in InsightMaker,
  then the same model with feedback, then a "what if" on the growth
  rate. One 670 question. Key in Box (`Lab1/2027/Lab1_Part2_KEY`),
  10 points. The page does not state any part 1 or handout answer.
  The InsightMaker steps were checked against its current help pages
  and settings panel, not by building the model signed in. The
  WebCampus quiz is not set up.
- **Labs renumbered on the site (Dec. 19):** Lab 1 is
  `lab_growth_math`, Lab 2 is `lab_exponential_growth` (wild horses),
  in the menu and the schedule. The old `LAB1` page stays in the menu
  without a number until its R material moves into a later lab.
- **Week 2 pacing, for the week 2 thread (instructor asked for these
  notes on Dec. 18; nothing has been decided or trimmed):**
  - `exponential_growth.Rmd` is about 2,850 words for two 50-minute
    lectures (Jan. 25 and 27). The 2026 page for the same two
    lectures, `archive/LECTURE2.Rmd`, was about 1,050 words. The new
    page is larger mainly because it took in the notation and the
    discrete and continuous growth sections that were taught at the
    start of lab in 2026 (old `LAB1`, "Nomenclature for Population
    Ecology").
  - It currently holds: central questions, what a population is, the
    math quotes, puffball and feedback, notation (Eq. 1 to 8),
    discrete growth with the bighorn worked example and the Lambda
    widget, continuous growth, doubling time, discrete versus
    continuous, three in-class exercises, an InsightMaker build, and
    about ten Question or Discussion prompts. The 2026 pace was two or
    three response points per lecture.
  - Added since the page was written, and not yet in it: the guided
    derivation of N0 e^(rt) from dN/dt = rN (now on `math_review`),
    which the Dec. 18 plan puts in week 2.
  - What Lab 1 now covers before these lectures, which can come out
    or shrink: growth by a percentage, Lambda from two counts,
    doubling time by logs, the log-scale straight line with slope
    ln(Lambda). The page can assume these and refer to the cranes.
  - What can move to Lab 2 (the wild horse lab): the InsightMaker
    build, the stock-and-flow question, and some of the discrete
    versus continuous practice. The derivation could be Lab 2's
    guided fill-in page in place of lecture time.
  - Candidates to cut or shorten, for the instructor to choose from
    (Claude's list): the "central questions" lists and the math
    quotes (say, don't show); the puffball and the human population
    exercises (keep one); the conversion table.
  - Do the same check as week 1 before writing the week 2 handout:
    count response points and hand calculations per lecture against
    2026, write a minute-by-minute estimate, and say what each
    addition replaces. Lab 2 needs the same check: its paper sheet
    was written before the pacing rule and before doubling time and
    the derivation were added to its plan.
  - Lab 3 (Feb. 5) is also flagged: R arrives in the same lab as
    density dependence, which was a full lab in 2026.
- **First three labs re-planned (instructor, Dec. 18):** Lab 1
  (Jan. 22) is a math lab on paper, "the math we need"; Lab 2
  (Jan. 29) is exponential growth (the wild horse lab built on
  Dec. 13, to gain doubling time, continuous growth and the guided
  derivation of N0 e^(rt)); R waits until Lab 3 (Feb. 5), probably
  simulating growth with a limit.
  - Built Dec. 18, not yet read by the instructor:
    Box `Lab1/2027/Lab1_Part1` (sheet and key, 10 points). It has a
    rules box, three solo questions that double as a diagnostic (the
    TA tallies misses), then the crane counts: growth by a
    percentage, Lambda from two counts (1.0344), doubling time (20.5
    years), year the flock reaches 1,000 (2048), rates of change over
    20-year periods, and a hand-drawn plot of ln(cranes) whose slope
    equals ln(Lambda). Repo: `math_review.Rmd` and a "Math review"
    navbar item (`_site.yml`; other pages' HTML patched in place).
  - The wild horse sheet and keys moved to Box `Lab2/2027/` as
    `Lab2_Part1`, `Lab2_Part1_KEY`, `Lab2_Part2_KEY`, retitled Lab 2
    and re-knit; their content is unchanged.
  - Not done: which of
    the later labs merge or shift now that R and density dependence
    both want Lab 3.
- **Kick-off lecture redesigned (instructor, Dec. 13, after the first
  build):** the course opens with the role of models, not with
  systems thinking. `systems_thinking` was renamed `why_models`
  ("Why model populations?"). Arc: a management question and a gut
  guess; nature is complicated (short; lynx-hare kept, Lorenz and the
  emergent-property question cut); a model is a simplification on
  purpose; one model written four ways (words, stock-flow diagram,
  equation, simulation), with a plain case for both math and
  simulation; a straight-line model fitted to early whooping crane
  counts and compared with the later data; "all models are wrong"
  with two kinds of usefulness (understanding, and parameters as
  dials for management); the course as a chain of models, each fixing
  what the last left out. The instructor liked the idea of opening
  later units with "what does our current model get wrong?" (Claude's
  suggestion, not yet a rule). No InsightMaker build in lecture 1.
  - Data: winter counts of the Aransas-Wood Buffalo whooping crane
    flock, 1938 to 2014, in `data/whooping_cranes.csv` (typed from the
    International Crane Foundation's "Historic whooping crane numbers",
    which credits the Recovery Team; year = start of winter). The
    model uses 1940 and 1960 (26 to 36, so 0.5 cranes a year) and
    predicts 61 for 2010 against a count of 278; other fitting windows
    miss about as badly. The same series can serve week 2 (about 3.4%
    a year, 1940 to 2010).
  - Tried first and dropped the same day (instructor agreed): the
    Yellowstone grizzly series (`grizzly` in the R package `popbio`,
    1959 to 1997). Over the recovery years a straight line fits about
    as well as a curve and the result depends on the starting year.
    Keep it for the stochasticity and PVA weeks.
  - The week 1 handout, key and guide in Box were rewritten to match.
- **Week 1 built (Dec. 13; committed as `37dd25e`; later the same day
  the lecture page was redesigned, see above):**
  - Repo: `systems_thinking.Rmd` (since renamed `why_models.Rmd`; at
    first: course intro, stocks and flows,
    emergent properties, paper moose exercise), `exponential_growth.Rmd`
    (week 2's topic, drafted now because Lab 1 opens with a
    mini-lecture from its notation and discrete-growth sections; its
    in-class exercises still need a week 2 handout),
    `lab_exponential_growth.Rmd` (Lab 1: a wild horse herd, discrete
    growth; part 2 is a spreadsheet, an InsightMaker model with a
    fixed-removal exercise, an AI check and a 670 question). `INTRO`,
    `LECTURE1` and `LECTURE2` are in `archive/`. Navbar, schedule and
    syllabus updated (seven labs; part 1 is individual sheets);
    `index.html`, `schedule.html` and the syllabus PDF rebuilt; other
    pages' navbars patched in place.
  - Box: `Weekly/Week01/` (handout, key, instructor guide) and
    `Lab1/2027/` (part 1 sheet, part 1 key, part 2 key), each as
    `.Rmd` and `.pdf`.
  - Lab numbering: the old Lab 1 is split. Lab 2 (Jan. 29: R,
    continuous versus discrete growth, doubling time, time to
    extinction) is not built; the navbar and schedule point it at the
    old `LAB1.html` for now, and `LAB1` gets archived when Lab 2 is
    built. The navbar and schedule call the old `LAB2` to `LAB6` pages
    Labs 3 to 7, but those pages' own titles still carry the old
    numbers. `LAB7` (mark-recapture) is listed as optional.
  - Claude's choices to confirm: Lab 1 is 20 points (10 per part);
    the weekly handout is scored 0 to 2 for completion; wild horses as
    the Lab 1 species (BLM figures checked Dec. 13: growth up to 20% a
    year, doubling about every four years, Nevada 42,572 animals on
    March 1, 2026 against a maximum AML of 12,811); (the moose exercise first used in
    week 1 was replaced by the whooping crane data).
  - Not checked: the InsightMaker steps on the new pages (building a
    model needs a sign-in; the old screenshots `IM1` to `IM3` were
    dropped). The WebCampus quiz for Lab 1 part 2 is not set up.
  - Week 2 thread: week 2 handout and guide for `exponential_growth`,
    and Lab 2 (`lab_growth_in_R` or similar) from the R half of `LAB1`.

Earlier snapshot: Tue., Dec. 8, 2026.

- **Branches:** `gh-pages` is the live site and was last pushed at the
  Dec. 5 reorganization (`9b4752e`). From Dec. 8, redesign work is
  committed on **`redesign-2027`** so the live site stays as it is
  until the redesign hangs together; merge into `gh-pages` (fast
  forward) when the instructor says to publish.
- **Where the redesign stands (Dec. 8):** see "Course redesign:
  computers and AI" and "Final project redesign". Decided so far: the
  2027 lecture sequence with three midterms (in `CourseSchedule.csv`),
  the PVA project as pitch day, assigned groups of 3, dueling models
  and a management team meeting, a two-page memo in place of the
  manuscript, and the project timeline. Enrollment looks like about 35.
- **`FINAL_PROJECTS.Rmd` rewritten (Dec. 10, first draft, not yet
  reviewed in part by the instructor, committed Dec. 10):** ten steps on the Dec. 8
  timeline and point split, labeled AI discouraged or encouraged where
  AI could be used (face-to-face steps carry no label),
  plus a graduate section; the old manuscript, peer-review and
  presentation sections are gone. Details that are Claude's proposals, to confirm: no slides and a
  pitch card on pitch day; the instructor sets one decision question
  per species; "counterpart group" as the name for the other group (chosen by the instructor, Dec. 10, over "partner group"); the
  replication check uses a group on a different species (counterpart
  groups stay independent until Apr. 23) and is graded on the
  reviewer's report; model and methods graded with the model defense;
  meeting sessions of about 25 minutes (two 5-minute, three-slide
  briefings, discussion, panel sheets counted toward the meeting
  grade); memo of two pages plus figures and tables; an individual
  confidential group evaluation. The page no longer links to
  `docs/WrittenProject_rubric.docx` or
  `docs/presentationProject_rubric.docx`. Still to make: rubrics (Box),
  and the paper forms (pitch card, contract, proposal form,
  replication report, comparison sheet, panel sheet).
- **Syllabus brought in line with the redesign (Dec. 10):** grading
  table, exams, weekly handouts (Top Hat text removed), project and
  graduate-credit paragraphs, make-up policy; `index.html` re-rendered
  and the PDF rebuilt. The instructor has not yet read the new wording.
- **TA responsibilities document (Dec. 10):** a 2027 revision was
  drafted in Box (`NRES 470 TA responsibilities 2027.docx`); the 2026
  version is in Box `Archive`. Not yet reviewed by the instructor. It
  has five bracketed "[confirm]" items: TA hours, lecture recording,
  who makes the weekly lab group lists, the late penalties, and
  whether student lab keys are still posted.
- **Next steps, in rough order:** plan the weekly units and handouts; redesign the labs in
  two acts and re-sequence them (Lab 6 placement, a possible
  species-interactions lab); write the combined "Population models for
  policy decisions" lecture once the instructor supplies the gopher
  tortoise papers; update the course map table above to the 2027
  order.
- **Done on `reorg-2027` (Dec. 5):** supporting files moved into
  `figures/`, `pdf/`, `data/`, `code/`, `docs/`, `archive/` (see
  "Repository layout"); caches and RStudio state untracked and ignored;
  about 30 spelling errors and doubled words fixed in sources and HTML;
  five links that were already broken repaired (`Crowder1994.pdf`,
  `MVP1.PNG`, `TED1.jpg` case mismatches; two `insightmaker.com` links
  missing `https://`); `index.Rmd` rewritten in the section order of
  UNR's Fall 2026 syllabus template, with the template's current policy
  statements, and re-rendered. Link check over all rendered pages:
  clean. Three pages spot-checked in the browser.
- **Not done / to decide:**
  - Syllabus and schedule rolled to Spring 2027 (Dec. 5): title, FA 337,
    lab time, TA "TBD", Top Hat join code removed; `CourseSchedule.csv`
    is the 2026 topic order shifted to 2027 dates (final exam Mon., May 10, 10:15am to 12:15pm, from UNR's generic finals schedule; the 2026 file disagreed with itself on the PVA
    model due date, now Apr. 5 in both places). Lab count, grading
    weights and Top Hat text on the syllabus are still as in 2026,
    pending the redesign. `index.html` and `schedule.html` re-rendered.
  - The syllabus (Dec. 5) now has a course-specific "Use of generative
    AI" section, a "Laptops and phones in class" paragraph, the two-part
    lab description and a calculator under materials, drafted from the
    redesign rules above. The instructor has not yet reviewed the
    wording. Two points in it are Claude's assumptions: exams are
    closed-book on paper with a calculator, and the calculator should
    be a scientific one.
  - Student-visible code reads `data/<file>.csv`, which fails for a
    student who pastes it. **Decided (instructor, Dec. 5):** displayed
    code reads data from the site URL
    (`https://kevintshoemaker.github.io/NRES-470/data/<file>`) so it
    runs as pasted. Not yet done: the URLs exist only once `reorg-2027`
    is published, so make and test the change then (Lecture 6, Lecture
    7, Labs 3, 4 and 7).
  - Moved from the repo to Box (Dec. 5): five unlinked worked
    spreadsheets (to `Lab1`, `Lab3`, `Lab4`, `Lab7`), the Gotelli
    chapters (`Readings\Gotelli`) and `offerletter.R` (`Misc`).
    `data/Loggerhead2024_worked.xlsx` stays; Lecture 7 links to it on
    purpose. All of these remain in git history, as does the 2019
    roster. The instructor may want history scrubbed later, depending
    on the work involved; not decided.
  - PDF links to papers removed from pages and the schedule (Dec. 5);
    `schedule.html` re-rendered, six other pages' HTML patched in place.
    Knitr cache folders (`*_cache/`) deleted from disk; they rebuild on
    render.
    The intro page's link to an old syllabus PDF was removed and the two old
    syllabus exports moved to Box `Misc`.
  - Old URLs of moved files will stop working once this branch is
    published. The instructor is not concerned (Dec. 5): WebCampus is
    used for submissions, announcements, discussions and grades, not
    for content, which lives on the website, Top Hat and InsightMaker.
  - `PVA1_421.Rmd` links to `REKN.html`, which does not exist.
    `LAB7.Rmd` has a hard-coded `setwd("E:\\GIT\\NRES-470")`.
  - The pages were checked by spell-checker, heading outline and link
    checker, not read line by line; content errors (wrong numbers,
    outdated claims) have not been looked for.
- InsightMaker connector: not yet added by the instructor (see
  "InsightMaker and AI").
