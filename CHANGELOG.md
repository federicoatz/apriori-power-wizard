# Changelog

All notable changes to the **A Priori Power Analysis Wizard** are documented here.
Format loosely follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/);
versioning follows [Semantic Versioning](https://semver.org/) (patch = fix,
minor = new feature/family, major reserved for a future breaking redesign).

> **Note on history.** The repository's git history was rebuilt from scratch in
> August 2026 for reasons unrelated to the application itself (see the Zenodo
> notes in `CITATION.cff`). Every entry below corresponds to a real tagged
> release on the current history; nothing has been renumbered or backdated.

## [1.5.4] - 2026-12-23

- **Corrected the effective-N formula in the safeguard hint for unbalanced
  original studies.** The hint added in v1.5.3 told users to enter
  `2*n1*n2/(n1+n2)`, which is the harmonic mean *per arm*, in a field that
  expects a *total* N. The correct value is twice that,
  `4*n1*n2/(n1+n2)`. For original arms of 20 and 80 the hint gave 32 rather
  than 64. Following it made the safeguard bound too conservative and the
  recommended sample size too large. Only this help text was wrong: no
  calculation changed, and studies entered with their actual total N are
  unaffected.
- `DESCRIPTION` now carries the release version. It still read 1.5.2 in
  v1.5.3; a new test checks it against `APP_VERSION`.
- Added the scenario-based proof-of-principle comparison with `pwr` and
  `WebPower`, and the comparison with the `safeguardpower` package, with their
  machine-readable results (`validation/`).
- Regenerated the Monte Carlo validation record under this version.
- Added a README section listing publications that cite the Wizard.
- Corrected a label in the comments of `validation/eq2_audit.R`
  (`N_naive`, not `N_SESOI`).

## [1.5.3] - 2026-08-16

- Added guidance to the safeguard step for original studies with markedly
  unequal arms. The formula given in that guidance was wrong and is corrected
  in v1.5.4. (This entry was added retrospectively in v1.5.4.)

## [1.5.2] - 2026-08-11

- Added a versioned, machine-readable record of Monte Carlo validation scenarios,
  including theoretical power, simulated rejection rates, Monte Carlo margins,
  and reference methods.
- Distinguished current-calculation checks from retained historical
  pre-v1.3.0 clustered-method comparisons in the validation record.

## [1.5.1] - 2026-08-11

- **Safeguard results now make the comparison visible and interpretable.**
  Selecting “From a previous study” shows the naive required sample size,
  calculated from the published point estimate, next to the safeguard sample
  size, calculated from the confidence-bound estimate toward the null. A short
  note below the cards explains that this is a correction for sampling
  uncertainty, not for publication bias.

- **Safeguard assumptions are explicit at the point of use.** The interface and
  generated report state that a two-group original study entered only as total
  $N$ is assumed balanced. The report and help text also distinguish sampling
  uncertainty from publication bias and selection mechanisms.

- **Study-plan and decision-helper boundaries are now visible in the
  interface.** The plan warns that partial sample overlap is not modeled, and
  the helper names mixed-effects/multilevel models, structural equation models,
  and Bayesian design analysis as outside its scope.

- **Boundary coverage is documented and strengthened.** A direct
  property-based test now exercises safeguard bounds at the
  $|t| = z_{\gamma}$ transition, and VALIDATION.md records how to repeat the
  wider sweep.

## [1.5.0] - 2026-08-09

Acts on an external methodological review of the manuscript. Two of its
findings were real defects in the calculations; both are fixed here, and
both change reported numbers, so they are recorded in VALIDATION.md's
"Results that changed between versions" table as well.

- **Multiple regression ignored covariates when converting degrees of
  freedom back to a sample size.** The interface has always collected the
  number of other predictors in the model and passed it to the solver,
  which then dropped it: `N = v + u + 1` rather than
  `N = v + n_covariates + u + 1`. Cohen's denominator df for an increment
  test is `v = N - u - n_covariates - 1`, so every covariate costs one
  more participant. The error ran in the optimistic direction and grew
  with the number of covariates: at f2 = 0.15 with ten of them the app
  reported N = 55 and .805 power for a design that delivers **.719**, and
  actually needs 65. `power_regression_at_n()` and
  `power_regression_min_f2()` take the covariate count too, so the power
  curve and the sensitivity analysis agree with the headline figure.

- **The safeguard branch applied the two-independent-groups variance to
  within-subject designs.** A paired design has *n* pairs, not two groups
  of *n*/2, and `Var(d_z) = 1/n + d_z^2/(2n)` has a leading term four
  times smaller than the two-group expression evaluated at n/2 per group.
  The standard error therefore came out roughly twice too large and the
  published effect was shrunk far more than the evidence warranted: at
  d_z = 0.40 from 30 pairs the branch asked for **980 pairs where 138 are
  needed**. New `safeguard_ci_dz()`, used by the paired and
  repeated-measures families. The error was conservative rather than
  dangerous -- too many participants, not too few -- but it made the
  safeguard branch unusable for exactly the designs where a published
  estimate is most often the only thing available.

- **Families whose safeguard interval routes through a conversion now say
  so.** The interval is defined on Cohen's d; ANCOVA, factorial ANOVA and
  repeated-measures ANOVA reach that scale through f = d/2, which is an
  identity for two groups or two measurements and an approximation
  otherwise, and logistic regression through Chinn's constant. New
  `safeguard_conversion_note()` states this in each affected family's own
  effect-size step. This is the disclosure alternative to restricting the
  branch, and it matches how the application already treats the
  Schoenfeld and Rao-Scott approximations.

- Both defects are pinned by new regression tests, and the paired interval
  joins the property-based sweep (sign preservation, shrinkage toward the
  null, and never shrinking more than the two-group route it replaced).
  The suite goes from 2,592 to 2,792 assertions.

- Two mistakes made while fixing these are worth recording, since both
  were caught by the suite rather than by review: inserting
  `n_covariates` ahead of `sig_level` broke a positional call in
  `test-properties.R`, and re-implementing the sign-and-floor logic inside
  `safeguard_ci_dz()` instead of delegating to `safeguard_shrink()`
  reproduced the exact sign defect the property tests exist to catch.

## [1.4.6] - 2026-08-07

- **The study plan showed raw family keys instead of names.** A plan
  containing two analyses listed them as `two_means` and `rm_anova` --
  in the results panel, in the Step-1 banner, and, worst of all, in the
  generated Method text, which is the one output that ends up in
  somebody's manuscript.

  The cause was scoping, not a typo. `shiny::runApp()` evaluates `app.R`
  inside an environment whose *parent* is the global environment, while
  `global.R` sources `R/` and `modules/` with `source(local = FALSE)` --
  straight into the global environment. A function defined in `modules/`
  therefore looks outward from globalenv and can never see an object
  defined at the top level of `app.R`. `family_titles` lived in `app.R`,
  so the lookup always failed and always took its fallback, which
  returned the key. It looked like a deliberate design in every code
  reading; only running the app showed otherwise. `family_titles` now
  lives in `global.R`, next to the other things modules need to see, and
  the lookup is ordinary lexical scoping.

- **A repeated-measures row rendered "1 groups".** The design-unit column
  now appears only when there is more than one unit, since a single group
  is both ungrammatical and information-free.

- **Four new end-to-end assertions**, because the reason this reached a
  release is that every existing assertion about the study plan checked a
  *number*. The panel, the Step-1 banner and the report text are now each
  checked for the family's prose name and against the raw key appearing
  anywhere.

## [1.4.5] - 2026-08-07

- **"Add another analysis to this plan", where you actually are.** Building
  a study plan meant scrolling from the study-plan card at the bottom of a
  long results page all the way back to the page header, to click a link
  labelled "Change analysis type" -- which gives no hint that it is how you
  continue. The card now carries its own button to the family chooser.
  Same destination, offered in context and named for the thing the user is
  trying to do.

- **Step 1 now says a plan is in progress.** Arriving at a bare family
  chooser gave no sign the plan had survived the trip. It now lists what is
  in the plan so far and what it currently binds at, so continuing reads as
  a continuation rather than a fresh start.

- **Fixed a latent bug that would have made that banner invisible.** The
  plan store lives in `session$userData`, and was created by whichever
  family module loaded first. But Step 1 renders at page load, before any
  family exists -- so the banner's `renderUI` returned early having taken
  no reactive dependency at all, and would never have re-run when a plan
  was later started. The store is now created eagerly in the top-level
  server, before anything reads it. Verified by disabling the fix and
  confirming the new end-to-end assertion fails.

- Two new flow-test assertions cover the button and the banner, both
  reached the way a user reaches them.

- Working paper link updated to the current SSRN posting
  (`abstract_id=7247658`) in `README.md`, `CITATION.cff`, and the app's own
  footer.

## [1.4.4] - 2026-08-07

Loading splash only; nothing about the application itself changed.

- **More to read while the first visit downloads R, and shown for long
  enough to read it.** The rotation went from six messages to fifteen, and
  the interval from 4.5s to 9s. The old interval was the real problem:
  several messages ran to two lines and were replaced before they could be
  finished, which reads as a glitch rather than as information. The new
  set covers what the tool actually does -- the safeguard branch, the
  study plan, attrition vs. recruitment, why clusters rather than
  participants carry power in a group-randomized design -- alongside the
  general points that were there before.

  Every quantitative claim in the rotation was checked against the app's
  own solvers before being written: d = .50 needs 128 participants for two
  means where d = .25 needs 506 (a 3.95x jump for a halved effect), moving
  power from .80 to .90 costs about a third more, and eight per group at
  ICC = .05 needs 1.5x the unclustered sample.

- **It does not cost anything at load time, which was the constraint.**
  The messages are a literal array in a script already inlined in the
  document: no request, nothing external to parse, and no per-frame work
  -- only a `textContent` swap on a timer. Net effect on the page is
  +3.6 KB of inline markup against the tens of megabytes of WebAssembly
  and R packages a first visit fetches, and the longer interval means
  *fewer* timer callbacks than before (6 rather than 13 in the first
  minute).

- **The message box now reserves its height, per breakpoint.** Longer
  messages wrap onto more lines, so without this the progress bar would
  hop every nine seconds as the text grew and shrank. The reserved height
  is measured rather than guessed -- the tallest line renders at 64px on
  desktop and 83px at 390px wide, hence the media query. Verified at
  1200, 900, 390 and 320px: no layout shift at any of them.

- Verified end to end rather than by inspection: the site was exported,
  served, and driven in a real browser, where the splash renders, rotates
  on the new interval, and is removed once the app is ready. The existing
  smoke test passes against the same build (app ready in 21s).

## [1.4.3] - 2026-08-07

Appearance and accessibility; no change to what the application computes.

- **Fixed near-invisible text in the dark theme, at the root rather than
  case by case.** The app themes itself with its own tokens under
  `[data-theme]` and does not use Bootstrap's `data-bs-theme`, so every
  Bootstrap component the stylesheet did not explicitly restyle kept
  reading `--bs-*` at its **light** values once the app went dark. Two
  measured consequences: an inline `<code>` (the footer's "pwr") rendered
  pure black on `#0B0F1A`, a contrast ratio of **1.10:1**, and every
  `helpText()` -- including the prompts under the sensitivity and budget
  panels -- rendered at **1.04:1**. Both are effectively invisible.
  A variable bridge now maps the `--bs-*` set to the app's tokens in both
  themes, which fixes the whole class at once, including any Bootstrap
  component added later, rather than chasing each symptom.

- **Selectize inputs restyled.** `selectInput()` renders a selectize
  widget that ships its own stylesheet with hardcoded light colours and
  consults neither this app's tokens nor Bootstrap's variables, so the
  currency and sample pickers stayed bright white boxes in a dark page,
  along with the dropdowns they open.

- **Two further failures the audit turned up, both pre-existing and both
  in the LIGHT theme.** The value-box labels carried `opacity: 0.75`,
  which composites white into the tile colour: the real contrast was
  **2.87:1** on the green box and **3.78:1** on the indigo, while a naive
  check of `color` against `background` reported 3.93 and 5.37 and called
  one of them a pass. The opacity is gone -- size, weight and
  letter-spacing already de-emphasise the label -- and light-theme
  `--positive` moved from `#00926F` to `#008062`, since white on the old
  green was 3.93:1 even at full opacity. `APP_PALETTES$light$positive` in
  `global.R` follows, so the plot palette and the CSS token stay in sync.

- **Colour contrast is now checked on every push, in both themes.**
  `tests/e2e/flow_test.R` gains a scan over every visible text node across
  all four wizard steps, asserting WCAG AA (4.5:1 normal, 3:1 large).
  Nothing previously covered this: the unit suite renders no pages, and
  the axe-core audit runs only against the deployed build's landing page,
  in the light theme, outside the regular suite -- which is exactly why
  these defects survived. The scan composites inherited `opacity` into the
  measured foreground and resolves the background by walking to the first
  non-transparent ancestor, the two things a naive implementation gets
  wrong. Verified non-vacuous by disabling the variable bridge and
  confirming it fails with the original ratios. Both themes now report
  zero failures.

## [1.4.2] - 2026-08-07

Documentation only; no change to what the application computes.

- **New in VALIDATION.md: "Results that changed between versions".** Every
  generated report is stamped with the app version that produced it, which
  is only useful if there is somewhere to look up what a version boundary
  means. There now is: a table of every release that changed a reported
  figure, with the direction and size of each change, and an explicit
  statement that anything not listed left the calculations untouched. A
  reader holding an older report who re-runs it and gets a different
  number is pointed there before assuming a bug, from both README and
  VALIDATION.

  This is the substance behind the question of whether the clustered
  degrees-of-freedom fix warranted a 2.0. It did change what a family
  computes -- the closest thing to a breaking change a calculator has --
  but nothing was removed, no signature changed, and saved projects still
  load, so the version number stays where SemVer puts it and the
  reproducibility boundary is documented instead. Every figure in the new
  table is reproducible from the app's own solvers.

## [1.4.1] - 2026-08-07

- **The multiple-comparisons panel now says WHEN to pick each correction,
  not just what each one is.** The previous text described Bonferroni as
  conservative and Šidák as exact under independence, which left the
  actual decision to the reader. It now states the rule: keep Bonferroni
  unless the comparisons are genuinely independent -- in practice, tests
  on separate groups of participants, or pre-specified orthogonal
  contrasts. Several outcomes measured on the *same* participants are
  almost always correlated, so Šidák's independence condition fails and
  Bonferroni is the honest bound. The guidance appears both in the
  tooltip and as always-visible text, since a rule only reachable on
  hover is a rule half the users never read.

- **It also says how little turns on the choice, because that is checkable
  and reassuring.** Under positive dependence both corrections are
  conservative, so Šidák is not more accurate there -- merely less strict
  without a warrant for being so. And the two barely move the answer:
  across analysis families, effect sizes and k from 2 to 20, the required
  sample sizes differ by **0.4% on average and never by more than about
  2%**, with roughly a third of configurations giving an identical N
  after rounding. So the choice is about which assumption a researcher
  can defend, not about recruiting fewer people.

  That claim is a statement about this app's own solvers, so it is tested
  rather than asserted (`tests/testthat/test-misc.R`): if a solver ever
  changes and the gap widens, the guidance becomes wrong and the suite
  fails. The same test pins that Šidák never demands a larger N than
  Bonferroni.

- The guidance text itself is pinned too. Prose is what a UI refactor
  drops silently, and this prose makes a claim a researcher could act on.
  Note that the test attaches shiny/bslib explicitly rather than skipping:
  `tests/testthat.R` deliberately sources `modules/common_ui.R` without
  attaching either, and a silent skip under the standard entry point
  would hide exactly the regression the test exists for.

- Paper (Section 3.2) carries the same rule, including the measured size
  of the difference.

## [1.4.0] - 2026-08-07

Closes a gap that the accompanying paper had described but the application
did not address: every family answers for ONE analysis, and a study that
plans several needs a sample large enough for all of them.

- **New: an opt-in study plan, the first place the app looks at more than
  one analysis family at a time.** The shared "number of planned
  comparisons" control asks for the *total* number of planned comparisons
  and corrects alpha accordingly -- but the sample size it then reports
  covers only the family the user is standing in. A researcher planning a
  continuous primary outcome and a categorical secondary one on the same
  participants could enter 2 in the first family, read its N, and
  under-recruit substantially, with nothing on screen suggesting so. The
  multiplicity control made this worse rather than better: its presence is
  reassuring exactly where it does not reach.

  Ticking a box in each analysis's Results step adds it to a plan. The
  panel reports the binding requirement, which analysis sets it, and how
  far each other analysis falls short if the study were powered on it
  alone. The figure is carried into the generated Method text, not left on
  screen -- a panel that fixed the researcher's arithmetic and let the
  manuscript keep quoting one family's number would have fixed nothing
  that matters.

- **The combining rule is asked, never inferred, because both errors are
  costly.** Analyses on the SAME participants share one sample, which need
  only be large enough for the most demanding of them: the requirement is
  their maximum. Analyses on DIFFERENT people -- two experiments in one
  paper -- each need their own participants: the requirements add. Taking
  a maximum where a sum was needed under-recruits by the whole of the
  smaller study. So the user assigns each analysis to a sample explicitly,
  and `study_plan_requirement()` (`R/study_plan.R`) takes the maximum
  within a sample and sums across samples. Nothing is inferred from the
  mere fact that two families have been opened: someone pricing five
  unrelated studies never sees a combined total, because the panel is off
  by default.

- **Cross-family state without cross-session leakage.** The plan lives in
  `session$userData`, which module sessions delegate to the root session,
  so all sixteen families reach one store while it stays scoped to a
  single user -- a package-level global would have leaked one researcher's
  plan into another's on a multi-session server. The per-family observer
  isolates its read of that store, since `entries[[family]] <- e` desugars
  to a read followed by a write and would otherwise take a reactive
  dependency on the value it writes, re-firing on every other family's
  update too.

- **The misleading half of the multiplicity help text is fixed.** It said
  to enter the total number of planned comparisons without mentioning that
  the resulting N still covers only that analysis. It now says so, and
  points at the study plan.

- **New end-to-end coverage for the one feature a unit test structurally
  cannot reach.** `R/study_plan.R` is pure and pinned by 48 assertions,
  including both directions of the max/sum distinction, but the wiring
  that carries an entry from one module's session into another's panel
  only exists at runtime. `tests/e2e/flow_test.R` gains a third scenario
  driving two clustered families in a real headless Chrome: nothing
  appears before opting in, the combined requirement is the larger of the
  two rather than their sum, the non-binding analysis is told what it
  would miss, the figure reaches the report text, and unticking removes
  the row. It also documents why the assertion has to revisit the first
  family: Shiny suspends outputs on hidden tabs, so the panel resumes on
  return rather than re-rendering out of sight.

- **Limits stated rather than papered over** (paper, Limitations). The
  plan combines sample sizes; it does not adjust alpha across families,
  and nothing enforces that the user sets the same number of planned
  comparisons in each. It also models analyses as sharing a sample
  entirely or not at all, with no representation of partial overlap --
  which has no closed-form answer of the kind the rest of the app
  provides, so a researcher in that position should read the total as a
  lower bound.

- Paper: the walkthrough's corrected continuous requirement is now 90
  matching groups, not 88 -- v1.3.0's degrees-of-freedom change moved it,
  and at 44 clusters per arm the correction bites where the uncorrected
  case at 37 was unaffected. The passage stating that the application
  would not surface the cross-analysis comparison has been rewritten,
  since it now does.

## [1.3.0] - 2026-08-07

Acts on an external code review. Each item below was reproduced against
the running code before being changed; two of the review's claims did not
survive that check and are recorded here as well, since the reasons are
worth keeping.

- **Clustered continuous outcome: power is now evaluated on cluster-level
  degrees of freedom.** `power_clustered_at_n()` inflated N by the design
  effect and handed the deflated figure to `pwr::pwr.t.test()`. That gets
  the noncentrality exactly right but takes the DEGREES OF FREEDOM from
  the effective individual count, while the analysis a researcher will
  actually run -- a *t*-test on cluster means, or a mixed model -- has
  df = k1 + k2 - 2, one per cluster. The gap is negligible with many
  small clusters and severe with few large ones, which is precisely the
  regime this app's audience works in: at m = 30, ICC = .02 and four
  clusters per arm the app reported .865 where the design delivers .729.
  This was the only approximation in the app that was both undocumented
  **and** optimistic. Power is now computed from the noncentral *t* on
  cluster df directly, and the solver refines the Donner & Klar starting
  point upward until the target is genuinely met.

  Sample sizes go UP in the few-large-clusters regime -- at d = 0.5,
  ICC = .02, m = 30 the requirement moves from 4 clusters per arm to 5.
  ICC = 0 no longer collapses to the individually-randomized answer,
  because cluster-level df is a property of assigning whole clusters to
  condition rather than of the ICC. The exact reduction that anchors this
  family to `pwr` is now `cluster_size = 1`, which agrees to machine
  precision. Rationale, the cost of the change, and the numbers above are
  in the header of `R/power_clustered.R`.

- **The clustered binary and categorical families were checked and
  deliberately left alone.** The review flagged them alongside the
  continuous case. They have no n-derived degrees of freedom to correct:
  `pwr::pwr.2p.test()` is a pure z-test, and `pwr::pwr.chisq.test()`
  takes its df from the contingency table, not from N. Both remain
  large-sample approximations that get optimistic with few clusters, in a
  way no df substitution can fix -- now stated plainly in the header of
  `R/power_clustered_cat.R` instead of being left implicit.

- **`power_achieved` is now the power at the reported N in every family.**
  Multiple regression and the balanced branch of two proportions reported
  `fit$power` straight from the `pwr` object that had just solved for N,
  which is the power that was *asked for*, returned unchanged -- not what
  the rounded-up integer N delivers. Regression at f² = 0.15 reported
  .8000 where N = 55 gives .8051; two proportions at h = 0.5 reported
  .8000 where n = 63 gives .8013. The other fourteen families already
  recomputed, and `R/power_chisq.R` documents it as an invariant.

- **New property-based invariant covering that whole class.** The defect
  above was invisible to 2,000-odd value-based assertions for a
  structural reason: each family's tests check its own number against its
  own solver, so a family that is self-consistently wrong passes.
  `tests/testthat/test-properties.R` now asserts, across all seventeen
  solvers and a grid of alpha/power/allocation, that `power_achieved`
  equals what the family's own `*_at_n()` returns at the N reported
  beside it, and that it never falls below the target. Verified
  non-vacuous against the pre-fix implementation.

- **Attrition is applied to the design unit, not the grand total.** The
  recruitment target was `n_total / (1 - a)` for every family, which for
  a clustered design produces a figure that is not a whole number of
  participants per cluster, and for a factorial design one that cannot be
  split evenly across cells -- breaking the structure the power
  calculation assumed. New `recruitment_target()` (`R/utils.R`) inflates
  the cluster, cell, group or arm and rebuilds the total, dispatching on
  the structural fields a result carries rather than on a family key. The
  on-screen note and the generated Method sentence now say where the
  extra participants go ("9 per cluster across 24 clusters, holding the
  number of clusters fixed"), and the per-unit phrasing is suppressed for
  unbalanced allocations, where it would be a false statement.

- **`survival` moved from `Imports` to `Suggests`.** It is used only by
  `validation/monte_carlo_validation.R`, which already guards it with
  `requireNamespace()`. Listing it as a runtime dependency contradicted
  `global.R` and `R/power_survival.R`, and made `renv::restore()` compile
  a heavy package the app never loads -- the same class of dependency
  that caused the documented wasm ABI crash.

- **Project restore now applies the same exclusion list as capture.**
  `.state_exclude_re` filtered the click-counter inputs on capture but not
  on restore, so a hand-edited project file or a crafted `?state=` link
  could aim an input update at ids the capture side excludes by design.
  Inert in practice -- an `actionButton`'s binding has no `value` handler
  and drops the message -- so this is insurance, not a fix for a live
  defect: the guarantee belongs in the exclusion list rather than in one
  input binding's internals. Extracted as `restorable_state_inputs()` in
  `R/project_state.R` so the two sides are tested together and cannot
  drift apart again.

- **`tests/testthat.R` works again.** The standard entry point sourced
  `R/` and `modules/common_ui.R` but not `global.R`, so running it
  directly failed five tests with `object 'APP_VERSION' not found`. CI
  never saw it because `.github/workflows/test.yml` sources `global.R`
  itself. The entry point now parses the `APP_*` constants out of
  `global.R` rather than duplicating them or attaching shiny.

- **Assertion counts aligned.** README and CONTRIBUTING said 1,949 while
  VALIDATION said "2,050+"; the verified figure at the time was 2,050 and
  is now 2,442. All three are stated with the version they were measured
  at, the way the decision-helper verification date already is.

## [1.2.3] - 2026-08-07

- **Fixed a rounding bug in `validation/eq2_audit.R`'s own summary line.**
  It stated the worst-case deviation across the four "exact" metrics as
  "within 0.09%", produced by `sprintf("%.2f%%", ...)` rounding the true
  0.0929% figure (log hazard ratio) to the nearest hundredth. For a
  *bound* claim, rounding to nearest can understate it -- 0.0929% is not,
  in fact, within 0.09%. The summary now rounds up, printing "within
  0.093%", a figure the true maximum actually satisfies. The accompanying
  paper is corrected to match; nothing about the audit's underlying
  numbers changed.

## [1.2.2] - 2026-08-07

No change to what the application computes or displays; this ships the
audit behind a quantitative claim in the accompanying paper, and corrects
that claim.

- **New `validation/eq2_audit.R`.** The working paper states a closed-form
  approximation for the safeguard branch's cost relative to a stated
  SESOI, together with an accuracy claim. Auditing it turned up that the
  claim was too strong: it holds comfortably (within 0.093%) for the four
  metrics whose required N is a constant over the squared effect --
  Cohen's *h*, *w*, the log hazard ratio, and the probability of
  superiority added in v1.2.0 -- but not for *r* or *d*, where the
  deviation is systematic rather than a rounding artifact and reaches
  3.6% and 7.9% respectively at large effects. The script measures each
  metric separately, twice (on fractional sample sizes where rounding is
  exactly zero, and end-to-end through this app's solvers at a sample
  size large enough for rounding to be negligible), and prints each
  configuration's rounding floor so the two can be told apart. A third
  block re-derives the *d* column under the pure normal approximation and
  returns exactly zero deviation, locating the gap in the solver being
  more exact than the approximation assumes rather than in the
  relationship itself. The manuscript has been corrected accordingly.
  The approximation errs toward recruiting more participants, never
  fewer, in every case measured.
- `VALIDATION.md` documents the audit alongside the existing Monte Carlo
  and decision-helper checks, and its test-count reference is updated to
  match the current suite.

## [1.2.1] - 2026-08-07

- **The Step-1 decision helper no longer sits buried at the bottom in
  Guided mode.** It used to be a collapsed accordion, visually equal in
  weight to "start from a worked example" and below the fold under the
  full 16-option picker -- exactly backwards for the visitors most likely
  to need it. With Guided mode on, it now opens automatically and moves
  to the top of the page, framed with the same accent highlight as the
  "New here?" banner; the worked-example accordion stays put, collapsed,
  at the bottom, where it already made sense. Default (non-Guided) mode
  is untouched: same order, same collapsed accordions, byte-for-byte.
  Implemented as a pure CSS `order` override on a shared flex container
  plus a client-side call to Bootstrap's own Collapse API (so the header
  button's aria-expanded state and chevron stay correct, and a manual
  click still closes it normally) -- no server round trip, and the
  decision helper's server-bound inputs stay a single DOM instance rather
  than being duplicated for the two layouts.

## [1.2.0] - 2026-08-06

Minor: two new user-facing capabilities and three new exported functions.

- **The Wilcoxon-Mann-Whitney safeguard branch now works entirely on the
  test's native scale.** It used to ask for a published Cohen's d, build
  the confidence interval on the d scale, and convert to P(X < Y) at the
  end -- quietly assuming the normality the rank test is chosen to avoid,
  and contradicting the app's own guidance. The published statistic can
  now be entered as P(X < Y) itself, as the Mann-Whitney U (whose
  U/(n1*n2) *is* the sample P(X < Y), assumption-free), or as the
  reported z (inverted through the test's own large-sample
  approximation); a published d remains available as a labelled last
  resort, where only the point conversion -- not the interval -- is
  normal-theory. The interval behind the safeguard bound is built
  directly on the P(X < Y) scale by the new `safeguard_ci_auc()`
  (Hanley & McNeil, 1982, via the AUC identity), with the same
  never-cross-the-null clamping as every other safeguard metric. The
  Hanley-McNeil standard error was checked against Monte Carlo sampling
  of U/(n1*n2) (within 2% at n = 25-100 per group). New conversions
  `u_to_p_superiority()` / `z_to_p_superiority()` are exported and
  unit-tested. Older saved projects that stored a published d for this
  family will ask to be re-entered rather than silently reinterpreting
  the value.
- **Šidák joins Bonferroni as a multiplicity-correction method.** A new
  "Correction method" choice in every family's Advanced options: alpha/k
  (default) or 1-(1-alpha)^(1/k), which is exact under independence and
  never demands a larger sample. The results banner and the generated
  report text name whichever method produced the per-test alpha. Older
  saved projects restore as Bonferroni, which was the only behaviour
  before.
- **Protective odds ratios are accepted in the logistic family.** The
  safeguard and SESOI odds-ratio inputs rejected values below 1, walling
  off half the literature with no explanation; both now accept them, the
  direction is preserved through the Chinn (2000) conversion and the
  safeguard shrink (toward 1, never across -- mirroring the hazard-ratio
  guarantee), and the inputs say so.
- The safeguard branch now states, per family, how a negatively-signed
  published effect should be entered (as a magnitude where the scale is
  unsigned; with its sign where it matters, as in correlation/regression).
- **New browser flow test in CI** (`tests/e2e/flow_test.R`): drives the
  real app through the full four-step wizard in headless Chrome and
  asserts the rendered banner, report, and figures match the solvers --
  the layer unit tests cannot see. Covers the multiplicity banner
  (Bonferroni and Šidák, including the reactive switch) and the new
  Wilcoxon z-to-safeguard route.
- Reference-value test coverage widened: correlation and two-proportions
  now cross-check a 30-point grid against `pwr` (plus one-sided and
  unbalanced cases) rather than a single benchmark each.

## [1.1.1] - 2026-08-06

- **Analytics were being sent to a GoatCounter site that does not exist.**
  The deployed page injected `federicoatz.goatcounter.com/count`, but the
  site registered on GoatCounter is `experimenter.goatcounter.com` -- so
  every request since the snippet was enabled returned 400 and no visit
  was ever recorded. The site code in `deploy/export_shinylive.R` now
  matches the registered one; verified by hitting both endpoints (the old
  code answers 400 "no such site", the correct one accepts the hit).

## [1.1.0] - 2026-08-06

Minor rather than patch: this adds user-facing output and two exported
functions rather than only correcting behaviour.

- **The multiple-comparisons correction now shows what it costs, not just
  its result.** When more than one comparison is planned, every solver
  receives a per-test alpha and the corrected N was the only figure the
  user ever saw, which absorbs the cost of multiplicity into a number they
  cannot decompose. The results step now solves a second time at the
  nominal alpha and reports both requirements side by side with the
  difference between them, mirroring what the safeguard branch already did
  for its own naive comparison. The generated report text states both as
  well, so a reader of a pre-registration can reconstruct the adjustment
  instead of taking it on trust.
  - No family-specific code was needed: the second solve reuses each
    family's own `solve_n_fn()`, the same entry point already backing the
    alpha/power comparison scenarios, and a new shared `display_n()` helper
    guarantees the two figures are the same quantity the value box reports
    rather than a total set against a per-cell N.
  - Verified in a real browser across the four interactions that could go
    wrong: absent at one comparison; both figures shown at two; attrition
    and the budget panel following the corrected figure (and saying so);
    and fully suppressed, along with the value boxes and the report, when
    the safeguard bound has collapsed.

## [1.0.6] - 2026-08-05

Follow-up review of the v1.0.5 fixes found that two of them were partial,
and widening the property generator then surfaced three further defects of
the same class.

- **The suppressed sample size was only suppressed in two places.**
  v1.0.5 hid the recommendation and the achieved-power box when the
  safeguard bound collapsed, but `safeguard_diverged()` was consumed at
  exactly those two call sites. The attrition note, the budget panel, the
  sensitivity analysis, both power curves and -- worst -- the paste-ready
  report text and both downloadable reports all still emitted the diverged
  figure. The report is precisely the artefact that ends up in a
  pre-registration, so the number removed from the screen reappeared in the
  text the user copies. All eleven call sites are now guarded.
- **Any allocation ratio below about 0.6 crashed two families outright.**
  `power_two_means_n()` and `power_proportions_n()` both searched for the
  smallest per-arm N by scanning `for (cand in 2:100000)`, which makes
  `n2 = 1` on the first iteration whenever the ratio is under 1; `pwr`
  rejects that with "number of observations in the second group must be at
  least 2". The interface permits ratios in [0.1, 10], so an ordinary
  design ("my control arm is twice my treatment arm") failed with an opaque
  error. Both now start from the closed-form solution and refine, which
  also removes up to 100,000 `pwr` calls per solve -- a frozen tab under
  webR, where R itself runs in the browser.
- **`round_up_n()` returned NA instead of failing above integer range.**
  `as.integer()` overflows past 2,147,483,647 with only a warning, so a
  diverged sample size became a silent NA that surfaced later, far from its
  cause, as "missing value where TRUE/FALSE needed". It now raises the same
  explicit error as `assert_solvable_n()`. McNemar's test additionally
  checks before rounding, for a message naming its own inputs.
- **`pwr` overflowed internally on large unbalanced designs.** It computes
  `n1 * n2` in whatever type it is handed; every call site now passes
  doubles.
- **Documented that `$lower`/`$upper` are raw interval endpoints**, not
  safeguard bounds: for a negatively signed estimate `$lower` is the edge
  *away* from the null. The field is not consumed anywhere in the app, but
  it is exported under an MIT licence. The test that asserted
  `d_safeguard == lower` is now scoped explicitly to the positive
  half-plane and paired with a negative-estimate case, since it previously
  certified the raw endpoint as if it were the safeguard bound by only ever
  looking where the two coincide.
- **The property generator now generates where it needs to.** It sampled
  effect sizes from `runif(0.05, 1.2)` -- the region where nothing goes
  wrong -- under a test named "never NA, NULL, or a hang", with the
  pathological region covered by eight hand-written calls: a value-based
  test wearing a property-based test's name. Sampling is now log-uniform
  down to 1e-5, all sixteen families have adapters (was eleven), and the
  allocation ratio is sampled rather than left at its default, which is how
  the crash above had stayed invisible. A new invariant separates
  "legitimately refuses a degenerate input" from "refuses an ordinary
  design"; it found the two-means crash immediately.
- Suite is 1,949 assertions (from 1,425), still a few seconds.

## [1.0.5] - 2026-08-05

- **When the safeguard bound collapses onto the null, no sample size is
  shown at all.** v1.0.4 clamped the bound so it could not cross the null,
  which was correct, but the clamped value still flowed into the solver:
  eight of the sixteen families then errored (caught, explained) while two
  returned a finite figure in the hundreds of millions and displayed it
  next to the warning. That repeated the original failure in a new shape --
  a number the user cannot account for, differing only in being large
  rather than wrongly signed. The recommendation and the achieved-power box
  are now suppressed in this state, leaving only the sentence: this prior
  study is too imprecise to support a safeguard input at this confidence
  level.
- **Added a property-based test layer**
  (`tests/testthat/test-properties.R`). The three defects fixed in v1.0.3
  and v1.0.4 all survived a suite of value-based tests, because a pinned
  reference value can only fail at the point it pins and every one of those
  points was plausible; the failures lived in the tails. The new layer
  samples input tuples at random across families and asserts invariants
  instead: sign preservation, shrinkage toward the null, finite-or-explicit
  failure from every solver, and monotonicity of N in effect size, alpha
  and power. Re-running the pre-fix code against these reproduces the
  hazard-ratio sign flip in ~8% of random draws and the correlation-sign
  defect in ~50%, so either would have failed on the first CI run.
- Suite is now 1,425 assertions (from 460), still under 5 seconds.

## [1.0.4] - 2026-08-05

Two silent-wrong-answer bugs in the safeguard-power branch, both of which
returned a plausible number rather than failing.

- **A safeguard bound could cross the null and flip the sign of the
  effect.** The bound is the confidence-interval edge that shrinks the
  effect, but nothing stopped it crossing zero. For the hazard-ratio
  family, which has no floor, a published `HR = 0.85` from 40 events came
  back as a safeguard `HR = 1.11` *at the 80% default* -- a finite,
  entirely reasonable-looking sample size for detecting harm when the
  user was planning for benefit. Bounds are now clamped just short of the
  null on the side they started from.
- **A negatively signed estimate was shrunk away from the null, not
  toward it.** All five constructions took the *lower* bound
  unconditionally, so a published `r = -.30` became `-.40` (a larger
  effect, the opposite of the correction's purpose) before a
  `max(bound, 1e-4)` floor wiped it out to `+0.0001`. Both are fixed by a
  single shared helper, `safeguard_shrink()`, which always moves toward
  the null from whichever side the estimate is on.
- **Diverged sample sizes no longer hang the app.** Three families
  (survival, Wilcoxon-Mann-Whitney, ANCOVA) refined a closed-form
  starting value upward one participant at a time with no upper bound, so
  a near-null effect -- now reachable precisely *because* the clamp above
  works correctly -- walked forever instead of returning. They now fail
  fast via `assert_solvable_n()`, and ANCOVA additionally translates
  `pwr`'s opaque "f() values at end points not of opposite sign" into the
  same message. The results step's guard turns that into an explanation.
- 23 regression tests pin all of the above (460 total, from 437).

Published values in the manuscript are unaffected: every positively
signed case is numerically unchanged.

## [1.0.3] - 2026-08-05

- **Guard the safeguard-power branch against an uninformative prior
  study.** The safeguard bound is `estimate - z * SE`, so it collapses
  toward zero as the *original* study's t statistic approaches z, and the
  required N (which goes as 1/effect²) diverges. At the 80% default this
  needs t <= 0.84 and is unreachable for a published result, but the
  confidence level is a user-facing slider: at 95% the threshold rises to
  t <= 1.65, which a marginally significant prior study can sit below.
  Both failure modes were silent -- either an absurd recommendation
  (N = 12,968 for d = 0.40 from n = 50/group at 95%) or a root-finder
  error that the surrounding `tryCatch` swallowed, leaving a blank panel.
  The results step now detects this and explains that the prior study is
  too imprecise to power from at the requested level, pointing to the
  lower default or the SESOI branch. Checked on the solved N rather than
  on any one effect-size metric, so it covers all sixteen families from
  one place.
- **Flag the normality assumption in the Wilcoxon-Mann-Whitney
  d-to-p converter.** The power formula is close to invariant to the
  shape of the outcome distribution once P(X<Y) is fixed, which is why
  this family is parameterized on it. But `d_to_p_superiority()` is
  `pnorm(d/sqrt(2))`, a normal-theory identity, so a user arriving via a
  published Cohen's d silently re-imports at the conversion step exactly
  the assumption the rest of the route avoids. The effect-size step now
  says so and points to stating P(X<Y) directly.

## [1.0.2] - 2026-08-05

- Link the SSRN working paper describing the tool's design and validation
  from the README, `CITATION.cff` (as a `references` entry), and the app's
  own footer.

## [1.0.1] - 2026-08-05

Reviewer-facing polish: a faster path to running the app locally, and the
metadata files reviewers look for by convention.

- **README**: added a "Quick start" section right after the title (clone,
  `renv::restore()`, `runApp()`) so a reviewer doesn't have to read the
  full "Reproducibility" section just to get the app running, plus three
  new badges (CI status, license, minimum R version) alongside the
  existing Zenodo DOI badge.
- **Added `CONTRIBUTING.md`**: coding style, the file-per-family pattern
  for adding a new analysis family, how to run the tests, and the pull
  request process -- surfaced automatically by GitHub's issue/PR UI,
  unlike the equivalent prose that used to live only inside the README.
- **Added `DESCRIPTION`**: documents runtime dependencies (`Imports`/
  `Suggests`), license, and author metadata in the format reviewers
  expect from an R codebase, without turning this into an installable
  package. Fixed a real bug this introduced: `renv` infers a `package`
  vs. `project` layout from `DESCRIPTION`'s presence, and by default
  treats anything with a `Package:` field as a package, which switches
  `renv::restore()`/`renv::status()` to an external, cache-keyed library
  path instead of this repository's committed-empty, locally-populated
  `renv/library/` -- silently breaking the reproducibility workflow
  documented in "Reproducibility" for anyone who added a plain
  `DESCRIPTION`. Setting `Type: project` explicitly keeps `renv` on the
  original, project-local library path; `renv::status()` confirmed clean
  and the full test suite confirmed passing after the fix.

## [1.0.0] - 2026-08-05

First public 1.0.0: the core promise (route from a research question to a
validated closed-form calculation) is now itself validated, not just the
arithmetic underneath it.

- **Decision helper is now independently validated.** Extracted the Step
  1 decision-tree logic out of `app.R`'s server function into a pure,
  testable function (`R/decision_helper.R::recommend_family()`), added
  `validation/scenario_benchmark.csv` (seventeen real experimental-
  economics/behavioral-science scenarios, nine of them the exact worked
  examples already shipped in `R/example_library.R`) and
  `validation/scenario_validation.R` to check the mapping against it, plus
  the same checks as regression tests
  (`tests/testthat/test-decision_helper.R`) that run in CI on every push.
- **Fixed a real gap this validation found.** Exhaustive enumeration of
  every answer combination showed bivariate correlation was not reachable
  from the decision helper at all (the closest path routed to multiple
  regression instead). Split the ambiguous "a continuous predictor"
  question option into two explicit ones -- correlation vs. regression --
  so the decision helper now reaches fifteen of sixteen families; only the
  TOST equivalence test remains excluded, by design.
- **`renv.lock` is now machine-generated**, not hand-authored: pins all
  105 packages this repository actually uses (app, tests, and maintenance
  scripts alike) with exact versions, `renv::status()` reports the project
  consistent, and both CI workflows use the same R version as the
  lockfile. Fixed a real `shinylive::export()` crash this surfaced (a
  missing soft dependency, `S7`, that only `renv`'s stricter dependency
  resolution exposed).
- **Restructured the README** for a first-time visitor: reordered to what
  it does -> why it's different -> how to try it -> implementation detail,
  added a "Why this app?" section stating the actual differentiator
  explicitly, compressed the dense family list into a one-liner up top
  (full detail moved further down), and added three real screenshots
  captured by driving the running app in headless Chrome. Removed
  references to the manuscript (not part of this public repository) and
  the "Resolved issue" WebPower postmortem, which had outlived its
  usefulness as inline README content.

## [0.17.0] - 2026-08-04

Prepare for a public v1.0.0: versioning, CI, a public validation page,
and real accessibility fixes.

- Added a workflow-overview graphic to the README and moved manuscript
  drafts (`paper.tex`, the APA submission version, the bibliography) into a
  local-only, gitignored `manuscript/` folder so they stay out of the public
  repo history.
- Stamped every generated report and every saved/shared project file with
  the app version that produced it (`APP_VERSION` in `global.R`), with a
  regression test guarding it against drifting from `CITATION.cff`.
- Added CI: the full `testthat` suite now runs on every push and pull
  request (`.github/workflows/test.yml`); the shinylive/webR export is
  smoke-tested in a real headless browser and audited with axe-core before
  deployment (`.github/workflows/deploy-shinylive.yml`).
- Added `VALIDATION.md`: a public, family-by-family validation page with
  real `testthat` tolerances and a reproducible, seeded Monte Carlo script
  (`validation/monte_carlo_validation.R`) for the families that need
  simulation-based validation.
- Added `CHANGELOG.md` and a GitHub issue template for bug reports.
- Fixed real accessibility issues found by the new audit: insufficient
  color contrast in the light theme's muted text, a missing page `lang`
  attribute, a heading-level skip, and missing `<header>`/`<main>`
  landmarks.

## [0.16.0] - 2026-08-04

Renamed the project to `apriori-power-wizard`.

## [0.15.0] - 2026-08-04

Added a privacy notice (`PRIVACY.md`) and enabled opt-in usage analytics.

## [0.14.0] - 2026-08-04

Self-hosted the webfont: the app now makes no third-party network requests
at all.

## [0.13.1] - 2026-08-04

Added an opt-in, privacy-preserving analytics hook (inert until configured
with a GoatCounter code).

## [0.13.0] - 2026-08-04

Added a library of worked examples drawn from paradigms in experimental
economics and behavioral science (public goods games, trust games, risk
elicitation, and more), reachable as a third entry point from Step 1.

## [0.12.0] - 2026-08-04

Added clustered designs with a binary or categorical outcome, reusing the
two-proportions and chi-square machinery under a shared design-effect
correction.

## [0.11.1] - 2026-08-04

Added currency choice (EUR/GBP/USD) to the budget panel and made the
results-step tools more prominent.

## [0.11.0] - 2026-08-03

Added expected-attrition inflation and a participant-cost budget panel,
shared across every analysis family.

## [0.10.0] - 2026-08-03

Added the repeated-measures ANOVA family (within-subject main effect and
the within x between interaction of a mixed design).

## [0.9.0] - 2026-08-03

Added the Wilcoxon-Mann-Whitney (nonparametric) family, parameterized on
the probability of superiority rather than Cohen's *d*.

## [0.8.0] - 2026-08-03

Reframed the clustered family around interacting lab sessions / matching
groups, in addition to cluster-randomized field trials.

## [0.7.1] - 2026-08-03

Added PNG/SVG export for the power curve.

## [0.7.0] - 2026-08-03

Extended the scenario comparison on the results step to a third axis
(effect size), alongside alpha and power.

## [0.6.0] - 2026-08-03

Added the time-to-event (two-group log-rank test) family.

## [0.5.0] - 2026-08-03

Added the one-way ANCOVA family (group comparison adjusting for one
covariate).

## [0.4.7] - 2026-08-03

Polished the boot-time loading splash shown during the (unavoidable)
first-visit webR/package download in the browser-only build.

## [0.4.6] and earlier - 2026-08-03

Initial commit, consolidating everything built before the August 2026
history rebuild: the four-step wizard workflow, the plain-language decision
helper, 11 analysis families (two independent means, paired means, two
proportions, factorial ANOVA, multiple linear regression, logistic
regression, clustered designs, chi-square, correlation, McNemar's test, and
the TOST equivalence test), all three effect-size branches (Cohen's
conventions, safeguard power, SESOI), the shared Bonferroni
multiple-comparisons control, save/load/share-link project state, and
Guided Mode. The individual pre-rebuild commits this corresponds to
(originally tagged v0.1.0-v0.4.6) are no longer reachable from `main`, so
they are summarized here as one entry rather than itemized.
