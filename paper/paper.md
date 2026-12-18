---
title: 'Latentia: an open-source R package and Shiny application for PLS-SEM and related path modelling methods'
tags:
  - R
  - Shiny
  - partial least squares
  - structural equation modelling
  - PLS-SEM
  - mediation
  - moderation
authors:
  - name: Avinash TODO-surname
    orcid: 0000-0000-0000-0000
    affiliation: 1
affiliations:
  - name: TODO department, university, city, country
    index: 1
date: 18 December 2026
bibliography: paper.bib
---

<!--
DRAFT. Before submitting anywhere:
1. Replace every TODO (name, ORCID, affiliation).
2. Fill in the "Research impact statement" with real uses (your own studies,
   theses, courses, other users). JOSS rejects aspirational impact.
3. Read and correct the "AI usage disclosure" so it describes exactly what you did.
4. Check every reference in paper.bib.
See PUBLISHING.md in this folder for the full route to a DOI.
-->

# Summary

Partial least squares structural equation modelling (PLS-SEM) estimates
relationships between latent constructs measured by observed indicators. It is
one of the most widely used multivariate methods in management, marketing,
information systems and the social sciences [@hair2021]. Applied researchers
mostly run it in graphical, commercial software, where models are drawn rather
than written as code.

`latentia` is an R package and a Shiny [@shiny] application that brings that
point-and-click workflow to open-source software. Users import data (CSV,
Excel, SPSS or Stata), draw the model on a drag-and-drop canvas, choose
algorithm and bootstrap settings, and read the results in report tables, a path
diagram with estimates, and Excel or HTML exports. Every analysis behind the
interface is also an ordinary, documented R function, so the same model can be
scripted, tested and reproduced without the interface. Models, data and drawings
are stored together in one project file made of plain JSON and CSV.

# Statement of need

Researchers who use PLS-SEM face a choice between graphical programs that are
proprietary and paid, such as SmartPLS [@smartpls4], ADANCO and WarpPLS, and
open-source R packages that require programming, such as SEMinR [@seminr],
cSEM [@csem] and plspm [@plspm]. Paid licences exclude many students and
researchers, especially in lower-income countries, and closed code cannot be
inspected when two programs disagree. Script-only packages are open and
reproducible, but many applied users never adopt them.

`latentia` targets applied researchers, students and teachers of PLS-SEM who
want a graphical workflow with open, inspectable and reproducible computations.
It also serves methodologists who need the same analyses as a scriptable R API.

# State of the field

SEMinR and cSEM provide estimation, bootstrapping and many assessment
statistics for PLS-SEM in R, and seminrExtras adds PLSpredict-based model
comparison (CVPAT), FIMIX-PLS, PLS-POS and confirmatory tetrad analysis.
lavaan [@lavaan] is the standard open-source tool for covariance-based SEM and
confirmatory factor analysis, and the NCA package [@dul2016] implements
necessary condition analysis. None of these packages offers a graphical model
editor, and each covers only part of the analyses a typical PLS-SEM study
reports.

Rather than re-implementing these packages, `latentia` builds on them. A common
model specification is passed to one of three estimation engines: a native
implementation of the PLS algorithm, SEMinR, or cSEM. All three return the
same result tables, so results can be cross-checked within the software. Where
a method is missing from existing packages, or where speed matters, `latentia`
adds its own implementation and tests it against an existing one where
possible.

# Software design

The package separates three layers. The model specification (`pl_spec`) is a
JSON-serialisable description of constructs, indicators, paths, interaction
terms, higher-order constructs and the diagram layout; it is validated for
duplicate indicators, unknown constructs, cycles and missing columns. The
analysis layer consists of functions that take a specification, data and
settings (`pl_settings`, with SmartPLS 4 defaults) and return plain data
frames. The Shiny modules only build specifications and display results.

Calculations run in a separate R process through callr, so long bootstrap or
permutation runs do not block the interface, several runs can proceed at once,
and each can be cancelled. For models without interaction terms or
higher-order constructs, bootstrap resamples are estimated from each
resample's indicator correlation matrix, which reproduces full re-estimation to
1e-13 while cutting 5,000 resamples of a typical model from about three
minutes to about twelve seconds on one core.

Implemented methods include: path weighting, factorial and centroid schemes and
consistent PLS [@dijkstra2015]; reliability and validity measures including
HTMT [@henseler2015]; bootstrapping with percentile and BCa intervals;
mediation; moderation by two-stage, product-indicator and orthogonalising
approaches; higher-order constructs; model fit with Bollen-Stine bootstrap;
PLSpredict [@shmueli2019] and CVPAT [@liengaard2021]; importance-performance
map analysis; multigroup analysis and MICOM [@henseler2016]; FIMIX-PLS and
PLS-POS; confirmatory tetrad analysis [@gudergan2008]; Gaussian copula
endogeneity tests [@park2012]; necessary condition analysis [@dul2016];
statistical power; CB-SEM and CFA with measurement invariance via lavaan;
generalized structured component analysis [@hwang2004]; linear and logistic
regression; principal component analysis; and the regression models of Hayes'
PROCESS [@hayes2022].

Correctness is checked by an automated test suite and by
`pl_validate_reference()`, which re-computes 49 published values from the
open-access textbook of @hair2021 (reliability, validity, loadings, weights,
VIF and path coefficients in chapters 4 to 8). All 49 values are reproduced to
three decimals by each of the three engines. Other modules are tested against
reference implementations: PLSpredict and CVPAT equal SEMinR and seminrExtras
on the same folds, MICOM equals cSEM, FIMIX-PLS, PLS-POS and CTA reproduce
seminrExtras from the same seed, GSCA equals cSEM on reflective models, PCA
equals psych, and PROCESS models match PROCESS for R on reference runs.

# Research impact statement

TODO. Describe real, current use, for example studies, theses or courses that
have used `latentia`, other researchers who use it, downloads, or invited talks.
JOSS asks for evidence of realised impact or credible near-term significance;
future plans alone are not enough.

# AI usage disclosure

TODO: check and edit this paragraph so that it is accurate. Large parts of the
source code, tests and documentation of `latentia` were written with the help
of an AI coding assistant
between December 2026 and TODO. The author defined the scope and design of
the software, decided which methods and defaults to implement, reviewed the
generated code, and checked results against published values and established
R packages as described above. This paper was drafted with the same assistant
and revised by the author, who takes full responsibility for its content.

# Acknowledgements

TODO: funding, or "This work received no specific funding." The author thanks
the developers of SEMinR, seminrExtras, cSEM, lavaan, NCA and Shiny, on which
`latentia` builds.

# References
