# Publishing Latentia with a citable DOI

There are two kinds of DOI, and Latentia should have both:

1. **A software DOI from Zenodo.** Free, and minted automatically for every GitHub release. People can cite it from the day you make the first release. Google Scholar indexes Zenodo records only patchily, so these citations are not always counted.
2. **A DOI for a paper about the software.** This is what most researchers cite and what citation counters such as Google Scholar and Scopus track best. A preprint (arXiv) gives you a paper DOI within days. A peer-reviewed article (the Journal of Open Source Software, JOSS) comes later, because JOSS only accepts software that has been public for six months and is already used in research.

The repository already contains what these need: `CITATION.cff`, `.zenodo.json`, `inst/CITATION`, `LICENSE.md`, `NEWS.md`, `CONTRIBUTING.md`, a Cite button in the app, and a draft paper in `paper/` with a workflow ("Paper PDF") that builds the JOSS-style PDF.

## Step 1. Fill in your details (10 minutes)

Get a free ORCID iD at <https://orcid.org/register> if you don't have one. Then replace every `TODO` in these files with your surname, affiliation and ORCID:

- `CITATION.cff`
- `.zenodo.json` (name as "Surname, Given names"; ORCID without the https:// part)
- `inst/CITATION`
- `DESCRIPTION` (also replace `maintainer@example.org` with a real email, and add `comment = c(ORCID = "0000-...")` to `person()`)
- `paper/paper.md`



## Step 2. Rename the repository and make it public

1. On GitHub, open the repository's **Settings > General**, change the repository name to `latentia`, and click **Rename**. GitHub redirects the old address.
2. In the same page, scroll to **Danger Zone > Change repository visibility** and choose **Public**.

Zenodo's GitHub integration and JOSS both need a public repository. Note that once it is public, anyone can download and use the code under the GPL-3; it was GPL-licensed already, so this changes access, not the licence. The six-month JOSS clock starts on the day the repository becomes public.

## Step 3. Connect Zenodo (5 minutes)

1. Go to <https://zenodo.org> and choose **Log in > Log in with GitHub**.
2. Open your account menu > **GitHub**.
3. Click **Sync now**, find `RanaAvinash/latentia`, and switch it **On**.

## Step 4. Make the first release

1. On GitHub, open **Releases > Draft a new release**.
2. Create the tag `v0.1.0`, title it `Latentia 0.1.0`, and paste the contents of `NEWS.md` as the description.
3. Click **Publish release**.

Within a few minutes Zenodo archives the release and shows a DOI on your Zenodo **GitHub** page. There are two DOIs: one for this version, and a **concept DOI** that always points to the latest version. Use the concept DOI in the README and citation files; ask people to cite the version DOI they used. Pushing the tag also builds the Windows installer.

Add the concept DOI to `CITATION.cff` (`doi:`), `inst/CITATION` (`doi = "..."`) and the README (Zenodo shows a ready-made badge).

## Step 5. Post a preprint of the paper (this week)

1. Finish `paper/paper.md`: the research impact statement, the AI usage disclosure (it must say accurately how AI tools were used), the acknowledgements, and check the references. Run the **Paper PDF** workflow (Actions tab) and download the PDF from the run's Artifacts.
2. Submit the PDF to arXiv (<https://arxiv.org/submit>), category **stat.CO** (Computation), cross-listed to stat.ME. First-time submitters may need an endorsement from an arXiv author in that category. arXiv gives the paper a DOI (10.48550/arXiv.XXXX.XXXXX), and Google Scholar indexes it well.
3. If arXiv endorsement is a problem, use OSF Preprints or SocArXiv, which also mint DOIs.
4. Add the preprint as `preferred-citation` in `CITATION.cff` and as the first entry of `inst/CITATION`, so the Cite button and GitHub point people to the paper.

Posting a preprint does not stop you publishing the paper in JOSS later.

## Step 6. Submit to the Journal of Open Source Software (from about six months after Step 2)

JOSS (<https://joss.theoj.org>) is free, open access, indexed, and gives a Crossref DOI (10.21105/joss.XXXXX). Its current rules include:

- the repository has been public for more than six months, with development spread over that time rather than in one burst,
- evidence that the software is used in research, at least by you, ideally by others (papers, theses, courses),
- open-source practices: issues, releases with a changelog, tests, documentation and a contributing guide,
- a 750 to 1,750 word paper with Summary, Statement of need, State of the field, Software design, Research impact statement and AI usage disclosure sections (the draft in `paper/` follows this layout).

Before submitting: keep making releases, answer issues in public, use Latentia in your own study, and collect examples of others using it. Then submit at <https://joss.theoj.org/papers/new> with the repository URL and the `paper/` folder.

If you want a peer-reviewed article sooner, SoftwareX (Elsevier) and Behavior Research Methods publish software papers. Submit to one journal at a time.

## Step 7. Help people find and cite it

- Create a Google Scholar profile and add the preprint and, later, the article.
- Mention the DOI and the Cite button in the README, the app and any talks or teaching material.
- Consider releasing `latentia` on CRAN later, which makes `install.packages("latentia")` work and adds a CRAN page that also shows the citation.
