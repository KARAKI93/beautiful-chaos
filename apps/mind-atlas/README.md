# The Mind Atlas

The Mind Atlas is Beautiful Chaos's personality assessment lab. It runs two English self-report assessments using public-domain International Personality Item Pool (IPIP) items. The results describe how you answered at the time and are intended for adults exploring personality or learning about measurement.

## Run it

From the Beautiful Chaos source root, restore the project's R library with `renv::restore()`, then use one of these commands.

~~~sh
Rscript scripts/run_app.R mind-atlas 3871
Rscript scripts/run_local.R 3842
~~~

Open [the standalone app](http://127.0.0.1:3871/) or find **The Mind Atlas** under **Learning** in [Beautiful Chaos](http://127.0.0.1:3842/). The local launcher starts the standalone process on port 3871. Run one command at a time if using the same ports.

To take the app out of the repository, build its independent bundle. It includes the app, canonical assessment files, required shared code, and a scoped `renv.lock`.

~~~sh
Rscript scripts/build_app.R mind-atlas
Rscript -e 'shiny::runApp("build/mind-atlas", host = "127.0.0.1", port = 3871)'
~~~

Restore the bundle's lockfile in its own directory if its dependencies are unavailable. The browser edition runs R on the visitor's device through Shinylive. Use the repository's Pages builder to package it.

## Assessments and scoring

| Form | Items per dimension | Raw range per dimension | Fourth and fifth dimensions |
| --- | --- | --- | --- |
| [IPIP Big-Five Factor Markers](https://www.ipip.ori.org/newBigFive5broadKey.htm) | 10 | 10–50 | Emotional Stability, Intellect/Imagination |
| [Mini-IPIP](https://www.ipip.ori.org/MiniIPIPKey.htm) | 4 | 4–20 | Neuroticism, Intellect/Imagination |

Both forms also score Extraversion, Agreeableness and Conscientiousness. Forward-keyed responses contribute their selected value. Reverse-keyed responses contribute six minus that value. The app sums each scale and maps its attainable minimum and maximum to 0 and 100. A percentile would require a compatible reference sample. Interpret the forms separately because their item sets, lengths and fourth-scale directions differ.

The assessment data in `data/items_en.csv` and `data/forms.json` are preserved from the kit. See [the accompanying source notes](data/README_SOURCES.md), [IPIP response anchors and original order](https://www.ipip.ori.org/New_IPIP-50-item-scale.htm), and [IPIP scoring procedure](https://www.ipip.ori.org/newScoringInstructions.htm). The Mini-IPIP follows ascending item IDs from the original sample. The Arabic interface option changes shell labels and direction. Both questionnaire versions and their response options remain in the original English.

## Privacy and reports

Open **Constellation** after completing an assessment or opening a saved report. It shows the most recent loaded result per instrument, with selectable dimensions and an equivalent score table. Lines represent group membership. [The Mind Laboratory methods](../../docs/MIND_LABORATORY_VERIFICATION.md)

In the browser edition, the assessment and scoring run on the visitor's device. Native Shiny is limited to local loopback use. Current item responses stay in session memory and are cleared when the session ends or by **Clear responses** during the assessment. There is no account or analytics integration. CSV, JSON and printable HTML downloads contain scores and method information. Choosing **Save this report** stores a scored summary and form metadata in unencrypted storage for that browser profile. Use **Saved reports** to reopen or delete those records. Take care when sharing downloads or using a shared browser profile.

## Verification

Run `Rscript scripts/test_all.R` from the project root. See the source repository's `docs/MIND_ATLAS_VERIFICATION.md` for the audit, browser checks, and what remains.
