# STA304 Shiny website

This folder contains the group's interactive R Shiny app and its de-identified survey data.

## Run locally

Open the `website` folder as the working directory in RStudio, install the packages once, then run `app.R`:

```r
install.packages(c("shiny", "bslib", "ggplot2"))
shiny::runApp()
```

From the repository root you can also run:

```r
shiny::runApp("website")
```

## What the app includes

- Interactive relationship plot with a selectable predictor and selectable study outcome.
- Optional linear trend line.
- Adjustable x-axis and outcome-axis ranges.
- Selectable plot colour.
- Phone-management subgroup filter that updates plots, summaries, and interpretations.
- Habit comparison boxplots with plain-language interpretation.
- Reactive summary tables for study outcomes and phone/study behaviours.
- About tab describing measurement, cleaning, and study limitations.

The study-hours variable is displayed only for values from 0 to 24 hours; other answers from those response rows remain available for the other analyses.

## Important rubric limitation

The questionnaire did **not** collect demographic information. The current filter groups responses by phone-management habit, which is a behavioural subgroup rather than a demographic filter. Do not describe this as satisfying the demographic-filter rubric item unless the instructor or TA explicitly approves it.

## Publish on Posit Connect Cloud

1. Push the completed project to the public GitHub repository used for the course project.
2. Sign in to Posit Connect Cloud with the GitHub account that can access the repository.
3. Click **Publish** and choose **Shiny**.
4. Select the repository and branch (normally `main`).
5. Set the app/primary file to `website/app.R` if Connect Cloud asks for a primary file, or select the `website` directory as the app directory if that option is shown.
6. Publish and inspect the build log for missing packages or file-path errors.
7. Open the public URL in a private/incognito browser and test every control.
8. Add the public URL to the main project `README.md` before submission.

## Final pre-submission test

- Predictor selector works for all four choices.
- Outcome selector works for all five choices.
- Habit filter works, including selecting one group and clearing all groups.
- Trend toggle works.
- Colour selector works.
- Both axis controls work.
- Relationship interpretation changes with the selected variables/filter.
- Habit interpretation and table change with the selected outcome/filter.
- Public app opens while logged out.
