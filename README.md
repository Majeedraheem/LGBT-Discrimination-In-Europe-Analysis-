# LGBT Discrimination in Europe | Survey Analysis in R

An exploratory analysis of published results from the European Union Agency for Fundamental Rights (FRA) 2012 LGBT survey. The project examines reported discrimination, healthcare barriers, openness in public settings, and the locations of reported incidents.

## Research question

How did reported experiences vary across surveyed groups and countries, and which comparisons warrant closer investigation?

## A comparison from the data

For the item on avoiding being open for fear of assault, threats, or harassment, the published percentages for selecting **public transport** varied across the country and subgroup combinations below.

| Country | Lesbian subgroup | Gay subgroup |
| --- | ---: | ---: |
| Austria | 53% | 74% |
| Croatia | 83% | 89% |

Source: Question `e3`, answer `Public transport`, in the [analysis CSV](LGBT_ALL_1.csv). These percentages describe responses to a specific survey item. They do not measure incident rates or rank overall safety.

## Original findings and report

The original project explored reported discrimination, healthcare access, openness in public settings, and where respondents said their last incident happened.

[Read the original findings](https://github.com/Majeedraheem/LGBT-Discrimination-In-Europe-Analysis-/blob/6877e0e5e75502c530028b36ac8cea12a035dab7/README.md#insights) · [Open the full analysis report](LGBT%20Analysis%20Report.docx) · [Browse the 21 original images](Images/)

The original findings are included for reference. Some original charts count summary rows, and broad country rankings exceed what this survey can establish. The checked comparison above uses published responses to a specific survey item.

## Data and approach

- The [2012 FRA online survey](https://fra.europa.eu/en/publications-and-resources/data-and-maps/survey-fundamental-rights-lesbian-gay-bisexual-and) included **93,079 respondents** across the 27 EU member states at the time and Croatia. FRA describes the sample as nonrepresentative.
- The analysis CSV contains published percentages by country, subgroup, question, and answer. Respondent counts are available in a [separate sample-size table](datasets/LGBT_Survey_SubsetSize.csv). Question-specific denominators may differ from total subgroup counts.
- The original exploratory work used `dplyr`, `sqldf`, and `ggplot2` to filter survey items and visualize responses. This README uses values checked directly against the published rows. Some original charts count summary rows, so their totals should not be interpreted as respondent counts or prevalence.

## Project files

| File | Contents |
| --- | --- |
| [R analysis](LGBT_last_V.R) | Rebuilds the validated charts using base R. |
| [Source tables](datasets/) | Survey results grouped by topic and the sample-size table |
| [Charts](Images/) | Original exploratory visualizations |
| [Report](LGBT%20Analysis%20Report.docx) and [slides](Presentation1.pptx) | Original project deliverables |

For policy or service decisions, start with the exact question, check its eligible response base and subgroup sample size, and verify whether newer survey waves show similar patterns.

## Reproduce the charts

From the repository root, run `Rscript LGBT_last_V.R`. The script requires base R with PNG support. It writes to [Images/validated](Images/validated). In the response charts, each point is a published country–subgroup percentage. The boxes describe their distribution across the included countries.

![Respondent counts by subgroup](Images/validated/respondent-counts.png)

![Published percentages reporting difficulty accessing healthcare](Images/validated/healthcare-access.png)

[Respondent counts by country](Images/validated/respondents-by-country.png) · [Gender discrimination chart](Images/validated/gender-discrimination.png) · [Sexual orientation discrimination chart](Images/validated/orientation-discrimination.png) · [Public transport chart](Images/validated/public-transport.png)

## Original 3D graph

The original R analysis rendered this interactive `rgl` plot for the Czech Republic. The saved image shows unweighted averages of published subgroup percentages by survey question and response.

![Original 3D plot of Czech Republic survey responses](Images/Q10%20in%20daily%20life%20activities%20which%20is%20the%20most%20comfortably%20%20living%20country%20.png)

[Original 3D plotting code](https://github.com/Majeedraheem/LGBT-Discrimination-In-Europe-Analysis-/blob/6877e0e5e75502c530028b36ac8cea12a035dab7/LGBT_last_V.R#L254-L267) · [Original 3D healthcare pie chart](Images/Healthcare_access.png)

The healthcare pie chart shows shares of summary rows. Use the validated healthcare chart above to interpret responses.
