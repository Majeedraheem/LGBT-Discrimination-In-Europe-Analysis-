# LGBT Discrimination in Europe | Survey Analysis in R

I built an R analysis and presentation using published results from the **2012 FRA survey of 93,079 respondents**. I compared reported discrimination, healthcare access, openness in public settings, and incident locations across countries and subgroups. The project shows how to identify where a follow-up investigation is warranted and how to check each survey comparison.

[Corrected presentation](Presentation_Validated.pptx) · [Browse all 12 charts](Images/validated/) · [Run the R analysis](#reproduce-the-charts)

## Public transport finding

**83%** in the lesbian subgroup in Croatia selected public transport as a place where they avoided being open for fear of assault, threats, or harassment, compared with **53%** in Austria.

| Country | Lesbian subgroup | Gay subgroup |
| --- | ---: | ---: |
| Austria | 53% | 74% |
| Croatia | 83% | 89% |

Source: Question `e3`, answer `Public transport`, in the [analysis CSV](LGBT_ALL_1.csv). The percentages answer a specific survey question about openness.

![Public transport responses by country and subgroup](Images/validated/public-transport.png)

## Verified findings from the presentation

| Topic | Finding supported by the supplied tables |
| --- | --- |
| Sample composition | The sample-size table records 93,079 respondents. Subgroup counts describe the survey sample. |
| Gender and sexual-orientation discrimination | The graphics include all 135 published country–subgroup “Yes” values for each question. The comparisons are descriptive and do not yield an overall country ranking. |
| Location of last reported incident | Among published values for the gay subgroup, home versus street, square, or another public place was 10% versus 34% in the Czech Republic, 10% versus 34% in Finland, 15% versus 41% in Ireland, and 4% versus 69% in Latvia. These are responses about the last incident, with a different response base from overall incident prevalence. |
| Healthcare access | For Austria, difficulty gaining access was reported by 2% in each of the lesbian and gay subgroups and 8% in the transgender subgroup. These are country–subgroup percentages for one answer. |
| Public figures | In Cyprus, 74% in the gay subgroup strongly agreed that public figures speaking in support would help them feel more comfortable. This question is distinct from whether respondents perceived public figures as open about being LGBT. |
| Daily life in the Czech Republic | The 3D chart shows published subgroup percentages by setting and answer. For school or university personnel, “Yes” values ranged from 15% to 23% across the five subgroups. |

[Incident locations](Images/validated/incident-locations.png) · [Home vs. public place](Images/validated/incident-home-public.png) · [Public-figure openness](Images/validated/public-figures-openness.png) · [Public-figure support](Images/validated/public-figures-support.png) · [Subgroup composition by country](Images/validated/subgroups-by-country.png)

## How to read the 3D graph

The two horizontal axes show the **setting** and **answer**. The height shows the published **percentage**, and the color identifies the **subgroup**. For example, find *School/university* and *Yes* in the axis key to see the five subgroup values, which range from **15% to 23%**.

![Regenerated Czech Republic 3D graph](Images/validated/czech-daily-life-3d.png)

## How I verified it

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

## What action this supports

For policy or service decisions, start with the exact question, check its eligible response base and subgroup sample size, and verify whether newer survey waves show similar patterns.

## Reproduce the charts

From the repository root, run `Rscript LGBT_last_V.R`. The script requires base R with PNG support. It writes to [Images/validated](Images/validated). In the response charts, each point is a published country–subgroup percentage. The boxes describe their distribution across the included countries.

![Respondent counts by subgroup](Images/validated/respondent-counts.png)

![Published percentages reporting difficulty accessing healthcare](Images/validated/healthcare-access.png)

[Respondent counts by country](Images/validated/respondents-by-country.png) · [Gender discrimination chart](Images/validated/gender-discrimination.png) · [Sexual orientation discrimination chart](Images/validated/orientation-discrimination.png) · [Public transport chart](Images/validated/public-transport.png)

## Original findings and report

The original project explored reported discrimination, healthcare access, openness in public settings, and where respondents said their last incident happened.

[Read the original findings](https://github.com/Majeedraheem/LGBT-Discrimination-In-Europe-Analysis-/blob/6877e0e5e75502c530028b36ac8cea12a035dab7/README.md#insights) · [Open the full analysis report](LGBT%20Analysis%20Report.docx) · [Browse the 21 original images](Images/)

The original findings are included for reference. Some original charts count summary rows, and broad country rankings exceed what this survey can establish. The verified findings are listed above.

## Original 3D graph

The original R analysis rendered this interactive `rgl` plot for the Czech Republic. The saved image shows unweighted averages of published subgroup percentages by survey question and response.

![Original 3D plot of Czech Republic survey responses](Images/Q10%20in%20daily%20life%20activities%20which%20is%20the%20most%20comfortably%20%20living%20country%20.png)

[Original 3D plotting code](https://github.com/Majeedraheem/LGBT-Discrimination-In-Europe-Analysis-/blob/6877e0e5e75502c530028b36ac8cea12a035dab7/LGBT_last_V.R#L254-L267) · [Original 3D healthcare pie chart](Images/Healthcare_access.png)

The healthcare pie chart shows shares of summary rows. The verified healthcare results are listed above.

