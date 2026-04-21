# Visual Analysis Summary

## Purpose

This file explains the survival analysis visualizations in plain language. The goal is to help a reader understand what each chart is showing without needing a technical background in R or survival analysis.

## Overview

The visualizations show how patients in the SUPPORT2 sample are distributed across age, sex, disease group, and survival outcomes. They also show how survival changes over time and which factors appear to be linked to a higher or lower risk of death.

## Age Distribution

The age distribution chart shows how patient ages are spread across the dataset. This helps confirm whether the sample is centered around older adults, younger adults, or a broad mix of both. If most patients fall into older age ranges, age may play an important role in survival outcomes.

## Survival Time Distribution

The survival time distribution chart shows how long patients remained in the study before death or censoring. This gives a basic view of whether most patients had shorter follow up periods or longer survival periods. It helps set context before running formal survival models.

## Event Distribution

The event distribution chart compares patients who died with those who were censored. In plain terms, censored means the patient did not have a recorded death event during the observation period. This chart gives a quick view of outcome balance in the dataset.

## Sex Distribution

The sex distribution chart shows the number of male and female patients in the sample. This helps confirm whether the dataset is balanced or weighted more heavily toward one group.

## Disease Group Distribution

The disease group chart shows how patients are spread across the primary diagnosis categories. This is important because survival often differs across disease types, and imbalance across groups can shape the overall results.

## Survival Time by Sex

The survival time by sex chart compares how long patients survived across male and female groups. This chart gives an early visual check for possible differences before formal survival testing is applied.

## Age vs Survival Time

The age versus survival time chart shows whether there is any visible relationship between age and survival time. This helps identify whether older age appears to be associated with shorter survival, longer survival, or no clear pattern.

## Overall Kaplan Meier Curve

The overall Kaplan Meier curve is one of the most important visuals in the project. It shows the probability of survival over time for the full sample. The curve drops as death events occur. A steeper decline suggests survival is falling more quickly during that period.

## Kaplan Meier Curve by Sex

The Kaplan Meier curve by sex compares survival patterns between male and female patients. If one line stays above the other for much of the timeline, that group appears to have better survival during the study period. The p value helps show whether the difference is likely meaningful.

## Cox Hazard Ratio Plot

The Cox hazard ratio plot shows which variables are associated with higher or lower risk of death after accounting for the other factors in the model.

A hazard ratio above 1 suggests higher risk.
A hazard ratio below 1 suggests lower risk.
A hazard ratio near 1 suggests little or no clear effect.

This plot is useful because it moves the analysis from description to explanation. It helps identify which factors matter most in the model.

## Plain Language Takeaway

These visuals work together as a complete story.

The early charts describe who is in the dataset.
The survival curves show how outcomes change over time.
The hazard ratio plot shows which patient characteristics are most strongly linked to risk.

Together, they provide a clear and practical survival analysis workflow that can support reporting, dashboard design, and future model improvement.

## Next Step

This file should be updated once the charts are reviewed directly in RStudio so that the language reflects the actual patterns seen in the figures rather than only the purpose of each visualization.