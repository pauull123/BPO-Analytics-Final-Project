# BPO Analytics Final Project

**Project Title:** Industry Statistical Analytics and Predictive Intelligence System for BPO

**Course:** PC25 – R Language with Laboratory  
**Milestone:** Week 17 Final Project

## Project Overview

This project analyzes BPO agent performance using statistical methods and predictive modeling in R. It examines customer satisfaction, agent productivity, average handling time, training programs, work shifts, and quality assurance flags.

A separate historical dataset from the Bangko Sentral ng Pilipinas is used for exploratory time-series analysis of contact-center employment.

## Project Components

- `R/` – R analysis scripts
- `reports/` – R Markdown source and generated report
- `data/` – Datasets and data dictionary
- `outputs/` – Generated tables and visualizations
- `dashboard/` – Shiny dashboard application
- `presentation/` – Project presentation materials

## Tools and Technologies

- R
- RStudio / Google Colab
- R Markdown
- Shiny
- ggplot2
- Statistical and predictive modeling packages

## Important Data Limitations

The agent-level dataset and historical employment dataset are analyzed separately because they have different units of analysis. The historical employment series contains only ten annual observations and should be treated as exploratory context, not a current industry forecast.

The source, sampling method, and sharing permissions of the agent-level dataset must be verified using the original Milestone 2 documentation before public distribution.

## Reproducibility

Refer to the R scripts and R Markdown report for the analysis procedures. Install the required R packages before running the project.