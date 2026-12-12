# Did Generative AI Steal Traffic from Reference Knowledge? A Causal Evaluation of Post-ChatGPT Wikipedia Pageviews

## Executive Summary & Key Findings
Using **710 article-months** of official traffic data (`2020–2025`) from the **Wikimedia REST API**, this investigation applies a **Two-Way Fixed Effects Log Difference-in-Differences (Log-DiD)** and **Event Study** framework to measure how generative AI reshaped online information consumption:
- **-43.8% Net Traffic Erosion:** Following the November 2022 release of ChatGPT, monthly pageviews for AI-substitutable reference topics (*Python, JavaScript, Photosynthesis, World War II, Inflation*) fell by **43.79%** (`log estimate = -0.576, p < 0.0001`) relative to live news and culture pages (*BBC News, Premier League, UEFA Champions League, Taylor Swift, Weather*).
- **Placebo Validation:** A placebo test set in June 2021 (18 months prior to ChatGPT) shows no statistically significant divergence (`p = 0.301`), confirming parallel pre-treatment trends.
- **Journalistic Implication:** While encyclopedic and coding reference portals face severe traffic substitution from LLMs, live journalism, real-time events, and cultural coverage remain resilient.

## Visual Evidence
### 1. AI-Substitutable Knowledge vs. Live News & Culture (2020–2025)
![Main Traffic Chart](visuals/01_ai_wikipedia_traffic_main.png)
### 2. Quarterly Event Study Estimates
![Event Study](visuals/02_ai_event_study_quarters.png)
### 3. Article-Level Traffic Shift (2024–2025 vs. Pre-ChatGPT)
![Article Shift](visuals/03_article_level_traffic_shift.png)

## Methodology
$$\ln(\text{Views}_{it}) = \alpha_i + \lambda_t + \beta (\text{AISubstitutable}_i \times \text{PostChatGPT}_t) + \epsilon_{it}$$