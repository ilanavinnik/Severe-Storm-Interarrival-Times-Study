# Modeling the Inter-Arrival Time Between Severe Storms in the United States Using Finite Mixtures
**Author:** Ilana Vinnik  
**Co-Author:** Dr. Tatjana Miljkovic  
**Journal:** *Risks* (2025), Volume 13, Article 19  
**DOI:** [https://doi.org/10.3390/risks13020019](https://doi.org/10.3390/risks13020019)  

---

## 📘 Overview
This repository presents visualizations and supplementary materials from the published article *"Modeling the Inter-Arrival Time Between Severe Storms in the United States Using Finite Mixtures"* (*Risks*, 2025). The study analyzes storm inter-arrival times to evaluate the validity of the exponential distribution assumption in the context of a Poisson process.

---

## 🧠 Methodology
- Modeled severe storm inter-arrival times (1980–2024) using **finite mixture models**.  
- Compared multiple probability distributions (Weibull, Gamma, Lognormal, Gumbel, Rayleigh, and Generalized Pareto).  
- Performed **Chi-square** and **Anderson–Darling** goodness-of-fit tests.  
- Applied **Maximum Likelihood Estimation (MLE)** and **bootstrapping** for parameter stability.  

---

## 📊 Key Insights
- The exponential model was insufficient to describe storm spacing behavior.  
- Finite mixture models captured underlying variability across storm regimes.  
- Findings enhance understanding of extreme weather event timing for disaster risk reduction and policy development.  

---

## 🧩 Tools
R • fitdistrplus • extraDistr • evd • agop • ggplot2 • tidyr • dplyr • boot  

---

## 🖼️ Visuals
This repository includes visualizations from the study, such as:
- Distribution fits for storm inter-arrival times  
- Histogram overlays by disaster type  
- Goodness-of-fit comparison charts  

---

## 🏷️ Citation
Vinnik, I., & Miljkovic, T. (2025). *Modeling the Inter-Arrival Time Between Severe Storms in the United States Using Finite Mixtures.*  
*Risks*, 13(2), 19. [https://doi.org/10.3390/risks13020019](https://doi.org/10.3390/risks13020019)
