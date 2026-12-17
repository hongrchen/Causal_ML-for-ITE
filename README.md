# Causal_ML-for-ITE

## Title

Machine Learning Methods for Estimating Personalized Treatment Effects — Insights on validity from two large trials

## Description

Machine learning (ML) methods have the potential to improve precision medicine by estimating personalized treatment effects. However, formal validation of these methods remains limited, leaving their reliability in empirical settings largely uncertain. In this study, we evaluated the internal and external validity of 17 causal heterogeneity ML methods—including metalearners, tree-based methods, and deep learning methods—using data from two large randomized controlled trials: the International Stroke Trial (n = 19 435) and the Chinese Acute Stroke Trial (n = 21 106). We assessed performance using three visual-based metrics and three quantitative metrics. Our analysis found that none of the ML methods consistently demonstrated reliable performance, neither internal nor external. Heterogeneous treatment effects estimated from training data failed to generalize to the test data, even in the absence of distribution shifts. These results raise concerns about the current applicability of ML models in precision medicine and highlight the need for more robust validation techniques to ensure generalizability.

## Data

The individual patient data from IST has been made publicly available by the International Stroke Trial Collaborative Group ([link](https://trialsjournal.biomedcentral.com/articles/10.1186/1745-6215-12-101#Sec8)). And the patient entry and discharge forms from CAST were provided by the University of Oxford upon request. For data privacy reasons, no individual patient data is directly shared in this repository. All datasets and analyses are designed to maintain confidentiality and protect sensitive information.

## Setup

All data cleaning and causal machine learning analyses were conducted using **R** statistical software (version 4.3.3). A detailed session information file, including all package dependencies, is available in `/sessionInfo.txt`.

## File Structure

```
causal_ml-for-ite
 ┣ data_analysis                              # Contains all R scripts for performing the analysis
 ┃ ┣ CVAE                                         # Validation of CVAE model
 ┃ ┣ GANITE                                       # Validation of GANITE model
 ┃ ┣ 01_analysis_IST.Rmd                          # Main analysis for IST dataset
 ┃ ┣ 02_complementary_IST.Rmd                     # Complementary analysis for IST dataset
 ┃ ┣ 03_analysis_CAST.Rmd                         # Main analysis for CAST dataset
 ┃ ┣ 04_validation_combine_IST_CAST.Rmd           # Validation of combined IST and CAST dataset
 ┃ ┣ 05_external_validation_IST_CAST_1.Rmd        # External validation 
 ┃ ┣ 06_external_validation_IST_CAST_2.Rmd        # Additional external validation 
 ┃ ┣ 07_simulation.Rmd                            # Simulation study
 ┃ ┣ Simulation_setting_I.RData                   # Simulation Setting I
 ┃ ┗ Simulation_setting_III.RData                 # Simulation Setting III
 ┣ data_cleaning                              # Contains R scripts for cleaning and preprocessing data
 ┃ ┣ data_process_IST.Rmd                      # Data cleaning for IST dataset
 ┃ ┗ data_process_CAST.Rmd                     # Data cleaning for CAST dataset
 ┣ Processed Data                             # Processed data files ready for analysis
 ┣ Results                                    # Contains output and results from analysis
 ┣ utils                                      # Helper functions for the analysis
 ┃ ┣ helpers_1.R
 ┃ ┣ helpers_2.R
 ┃ ┣ helpers_3.R
 ┃ ┣ helpers_4.R
 ┃ ┣ helpers_5.R
 ┃ ┣ helpers_6.R
 ┃ ┣ helpers_7.R
 ┃ ┣ helpers_8.R
 ┃ ┣ helpers_9.R
 ┃ ┗ helpers_10.R
 ┣ LICENSE                                    # License file for the project
 ┣ README.md                                  # Project overview and instructions
 ┗ sessionInfo.txt                            # Session information including package dependencies
```

## Support

If you have any questions or need assistance, feel free to reach out to us at [hongruyu.chen@uzh.ch](mailto:hongruyu.chen@uzh.ch). We're happy to help with any issues or clarifications regarding the project.

## Acknowledgement

- R Core Team (2024). _R: A Language and Environment for Statistical Computing_. R Foundation for Statistical Computing, Vienna, Austria. [https://www.R-project.org/](https://www.R-project.org/).
- We would like to express our sincere gratitude to the CAST project team at the University of Oxford for their invaluable support throughout the development of this project.

## Authors

Hongruyu Chen, Helena Aebersold, Milo Alan Puhan, Miquel Serra-Burriel

Epidemiology, Biostatistics and Prevention Institute, University of Zurich

Zurich, Switzerland

## Citation

Hongruyu Chen, Helena Aebersold, Milo Alan Puhan, Miquel Serra-Burriel, Machine learning methods for estimating personalized treatment effects—insights on validity from two large trials, *American Journal of Epidemiology* , Volume 195, Issue 8, August 2026, Pages 2263–2272, [https://doi.org/10.1093/aje/kwag065](https://doi.org/10.1093/aje/kwag065)

## License

This project is licensed under the [MIT License](https://opensource.org/licenses/MIT) - see the [LICENSE](LICENSE) file for details.
