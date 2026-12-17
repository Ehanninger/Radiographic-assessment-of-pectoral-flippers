# Radiographic assessment of pectoral flippers

This repository currently contains R code supporting analyses of radiographic pectoral flipper ossification in common dolphins (*Delphinus delphis*). The code was developed to support probabilistic inference of sexual maturity and comparative evaluation of radiographic ossification frameworks.

## Scope and associated publications

The datasets and R scripts in this repository accompany three related publications addressing complementary aspects of radiographic skeletal assessment in common dolphins (*Delphinus delphis*).

### 1. Cross-species applicability of a bone-ageing method in delphinids

Hanninger, E.M.F., Barratclough, A., Betty, E.L., Dittmer, K., Saltré, F., Perrott, M.R., Bowler, J., Peters, K.J. & Stockin, K.A. (2026). Cross-species applicability of a bone-ageing method in delphinids. *Royal Society Open Science*, 13(3), 252005.

https://doi.org/10.1098/rsos.252005

- Inter-observer error: potential observer-related bias was assessed using generalised linear mixed-effects models (GLMMs; lme4 package) on a subset of 40 radiographs independently scored by two observers.
- Correlation with age: relationships between ossification scores and dental age were evaluated using Spearman’s rank correlation (ρ), analysed separately for males and females.
- Precedence matrix analysis: pairwise comparisons among bones were used to determine the typical developmental order of ossification and to visualise sex- and side-specific variation.

The associated dataset and code are also available through Dryad: https://doi.org/10.5061/dryad.8931zcs4t

### 2. Radiographic assessment of bone maturation: A tool to estimate sexual maturity in common dolphins (*Delphinus delphis*)?

Hanninger, E.M.F., Barratclough, A., Betty, E.L., Anderson, M.J., Perrott, M.R., Bowler, J., Palmer, E.I., Peters, K.J. & Stockin, K.A. (2026). Radiographic assessment of bone maturation: A tool to estimate sexual maturity in common dolphins (*Delphinus delphis*)? *Marine Mammal Science*, 42(3), e70175.

https://doi.org/10.1111/mms.70175

- Bayesian logistic regression using a hierarchical ordinal (HOF-style) parameterisation to estimate the probability of sexual maturity from radiographic bone maturation scores.
- Canonical analysis of principal coordinates (CAP) to evaluate discrimination between sexually immature and mature individuals.
- Leave-one-out classification to assess model performance.

### 3. Radiographic assessment of bone maturation as a tool for age estimation in common dolphins (*Delphinus delphis*)

Hanninger, E.M.F., Barratclough, A., Betty, E.L., Anderson, M.J., Perrott, M.R., Bowler, J., Palmer, E.I., Peters, K.J. & Stockin, K.A. (2027). Radiographic assessment of bone maturation as a tool for age estimation in common dolphins (*Delphinus delphis*). *Marine Biology*, 174, 9.

https://doi.org/10.1007/s00227-026-04973-9

- Development of sex-specific radiographic age estimation models based on pectoral flipper bone maturation.
- Calibration and validation of radiographic age estimates against dental growth layer group (GLG) ages.
- Evaluation of age estimation accuracy and model performance.
- Comparison of radiographic age estimates with estimates obtained using a species-specific epigenetic clock.


## Repository contents

The repository currently includes:
- R scripts for data processing, statistical modelling, and figure generation  


## Contact

For questions regarding the code or its use, please contact:  
Eva-Maria F. Hanninger
E.hanninger@massey.ac.nz
