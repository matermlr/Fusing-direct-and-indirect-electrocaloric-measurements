# Fusing-direct-and-indirect-electrocaloric-measurements

Data and codes associated with the article "Fusing direct and indirect measurements through multi-fidelity learning for accelerated electrocaloric materials discovery".
This repository contains the datasets and R scripts used for multi-fidelity modeling, active learning, and experimental validation in the discovery of low-temperature electrocaloric materials.

## Requirements
- R 4.4.1
  Before running the scripts, please make sure that:
  1. R is installed
  2. The required R packages used in the scripts are available in your local environment

## Overview

Electrocaloric (EC) materials research often involves two types of data:

- **Direct measurements**, which are more reliable but scarce.
- **Indirect measurements**, which are more abundant but may contain systematic bias.

This repository provides the data and code used to integrate these two fidelity levels through a multi-fidelity learning framework (co-kriging) and to guide the discovery of new EC materials with promising low-temperature performance.

## Repository contents

### R scripts

- **`ECEMFK_6_main.R`**  
  Main script for multi-fidelity modeling and prediction.

- **`ECEMFAL_6_main.R`**  
  Main script for the active learning / candidate selection procedure.

- **`ECEMFK_6_function.R`**  
  Functions used by the modeling and active learning workflow.

### Data files

- **`Literature data Direct.xlsx`**  
  Literature dataset of direct electrocaloric measurements.

- **`Literature data Indirect.xlsx`**  
  Literature dataset of indirect electrocaloric measurements.

- **`New composition for validation.xlsx`**  
  Newly synthesized compositions used for experimental validation.

- **`Selected materials during active learning.xlsx`**  
  Candidate materials selected during the multi-objective active learning process.

### Other files

- **`LICENSE`**  
  Repository license.

- **`README.md`**  
  Project description and usage notes.

## Data description

The datasets include literature-derived electrocaloric data and own measured validation compositions used in this work. Depending on the file, entries may include:

- material composition
- processing parameters
- measurement conditions
- electrocaloric response values
- referenced literature information

Please refer to the corresponding worksheet names and column headers in each Excel file for detailed variable definitions.

## Suggested workflow

A typical workflow is:

1. Prepare the direct and indirect datasets  
   (`Literature data Direct.xlsx` and `Literature data Indirect.xlsx`)

2. Load auxiliary functions automatically through  
   `ECEMFK_6_function.R`

3. Run the modeling script  
   `ECEMFK_6_main.R`

4. Compare the selected candidates with  
   `Selected materials during active learning.xlsx`

5. Run the active learning script for candidate selection  
   `ECEMFAL_6_main.R`

6. Check the experimentally validated compositions in  
   `New composition for validation.xlsx`

## Notes

- This repository is intended to support the results reported in the associated article.
- If you adapt the code for new datasets, please check the input file paths, sheet names, and variable names before running the scripts.

## Citation

If you use this repository, please cite the associated article:

> Bo Wang, Pengfei Dang, Yuan Tian, Zhengwang He, Wei Gu, Lixue Zhang, Turab Lookman, Yumei Zhou, Xiangdong Ding, Jun Sun, Dezhen Xue*,  
> *Fusing direct and indirect measurements through multi-fidelity learning for accelerated electrocaloric materials discovery*,  
> journal information to be added after publication.

You may also cite this repository if appropriate.

## License

This repository is released under the terms of the license provided in the `LICENSE` file.

## Contact

For questions regarding the data, code, or associated article, please contact the repository maintainer.
wb4356@stu.xjtu.edu.cn
---
This repository is intended for research transparency and reproducibility.
