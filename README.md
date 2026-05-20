# Fusing-direct-and-indirect-electrocaloric-measurements

Data and codes related with the article "Fusing direct and indirect measurements through multi-fidelity learning for accelerated electrocaloric materials discovery".

## Requirements
- R 4.4.1

## Project Structure

This project implements a resampling-based approach for quantifying sample or source specific uncertainties of material properties, with a focus on ferroelectrics. The resulting uncertainties are embedded into a Kriging surrogate model, enabling adaptive weighting of data according to reliability, supporting seperately treating multi-source data.
Since the code for the four properties (corresponding to four folders) is very similar, we recommend referring to the R script in any folder to understand the code structure and how to apply this method to other multi-source materials data.
