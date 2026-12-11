# SkyScanner AI – Aviation Analytics & Big Data Platform

This project contains R scripts for analyzing flight activity data and performing various data processing tasks using MapReduce and Apriori algorithms.

## Project Structure

- `Customer Flight Activity.csv`: Input dataset containing customer flight activity data
- `frequent_items.r`: R script for running Apriori algorithm on flight activity data
- `machine_learning.r`: Machine learning analysis script
- `mapper.R`: MapReduce mapper implementation
- `reducer.R`: MapReduce reducer implementation
- `similar_sets.r`: Script for finding similar item sets
- `ntsb.csv`: NTSB aviation accident dataset
- `updated_air_crash_data.csv`: Updated air crash dataset
- `input/`: Directory containing input files
- `output/`: Directory for storing output files
- `output_freq/`: Directory for frequency analysis outputs

## Prerequisites

- R (version 4.0 or higher)
- Required R packages:
  - dplyr
  - ggplot2
  - reshape2
  - arules
  - arulesViz
  - igraph
  - Matrix

## Installation

1. Install R from [CRAN](https://cran.r-project.org/)
2. Install required R packages by running:
   ```R
   install.packages(c("dplyr", "ggplot2", "reshape2", "arules", "arulesViz", "igraph", "Matrix"))
   ```

## Usage

### 1. Frequent Itemset Mining with Apriori

```bash
Rscript frequent_items.r
```

This script will:
- Process the Customer Flight Activity data
- Generate frequent itemsets
- Create visualizations in the `output/` directory

### 2. Finding Similar Sets

```bash
Rscript similar_sets.r
```
### 3. Finding Similar Sets
Requirements
* Hadoop 3.3.x installed

* Java 8 installed

* R + Rscript installed

* mapper.cmd, reducer.cmd, mapper.R, reducer.R placed inside the project folder

Run the Progam
system('hadoop jar C:/hadoop/share/hadoop/tools/lib/hadoop-streaming-3.3.6.jar -input "C:/Users/thila/Desktop/BigData/input" -output "C:/Users/thila/Desktop/BigData/output" -mapper "C:/Users/thila/Desktop/BigData/mapper.cmd" -reducer "C:/Users/thila/Desktop/BigData/reducer.cmd"', intern = TRUE)

To view the Output
result <- read.table("C:/Users/thila/Desktop/BigData/output/part-00000",
                     sep="\t",
                     header=FALSE,
                     stringsAsFactors=FALSE)
print(result)


Expected Output
loss of control    118
engine power loss   42
pilot failed         63


### 4. Machine Learning Analysis

```bash
Rscript machine_learning.r
```

This script performs various machine learning analyses on the flight data.


## Input Data

Place your input files in the `input/` directory. The main data files should be:
- `Customer Flight Activity.csv` for frequent itemset mining
- Text files for MapReduce processing

## Output

- Processed results will be saved in the `output/` directory
- Visualizations will be generated as PDF/PNG files in the output directory
- MapReduce output will be written to `output.txt` in the project root

## Notes

- Ensure you have sufficient memory to process large datasets
- The MapReduce implementation is designed for educational purposes and may not be optimized for production use
- For large datasets, consider using distributed computing frameworks like Hadoop or Spark

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.
