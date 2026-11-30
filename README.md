# Same Age, Different Vocabularies

I’m sharing the [paper](paper.pdf) and analysis code here so others can read the project and run the analysis.

**Question and method.** How much does spoken vocabulary differ between 18 and 24 months, and how much does it vary among children of the same age? I compared the median and spread of caregiver-reported word counts.

**Data.** The included CSV is a subset of 1,461 American English vocabulary checklists from Wordbank (Frank et al., 2017), using norming data from Virginia A. Marchman and colleagues. [Source data](https://github.com/langcog/wordbank-book/blob/f530cc1bc884201d29fb4fdee09409f4c45a1578/data/_common/admins.feather) · [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

**Run the code.** In R, install `quantreg`, `ggplot2`, `patchwork`, and `jsonlite`. Then run these commands from the project folder.

```sh
Rscript code/1_analysis.R
Rscript code/2_figures.R
```

The code is available under the [MIT License](LICENSE).
