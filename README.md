# CDOH-policy-implementation

**Assessing the association between _Corporate Financial Influence_ and implementation of policies to tackle commercial determinants of non-communicable diseases: a cross-sectional analysis of 172 countries**

Luke Allen, Simon Wigley, and Hampus Holmer  
[_Social Science & Medicine_, 297, 114825 (2022)](https://doi.org/10.1016/j.socscimed.2022.114825)

This directory contains the datasets, Stata replication code, and online appendix for the article above.

**Last updated:** 25 January 2022

## Repository Contents

| File | Format | Description |
| --- | --- | --- |
| `SSM_Online_Appendix.pdf` | `.pdf` | Online appendix (supplementary tables, methodological notes, and sensitivity analyses). |
| `cfii_inputs_panel.dta` | `.dta` | Panel data inputs for the _Corporate Financial Influence Index_ (CFII). |
| `cfii_sem_code.do` | `.do` | Stata code to construct the CFII via structural equation modeling (SEM) latent factor analysis. |
| `cfii_sem_results.xls` | `.xls` | Compiled _Corporate Financial Influence Index_ (CFII) results workbook. |
| `comm_imp_panel.dta` | `.dta` | Panel data for the policy-implementation regression models. |
| `comm_imp_code.do` | `.do` | Stata code to reproduce all regression models and reported estimates. |
| `LICENSE` | — | Creative Commons Attribution 4.0 International (CC BY 4.0) license. |[cite: 7]

## Replication Notes

- Run `cfii_sem_code.do` first to generate the index inputs before executing `comm_imp_code.do`, and update working-directory paths at the top of each `.do` file as needed.
- See `SSM_Online_Appendix.pdf` for supplementary documentation alongside the main article.

## License & Citation

This repository is licensed under **Creative Commons Attribution 4.0 International (CC BY 4.0)** (see `LICENSE`), matching the open-access license of the published article; unrestricted use, distribution, and reproduction in any medium are permitted provided the original article below is properly cited[cite: 7].

```bibtex
@article{allen2022assessing,
  title   = {Assessing the association between Corporate Financial Influence and implementation of policies to tackle commercial determinants of non-communicable diseases: a cross-sectional analysis of 172 countries},
  author  = {Allen, Luke and Wigley, Simon and Holmer, Hampus},
  journal = {Social Science & Medicine},
  volume  = {297},
  pages   = {114825},
  year    = {2022},
  doi     = {10.1016/j.socscimed.2022.114825}
}
```
