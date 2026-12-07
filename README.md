# TFG FY2025 Financial Statement Audit Analytics

An applied financial statement analytics project using The Foschini Group Limited's published audited consolidated annual financial statements for the year ended 31 March 2025.

## Project overview

This project explores how data analysis and visualisation can support an auditor's understanding of financial statements and help identify areas that may warrant further audit investigation.

The work combines financial statement extraction and analysis in **R** with dashboard development in **Tableau**.

## Analysis areas

- **Financial position comparison:** comparison of selected statement of financial position balances across reporting periods.
- **Key financial ratios:** calculation and interpretation of selected financial ratios.
- **White Stuff acquisition:** analysis of the acquisition purchase price allocation.
- **TFG London impairment assumptions:** comparison of selected valuation assumptions for FY2024 and FY2025.
- **Impairment sensitivity:** examination of how changes in valuation assumptions affect impairment valuation outcomes.

## Tools

- R
- `pdftools` for extracting text from PDF financial statements
- Tableau for interactive visual analysis and dashboard presentation

## Repository structure

```text
.
├── R/                 # R scripts for extraction, cleaning and analysis
├── data/
│   ├── raw/           # Source files (not committed unless redistribution is permitted)
│   └── processed/     # Derived datasets used in analysis
├── tableau/           # Packaged Tableau workbook and dashboard screenshots
├── report/            # Written project report and supporting documentation
└── README.md
```

## Data and reproducibility

The analysis is based on publicly available company reporting. The original annual financial statements should be obtained from the company's official investor-relations or reporting website.

Raw PDFs and other source materials are not included by default. Before adding any source document, check its copyright and redistribution terms. Do not upload confidential, personal, licensed, or otherwise restricted data.

The R scripts, processed data, workbook and report will be added as they are prepared and checked. Exact calculations, reporting-period definitions, source page references and findings should be documented alongside the relevant analysis.

## Important limitations

This is an educational and portfolio project, not an audit opinion or assurance engagement. Analytical results are indicators for further investigation, not evidence of fraud or material misstatement. Conclusions require appropriate audit evidence, supporting accounting records and professional judgement.

## Project status

Repository setup in progress. Analysis assets and documentation will be added after verification.
