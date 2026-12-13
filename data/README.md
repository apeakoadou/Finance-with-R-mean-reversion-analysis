# Data

The analysis expects one file: `data/germany.csv`

It is a Refinitiv Eikon Datastream export with:
- **Rows:** years 2008–2022 (first column = year)
- **Columns:** one per company, `<COMPANY NAME> - RETURN ON INVESTED CAPITAL`, values in %
- **Universe:** German equities listed on Xetra, traded in EUR, excluding banks, chemicals and financial services

The raw file is not included in this repository because Refinitiv data is licensed and may not be redistributed.
Anyone with Datastream access (many universities provide it) can recreate it with the specification above.
