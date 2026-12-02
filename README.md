# ZDAT2002-Group-Presentation

## Project Plan:
[View Project Plan](https://uniofnottm-my.sharepoint.com/:w:/r/personal/psyha12_nottingham_ac_uk/Documents/Year%202%20Group%20Projects/ZDAT2002%20Group%20Presentation%20Plan.docx?d=w097f33abf80e402a91e875969851b601&csf=1&web=1&e=0mb0M9)


## Data

### Data cleaning

The original [.xslx](lookup/dft-road-casualty-statistics-road-safety-open-dataset-data-guide-2025.xlsx) on the [road safety data](https://www.gov.uk/government/statistical-data-sets/road-safety-open-data) website has a duplicate code 23 entry under `casualty_type`.  
Using the 2011_to_2024_conversion tab it maps `Personal Powered Transporter rider` (the duplicate 23) to 33. So we will follow suit to avoid a non deterministic mapping.  
