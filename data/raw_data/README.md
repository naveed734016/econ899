# Raw data folder

This folder contains all the raw data.

- IPL match data has been obtained from OddsPortal, the data folder includes 
the relevant Mumbai Indians match data in this folder. To collect raw IPL match
data, one has to obtain IPL match records for each season individually from the
OddsPortal website.
- Indian Judicial eCourts data has been obtained from 
https://www.devdatalab.org/judicial-data, you can download the raw public data
from the website under the data section. Due to the large size of the files, 
the replication package does not come with the raw files downloaded.
- To run a full replication using raw data, you must download the raw files from the website,
extract them and save them in this folder in the name "Indian Judicial eCourts Data",
the raw file will come with zips that you must extract in separate csv and dta format.
Extract the csv files inside the csv subfolder.
-The main files you need to extract are, "acts_sections", "cases", "judges_clean", "keys".
- Adjust the local directories inside the code files, for the codes to run.



