import requests
from bs4 import BeautifulSoup
import pandas as pd
import time

base_url = "https://data.ers.usda.gov"
report_url = "https://data.ers.usda.gov/reports.aspx?ID=4038"

# Step 1: Get the main page and extract state links
res = requests.get(report_url)
soup = BeautifulSoup(res.content, "html.parser")

# Find all state-specific links (they usually have 'StateFIPS' or 'StateAbbr' in query params)
state_links = []
for a in soup.find_all("a", href=True):
    if "StateFIPS=" in a["href"]:
        state_links.append(base_url + a["href"])

# Optional: Remove duplicates
state_links = list(set(state_links))

# Step 2: Loop through each state link and extract the county table
all_data = []

for link in state_links:
    print(f"Processing {link}")
    state_res = requests.get(link)
    state_soup = BeautifulSoup(state_res.content, "html.parser")

    # Find the table
    table = state_soup.find("table", {"class": "ersTable"})
    if table is None:
        continue

    df = pd.read_html(str(table))[0]
    
    # Add a state identifier
    state_name = state_soup.find("span", {"id": "lblTitle"}).text.strip().split(":")[1].strip()
    df["State"] = state_name

    all_data.append(df)

    # Be polite to the server
    time.sleep(1)

# Step 3: Combine and save
final_df = pd.concat(all_data, ignore_index=True)
final_df.to_csv("county_level_poverty_data.csv", index=False)
