# ---
# jupyter:
#   jupytext:
#     text_representation:
#       extension: .py
#       format_name: light
#       format_version: '1.5'
#   kernelspec:
#     display_name: kurs-metode-validere2
#     language: python
#     name: kurs-metode-validere2
# ---

# +
# Dette er et program for å lage fil om brannvern

import pandas as pd
import requests
from pyjstat import pyjstat
from klass import get_classification

# Statistikkbanktabell
URL = "https://data.ssb.no/api/v0/no/table/12058"

# Variabler som skal hentes
VARIABLES = [
    "KOSboligbranner0000",
    "KOSutrykningerto0000",
    "KOSpiper0000",
    "KOSpiperfeiet0000",
    "KOSaarsverkialtp0000",
    "KOSBDUtot0000",
]

# Korte navn til bruk i datasettet
KORTE_NAVN = {
    "Antall boligbranner (antall)": "boligbrann",
    "Antall utrykninger  (antall)": "utrykning",
    "Antall piper  (antall)": "piper",
    "Antall piper feiet  (antall)": "piper_feiet",
    "Årsverk i brann- og ulykkesvern per 1000 innbyggere (årsverk)": "arsverk",
    "Brutto driftsutgifter til funksjon 338, 339, konsern (1000 kr)": "brutto_drift",
}

# API-spørring
query = {
    "query": [
        {
            "code": "ContentsCode",
            "selection": {
                "filter": "item",
                "values": VARIABLES
            }
        },
        {
            "code": "Tid",
            "selection": {
                "filter": "item",
                "values": ["2024", "2025"]
            }
        }
    ],
    "response": {
        "format": "json-stat2"
    }
}

# Hent metadata
metadata = requests.get(URL).json()

region_var = next(
    var for var in metadata["variables"]
    if var["code"] == "KOKkommuneregion0000"
)

kommuneinfo = pd.DataFrame({
    "kommunenr": region_var["values"],
    "region": region_var["valueTexts"]
})

# Hent data
response = requests.post(URL, json=query)

dataset = pyjstat.Dataset.read(response.text)
df = dataset.write("dataframe")

# Legg på kommunenummer
df = df.merge(kommuneinfo, on="region", how="left")

# Korte variabelnavn
df["variabel_kort"] = df["statistikkvariabel"].map(KORTE_NAVN)

# Behold kun gyldige kommuner
gyldige_kommuner = (
    get_classification(131)
    .get_codes()
    .data["code"]
    .tolist()
)

df = df[df["kommunenr"].isin(gyldige_kommuner)]

# Langt format -> bredt format
brann = df.pivot_table(
    index="kommunenr",
    columns=["variabel_kort", "år"],
    values="value",
    aggfunc="first"
)

# Gi kolonnene enklere navn
brann.columns = [
    f"{variabel}_{aar}"
    for variabel, aar in brann.columns
]

brann = brann.reset_index()

# Heltallsvariabler
heltall_kolonner = [
    "boligbrann_2024",
    "boligbrann_2025",
    "brutto_drift_2024",
    "brutto_drift_2025",
    "piper_2024",
    "piper_2025",
    "piper_feiet_2024",
    "piper_feiet_2025",
    "utrykning_2024",
    "utrykning_2025",
]

brann[heltall_kolonner] = brann[heltall_kolonner].astype("Int64")

# brann.to_parquet( "../../data/brannvern_kommuner_2024_2025.parquet", index=False)

brann.head()
# -


