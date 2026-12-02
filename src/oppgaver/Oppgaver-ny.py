# ---
# jupyter:
#   jupytext:
#     text_representation:
#       extension: .py
#       format_name: percent
#       format_version: '1.3'
#   kernelspec:
#     display_name: kurs-metode-validere2
#     language: python
#     name: kurs-metode-validere2
# ---

# %%
# Hent inn pakker vi skal bruke

# %%
import pandas as pd
import numpy as np
import pandera.pandas as pa
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator
from pandera.pandas import DataFrameModel
from pandera.pandas import Field
from pandera.typing import Series
from pandera import Check
from klass import get_classification
from vaskify import Detect
from sklearn.linear_model import HuberRegressor

# %%

## Hent inn datasett: Brann- og ulykkesvern i norske kommuner

# Datasettet er hentet fra Statistikkbankens tabell 12058: *Brann- og ulykkesvern - grunnlagstall og nøkkeltall*.

# Datasettet inneholder kommunedata for årene 2024 og 2025. Hver rad representerer én kommune, identifisert ved kommunenummer.

# Variablene i datasettet er:

# | Variabel | Beskrivelse |
# |-----------|-------------|
# | kommunenr | Kommunenummer |
# | boligbrann_2024 | Antall boligbranner i 2024 |
# | boligbrann_2025 | Antall boligbranner i 2025 |
# | utrykning_2024 | Antall utrykninger i 2024 |
# | utrykning_2025 | Antall utrykninger i 2025 |
# | piper_2024 | Antall registrerte piper i 2024 |
# | piper_2025 | Antall registrerte piper i 2025 |
# | piper_feiet_2024 | Antall piper feiet i 2024 |
# | piper_feiet_2025 | Antall piper feiet i 2025 |
# | arsverk_2024 | Årsverk i brann- og ulykkesvern per 1000 innbyggere i 2024 |
# | arsverk_2025 | Årsverk i brann- og ulykkesvern per 1000 innbyggere i 2025 |
# | brutto_drift_2024 | Brutto driftsutgifter til funksjon 338 og 339 i 2024 (1000 kroner) |
# | brutto_drift_2025 | Brutto driftsutgifter til funksjon 338 og 339 i 2025 (1000 kroner) |


# %%
# Les inn filen

df = pd.read_parquet(
    "../../data/brannvern_kommuner_2024_2025.parquet"
)



# %%
# Oppgave 1-a: Bli kjent med datasettet
#
# 1. Se på datasettet (head)
#
# 2. Finn ut informasjon om datasettet (info)
#
# 3. Lag beskrivende statistikk for datasettet (describe)

# %%
df.head()

# %%
df.info()

# %%
df.describe()

# %%
# Sette opp logiske kontroller med pakken Pandera

# %%
# Oppgave 1-b: Kontroller at alle kommuner og variable er med i datasettet
#
# Som innledene sjekk blir ofte kontrollert at alle observasjoner og variable er kommet med.
#
# Finn ut fra df.info hvor mange observasjoner og variable som datasettet skal inneholde.
#
# Sett tallene inn i koden under og kjør kontrollen.     


# %%
# Legger til innledene kontroller på antall observasjoner og antall variabler

# Sett inn antall kommuner i datasettet og antall variabler
ant_kom=1
ant_var=1

class ReglerBrann_tot(pa.DataFrameModel):

    @pa.dataframe_check 
    def antall_kommuner(cls, df): 
        return len(df) == ant_kom 
        
    @pa.dataframe_check 
    def antall_variabler(cls, df): 
        return df.shape[1] == ant_var
    
# Kjører kontrollene på datasettet

try: 
    validert_df = ReglerBrann_tot.validate(df, lazy=True) 
    print("Alle kontroller bestått")

except pa.errors.SchemaErrors as e:
    feil = e.failure_cases
    print(feil)

# %%
## Oppgave 1-c: Legg til en ny valideringsregel

# Utvid `ReglerBrann`  som ligger i neste celle med en kontroll for variabelen `brutto_drift_2025`.

# Kontrollen skal:

# 1. Sjekke at variabelen har riktig datatype.
# 2. Sjekke at verdiene ligger innenfor et gyldig verdiområde.
# 3. Velg en øvre grenseverdi som er så lav at minst noen kommuner får feil ved valideringen.

# Kjør deretter valideringen 

# **Tips:** Se på `describe()` for å undersøke nivået på variabelen før du setter grensene.

# %%
# Setter opp regler for hver variabel
#
# Henter gyldig klassifisering av kommuner fra Klass med nummer 131
gyldige_kom = get_classification(131).get_codes().data["code"].tolist()

class ReglerBrann(pa.DataFrameModel):

    kommunenr: Series[str] = Field(nullable=False, unique=True, isin=gyldige_kom )
    boligbrann_2025: Series[int]=Field(nullable=False, ge=0, le=300 )
    arsverk_2025: Series[float]=Field(nullable=False, ge=0, le=2.5 )
    piper_2025: Series[int]=Field(nullable=False)

    @pa.dataframe_check
    def piper_ikke_faerre(cls, df):
        return df["piper_feiet_2025"] <= df["piper_2025"]
 
    @pa.dataframe_check
    def piper_ikke_lik(cls, df):
        return df["piper_2025"] != df["piper_2024"]
 
    @pa.dataframe_check
    def drift_ikke_lik(cls, df):
        return df["brutto_drift_2025"] != df["brutto_drift_2024"]        



# %%
# Kjører kontrollene på datasettet

try: 
    validert_df = ReglerBrann.validate(df, lazy=True) 
    print("Alle kontroller bestått")

except pa.errors.SchemaErrors as e:
    feil = e.failure_cases
    print(feil)

 

# %%
# Ser på dataene som er feil

feilindekser = feil["index"].unique()

df.loc[feilindekser]

# %%
## Oppgave 1-d: Analyser utslag av kontrollene
#
# 1. Hvor mange observasjoner ble slått ut i en kontroll?
#
# 2. Hvor mange feil per variabel?
#
# 3. Hvor mange feil per observasjon?
#
# 4. Hvor mange feil per regel?
#
# Refleksjon
# 5. Er det noen regler/kontroller du vil ha endret etter denne analysen?
#


# %%
regelbrudd = (
    feil[
        ["index", "check"]
    ]
    .drop_duplicates()
)

antall_regelbrudd = len(regelbrudd)

print(f"Antall regelbrudd: {antall_regelbrudd}")


# %%
antall_obs_med_feil = feil["index"].nunique()

print(
    f"Antall observasjoner med minst én feil: "
    f"{antall_obs_med_feil}"
)


# %%
regelbrudd_per_obs = (
    feil[["index", "check"]]
    .drop_duplicates()
    .groupby("index")
    .size()
    .reset_index(name="antall_regelbrudd")
    .merge(
        df[["kommunenr"]],
        left_on="index",
        right_index=True
    )
    .sort_values(
        "antall_regelbrudd",
        ascending=False
    )
)

print(regelbrudd_per_obs)


# %%
feil_per_regel = (
    feil[["index", "check"]]
    .drop_duplicates()
    .groupby("check")
    .size()
    .reset_index(name="antall")
    .sort_values("antall", ascending=False)
)

print(feil_per_regel)

# %% [markdown]
# # Mistenkelige observasjoner


# %%
# Oppgave 2-a: Kvartilmetoden
#
# Kvartilmetoden brukes til å identifisere observasjoner som avviker fra den vanlige sammenhengen mellom to variabler.
#
# Metoden beregner et forventet intervall basert på nedre kvartil (Q1), øvre kvartil (Q3) og kvartilbredden (IQR = Q3 - Q1).
#
# En observasjon markeres som et mulig avvik dersom verdien ligger:
#
# - under Q1 - pkl * IQR
# - over  Q3 + pku * IQR
#
# Parameterne pkl og pku styrer hvor strenge grensene er.
# Lavere verdier gir flere utslag, mens høyere verdier gir færre utslag.
#
# 1. Undersøk sammenhengen mellom årsverk og boligbranner ved hjelp
#    av kvartilmetoden. Kjør metoden, se på observasjonene som blir
#    flagget og lag et plott.
#
# 2. Endre parameterne pkl=2 og pku=2 til verdier du mener gir en
#    bedre balanse mellom antall utslag og relevante avvik.
#
# Refleksjon:
# - Hvilke kommuner blir flagget?
# - Virker utslagene rimelige?
# - Hvordan påvirker valg av pkl og pku antall observasjoner som tas ut?

# %%
det = Detect(df, id_nr = "kommunenr")
resultat = det.quartile_error(x_var = "arsverk_2025", y_var = "boligbrann_2025", pkl=2, pku=2)


# %%
resultat[
    resultat["flag_quartile"]==1
][
    [
    
        "kommunenr",
        "lower_limit",
        "upper_limit",
        "flag_quartile",
        "ranking",
        "ratio",
        "arsverk_2024",
        "arsverk_2025",
        "boligbrann_2024",
        "boligbrann_2025"
    ]
].sort_values(
    "ranking",
    ascending=False
)

# %%
# Lager figur over kvartilmetoden

lower = resultat["lower_limit"].iloc[0]
upper = resultat["upper_limit"].iloc[0]

fig, ax = plt.subplots(figsize=(8, 4)) 
ax.hist( resultat["ratio"], bins=30, color="steelblue", edgecolor="black" )
ax.set_title("Fordeling av ratio=arsverk/boligbrann") 
ax.set_xlabel("Ratio") 
ax.set_ylabel("Antall observasjoner")
ax.axvline( lower, color="red", linestyle="--", linewidth=2, label="Nedre grense" )
ax.axvline( upper, color="red", linestyle="--", linewidth=2, label="Øvre grense" )

# %%
# Alternativ figur

fig, ax = plt.subplots(figsize=(8, 6))
ax.scatter(resultat["ranking"], resultat["ratio"], color="steelblue", alpha=0.7 )
ax.set_title("Ratio mot ranking") 
ax.set_xlabel("Ranking") 
ax.set_ylabel("Ratio")
ax.axhline( lower, color="red", linestyle="--", linewidth=2, label=f"Nedre grense = {lower:.2f}" )
ax.axhline( upper, color="red", linestyle="--", linewidth=2, label=f"Øvre grense = {upper:.2f}" )

# %%
# Oppgave 2-b: HB-metoden
#
# HB-metoden (Hidiroglou-Berthelot) er en mye brukt metode innen statistisk dataeditering for å identifisere observasjoner med
# uvanlige endringer mellom to år eller perioder.
#
# Metoden beregner en endringsrate og kontrollerer denne mot et intervall som tilpasses datamaterialet.
#
# De viktigste parameterne er:
#
# - pc: styrer bredden på kontrollintervallet.
#        Lavere verdi gir flere utslag, høyere verdi gir færre utslag.
#
# - pu: styrer krumningen i kontrollgrensene.
#        Påvirker hvordan grensene varierer for små og store enheter.
#
# - a: beskytter mot ustabile rater når verdiene er små eller nær null.
#
# HB-metoden brukes ofte fordi den tar hensyn til både størrelse og endring, og er derfor godt egnet til å finne mistenkelige
# observasjoner i økonomiske og administrative data.
#
# 1. Bruk HB-metoden til å analysere brutto driftsutgifter.
#    Kjør metoden, undersøk hvilke observasjoner som blir flagget,
#    og lag et plott av resultatet.
#
# 2. Endre parameterne pc=8 og pu=0.75.
#    Finn verdier som etter din vurdering gir en bedre balanse
#    mellom for mange og for få utslag.
#
# Refleksjon:
# - Hvilke kommuner blir flagget av HB-metoden?
# - Skiller utslagene seg fra det du fikk med kvartilmetoden?
# - Hvordan påvirker pc og pu antall observasjoner som blir tatt ut?
# - Hvilke fordeler har HB-metoden sammenlignet med en enkel prosentvis endringskontroll?

# %%
resultat_HB = det.hb(y_var = ["brutto_drift_2025", "brutto_drift_2024"], pc = 8, pu = 0.75, pa = 0.05)
#resultat_HB.head()

# %%
# Lager figur
resultat_HB_sort = ( resultat_HB .sort_values("brutto_drift_2024") )

fig, ax = plt.subplots(figsize=(8, 6))
ax.scatter( resultat_HB_sort["brutto_drift_2024"], resultat_HB_sort["ratio"], color="steelblue", alpha=0.7 )
ax.set_title("HB metoden") 
ax.set_xlabel("brutto_drift_2024") 
ax.set_ylabel("Ratio")
ax.plot(resultat_HB_sort["brutto_drift_2024"], resultat_HB_sort["lower_limit"], color="red", linewidth=1, label="Nedre grense" )
ax.plot(resultat_HB_sort["brutto_drift_2024"], resultat_HB_sort["upper_limit"], color="red", linewidth=1, label="Øvre grense" )
plt.show()


# %%
outliere = (
    resultat_HB
    .loc[
        resultat_HB["flag_hb"] == 1,
        [
            "kommunenr",
            "brutto_drift_2024",
            "brutto_drift_2025"
        ]
    ]
)

outliere.head(20)

# %%
# Oppgave 2-c: Robust regresjon
#
# Robust regresjon brukes til å modellere sammenhengen mellom to
# variabler samtidig som påvirkningen fra ekstreme observasjoner
# reduseres. I denne oppgaven brukes Huber-regresjon.
#
# Modellen estimerer den forventede verdien av arsverk_2025 gitt
# arsverk_2024. Observasjoner som ligger langt fra den estimerte
# regresjonslinjen kan være kandidater for videre kontroll.
#
# Avvik måles ved hjelp av residualer:
#
# residual = observert verdi - predikert verdi
#
# Residualene standardiseres slik at de blir sammenlignbare mellom
# observasjoner. Store positive eller negative residualer indikerer
# at observasjonen avviker fra den generelle sammenhengen i dataene.
#
# 1. Kjør Huber-regresjon på arsverk_2025 mot arsverk_2024.
#    Undersøk hvilke observasjoner som blir flagget som outliere.
#
# 2. Lag et plott av:
#    - observasjonene
#    - regresjonslinjen
#    - de identifiserte outlierne
#
# 3. Lag et plott av de standardiserte residualene og marker
#    kontrollgrensene.
#
# 4. Endre grensen for standardiserte residualer (for eksempel ±1.5,
#    ±2 eller ±3) og undersøk hvordan dette påvirker antall utslag.
#
# Refleksjon:
# - Hvilke kommuner blir flagget?
# - Er disse kommunene også identifisert av kvartilmetoden eller HB-metoden?
# - Hvilke fordeler har robust regresjon sammenlignet med rene
#   endringskontroller?
# - Hvilken grense for standardiserte residualer mener du gir de
#   mest relevante utslagene?

# %%

# --------------------------------------------------
# Outlierregel:
#
# Observasjoner med residual større enn 2 standardavvik flagges.
# --------------------------------------------------

grense = 2

X = df[["arsverk_2024"]]
y = df["arsverk_2025"]

# Huber-regresjon er robust mot uteliggere og påvirkes
# mindre av ekstreme observasjoner enn vanlig lineær regresjon.
modell = HuberRegressor()

# Estimer modellen
modell.fit(X, y)

# Beregn forventet verdi gitt modellen
df["predikert"] = modell.predict(X)

# --------------------------------------------------
# Residualer
#
# Residual = observert verdi - predikert verdi
# --------------------------------------------------

df["residual"] = df["arsverk_2025"] - df["predikert"]

# Standardiser residualene
residual_std = df["residual"].std()

df["std_residual"] = (
    df["residual"] / residual_std
)

# Absoluttverdi brukes fordi både store positive
# og store negative avvik er interessante.
df["abs_std_residual"] = (
    df["std_residual"].abs()
)


df["outlier"] = (
    df["abs_std_residual"] > grense
)

outliere = (
    df
    .loc[
        df["outlier"],
        [
            "kommunenr",
            "arsverk_2024",
            "arsverk_2025",
            "predikert",
            "residual",
            "std_residual"
        ]
    ]
    .sort_values(
        "std_residual",
        key=abs,
        ascending=False
    )
)

print(outliere.head(20))

# %%
# Lager figur


# Lager punkter for regresjonslinjen
x_lin = pd.DataFrame(
    {
        "arsverk_2024": np.linspace(
            df["arsverk_2024"].min(),
            df["arsverk_2024"].max(),
            100
        )
    }
)

y_lin = modell.predict(x_lin)


# Oppretter figur
plt.figure(figsize=(8, 6))

# Ordinære observasjoner
plt.scatter(
    df.loc[~df["outlier"], "arsverk_2024"],
    df.loc[~df["outlier"], "arsverk_2025"],
    alpha=0.7,
    label="Normale kommuner"
)

# Outliere
plt.scatter(
    df.loc[df["outlier"], "arsverk_2024"],
    df.loc[df["outlier"], "arsverk_2025"],
    color="red",
    s=80,
    label="Outliere"
)

# Regresjonslinje
plt.plot(
    x_lin["arsverk_2024"],
    y_lin,
    color="black",
    linewidth=2,
    label="Huber-regresjon"
)

# Aksetitler og figurtekst
plt.xlabel("Aarsverk 2024")
plt.ylabel("Aarsverk 2025")
plt.title("Huber-regresjon for aarsverk i brann- og ulykkesvern")

# Vis tegnforklaring
plt.legend()

# Vis rutenett
plt.grid(alpha=0.3)

# Vis figuren
plt.show()



# %%
# Lager figur av residualene

plt.figure(figsize=(10, 6))

# Standardiserte residualer
plt.scatter(
    df.index,
    df["std_residual"],
    alpha=0.7
)

# Referanselinje ved 0
plt.axhline(
    y=0,
    color="black",
    linestyle="-",
    linewidth=1
)

# Øvre grense
plt.axhline(
    y=grense,
    color="red",
    linestyle="--",
    linewidth=2,
    label=f"+{grense}"
)

# Nedre grense
plt.axhline(
    y=-grense,
    color="red",
    linestyle="--",
    linewidth=2,
    label=f"-{grense}"
)

plt.xlabel("Observasjon")
plt.ylabel("Standardisert residual")
plt.title(
    f"Standardiserte residualer (grense = ±{grense})"
)

plt.legend()
plt.grid(alpha=0.3)

plt.show()


# %%
# Oppgave 3-a: innflytelse på totalen
# 1. Hvilken kommune har flest branner i Norge?
# 2. Hvor stor andel av landets brannen er det?


# %%
# Beregner kommunens andel av totalt antall branner
df["andel_av_total"] = (
    df["boligbrann_2025"] / df["boligbrann_2025"].sum()
)

# Viser de 5 kommunene med størst bidrag til totalen
topp5 = (
    df
    .sort_values("andel_av_total", ascending=False)
    .head(5)
    [["kommunenr", "boligbrann_2025", "andel_av_total"]]
)

topp5["andel_av_total"] = (
    topp5["andel_av_total"] * 100
).round(1)

print(topp5)

# %%
# Oppgave 3-b: innflytelse på endringstallet i brutto_drift_2025
# 1. Hvilken kommune har størst innvikring på endringen av brutto_drift_2025 totalt?
# 2. Hvor stor prosentandel av endring hadde denne kommunen?

# %%


# Beregner endringen for hver kommune
df["endring"] = (
    df["brutto_drift_2025"]
    - df["brutto_drift_2024"]
)

# Total endring for alle kommuner
total_endring = df["endring"].sum()

# Prosentvis endring på landsnivå
pros_endring = (
    total_endring * 100
    / df["brutto_drift_2024"].sum()
)

print(
    f"Prosentvis endring i brutto driftsutgifter: "
    f"{pros_endring:.1f} %"
)

# Bidrag til total endring
df["bidrag"] = (
    df["endring"] / total_endring
)

# Absolutt bidrag brukes for å finne de mest innflytelsesrike kommunene
df["abs_bidrag"] = (
    df["bidrag"].abs()
)

df["bidrag_prosent"] = (
    100 * df["endring"] / total_endring
)


# Kommunene som bidrar mest til den totale endringen
print(
    df
    .sort_values("abs_bidrag", ascending=False)
    .head(10)
    [
        [
            "kommunenr",
            "brutto_drift_2024",
            "brutto_drift_2025",
            "endring",
            "bidrag_prosent"
        ]
    ]
)

# %%
# Oppgave 3-c: score - misstenkelig*innflytelse
#

# 1. Lag en score av relativ endring og innflytelse på totalen for brutto_drift_2025 og print ut de 5 største scorene?
#
# 2. Lag en figur over innflytelse og misstenkelig hvor de 5 høyeste scorene er i rødt?
#
# Refleksjon:
#
# 3. Er det kommuner med stor innflytelse som ikke får høy score? Hvorfor?
#
# 4. Er det kommuner med svært stor relativ endring som ikke får høy score? Hva forteller dette om betydningen av innflytelse?
#
# 5. Dersom du bare hadde kapasitet til å kontrollere fem kommuner, ville du valgt de fem med høyest score
#    eller de fem med størst relativ endring? Begrunn svaret.

# %%
# Misstenkelig
df["rel_endring"] = (
    (df["brutto_drift_2025"] - df["brutto_drift_2024"])
    / df["brutto_drift_2024"]
)
df["mistenkelig"] = df["rel_endring"].abs()

# Innflytelse
df["innflytelse"] = (
    df["brutto_drift_2025"]
    / df["brutto_drift_2025"].sum()
)

# Score
df["score"] = (
    df["mistenkelig"]
    * df["innflytelse"]
)

# %%
print(
    df.sort_values(
        "score",
        ascending=False
    )
    .head(5)
    [
        [
            "kommunenr",
            "brutto_drift_2024",
            "brutto_drift_2025",
            "mistenkelig",
            "innflytelse",
            "score"
        ]
    ]
)

# %%
# Lager figur
topp5 = df.nlargest(5, "score")

plt.figure(figsize=(8, 6))

# Alle kommuner
plt.scatter(
    df["innflytelse"],
    df["mistenkelig"],
    alpha=0.6,
    color="steelblue",
    label="Kommuner"
)

# Topp 5 scorer
plt.scatter(
    topp5["innflytelse"],
    topp5["mistenkelig"],
    color="red",
    s=120,
    label="Topp 5 score"
)

# Skriv kommunenummer ved de røde punktene
for _, rad in topp5.iterrows():
    plt.annotate(
        rad["kommunenr"],
        (rad["innflytelse"], rad["mistenkelig"]),
        xytext=(5, 5),
        textcoords="offset points"
    )

plt.xlabel("Innflytelse")
plt.ylabel("Mistenkelighet")
plt.title("Selektiv editering: mistenkelighet og innflytelse")
plt.legend()
plt.grid(alpha=0.3)

plt.show()

# %%
# Oppgave 4-a: Maskinlæring for å finne outliere

# %%
# --------------------------------------------------
# Isolation Forest
#
# Metoden forsøker å isolere observasjoner ved hjelp av mange tilfeldige beslutningstrær.
#
# Observasjoner som raskt kan isoleres anses som mer avvikende enn resten av datasettet.
# 1. Kjør isolation forest med koden under og vurder resultatet
#
# Refleksjon:
# 2. Isolation Forest flagger flere store kommuner. Hvorfor kan dette skje?
#
# 3. Hvordan tror du resultatet ville endret seg dersom du brukterelative størrelser (for eksempel per innbygger) 
# i stedet for absolutte tall?

from sklearn.ensemble import IsolationForest

variabler = [
    "arsverk_2024",
    "arsverk_2025",
    "boligbrann_2024",
    "boligbrann_2025",
    "brutto_drift_2024",
    "brutto_drift_2025",
    "piper_2024",
    "piper_2025",
    "piper_feiet_2024",
    "piper_feiet_2025",
    "utrykning_2024",
    "utrykning_2025"
]

X = df[variabler]

modell = IsolationForest(
    contamination=0.02,
    random_state=42
)

# contamination=0.02 betyr at omtrent 2 prosent
# av observasjonene forventes å være outliere.

modell.fit(X)

df["iforest"] = modell.predict(X)

df["outlier_if"] = (
    df["iforest"] == -1
)

df["anomaly_score"] = (
    modell.score_samples(X)
)

# De mest avvikende observasjonene får de laveste scorene
print(
    df.sort_values("anomaly_score")
      .head(10)
      [
          [
              "kommunenr",
              "anomaly_score",
              "arsverk_2025",
              "boligbrann_2025",
              "brutto_drift_2025"
          ]
      ]
)


# %%
# Figur for vurdering av isolation forrest

plt.figure(figsize=(8, 6))

plt.scatter(
    df["brutto_drift_2025"],
    -df["anomaly_score"],
    alpha=0.6
)

plt.xlabel("Brutto driftsutgifter 2025")
plt.ylabel("Mistenkelighet (- anomaly_score)")
plt.title("Isolation Forest: størrelse og mistenkelighet")

plt.show()

# %%
# Oppgave 4-b: LightGBM
#
# 1. Simuler feil i 5 % av observasjonene.
#
# 2. Del datasettet i trenings- og testdata.
#
# 3. Tren en LightGBM-modell til å identifisere feil.
#
# 4. Evaluer modellen ved hjelp av:
#    - confusion matrix
#    - precision
#    - recall
#
# 5. Hvilke variabler bidrar mest til å identifisere feil?
#
# Refleksjon:
# Ville metoden fungert like godt dersom feilene var
# mindre ekstreme enn de som ble simulert?

# %%
from sklearn.model_selection import train_test_split

# Kopi av datasettet
ml_data = df.copy()

# Gjør alle numeriske variabler om til float for å unngå problemer i simulering og modellering
numeriske_kolonner = ml_data.select_dtypes(
    include=["number"]
).columns

ml_data[numeriske_kolonner] = (
    ml_data[numeriske_kolonner]
    .astype(float)
)
# ----------------------------
# Simuler feil
# ----------------------------

np.random.seed(42)

andel_feil = 0.15

n_feil = int(len(ml_data) * andel_feil)

feil_indeks = np.random.choice(
    ml_data.index,
    size=n_feil,
    replace=False
)

# Label
ml_data["outlier"] = 0
ml_data.loc[feil_indeks, "outlier"] = 1

# Legg inn feil
ml_data.loc[feil_indeks, "brutto_drift_2025"] *= (
    np.random.uniform(1.5, 1.9, size=n_feil)
)

# Featur enginer
ml_data["drift_endring"] = (
    ml_data["brutto_drift_2025"]
    / ml_data["brutto_drift_2024"]
)

ml_data["drift_diff"] = (
    ml_data["brutto_drift_2025"]
    - ml_data["brutto_drift_2024"]
)


# ----------------------------
# Forklaringsvariabler
# ----------------------------

X = ml_data[
    [
        "arsverk_2024",
        "arsverk_2025",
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
        "drift_endring",
        "drift_diff"
    ]
]



y = ml_data["outlier"]



# ----------------------------
# Trenings- og testdata
# ----------------------------
# Deler dataene i trenings- og testdata.
#
# 70 % brukes til å lære opp modellen. 30 % holdes tilbake for å evaluere modellen.
# stratify=y sørger for at begge datasettene får omtrent samme andel feilobservasjoner.
# random_state=42 gir reproducerbare resultater.
#
X_train, X_test, y_train, y_test = train_test_split(
    X,
    y,
    test_size=0.3,
    random_state=42,
    stratify=y
)

# %%
from lightgbm import LGBMClassifier

modell = LGBMClassifier(
    n_estimators=100,
    learning_rate=0.05,
    random_state=42
)

modell.fit(X_train, y_train)

# %%
y_pred = modell.predict(X_test)
y_prob = modell.predict_proba(X_test)[:, 1]

# %%
from sklearn.metrics import (
    confusion_matrix,
    classification_report
)

print(confusion_matrix(y_test, y_pred))

print(classification_report(y_test, y_pred))

# %%


importance = pd.DataFrame(
    {
        "variabel": X.columns,
        "importance": modell.feature_importances_
    }
)

print(
    importance.sort_values(
        "importance",
        ascending=False
    )
)

# %%

# %%
# Forslag til løsning på oppgave 1


# %%
# brutto_drift_2025: Series[int]=Field(nullable=False, ge=0, le=800000 )
