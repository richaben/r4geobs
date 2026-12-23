# Fonction pour checker la présence de photos sur un ouvrage identifié avec son numéro.

Fonction pour checker la présence de photos sur un ouvrage identifié
avec son numéro.

## Usage

``` r
check_photos_roe_data(id_ouvrage, session)
```

## Arguments

- id_ouvrage:

  Numéro de l'ouvrage ROE

- session:

  Résultat de la connexion/session à GéObs

## Value

un dataframe avec la présence et le nombre de photos pour l'ouvrage
consulté

## Examples

``` r
if (FALSE) { # \dontrun{

## initier la session geobs
ma_session <- init_geobs_session(
  login = "john.doe@ofb.gouv.fr",
  mdp = "geobs_mon_amour")

## checker pour l'ouvrage "ROE39268"
check_photos_roe_data(id_ouvrages = 39268, session = ma_session)
} # }
```
