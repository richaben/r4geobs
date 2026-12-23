# Fonction pour télécharger les données du module BDOE de GéObs.

Fonction pour télécharger les données du module BDOE de GéObs.

## Usage

``` r
get_bdoe_data(login, mdp, nom_dossier = NULL, lecture = FALSE)
```

## Arguments

- login:

  texte. l'adresse mail d'accès à l'application GéObs.

- mdp:

  texte. le mot de passe associé.

- nom_dossier:

  texte. le nom du dossier où seront téléchargées les données.

- lecture:

  booléen. si TRUE, lit le fichier zip téléchargé.

## Value

un fichier zip nommé `export_csv_total_bd.zip` contenant les données est
téléchargé. Si le fichier zip est lu, retourne un objet sous forme de
liste de dataframe.

## Examples

``` r
if (FALSE) { # \dontrun{
get_bdoe_data(login = "john.doe@ofb.gouv.fr",
              mdp = 'geobs_mon_amour',
              nom_dossier = "data_bdoe")

bdoe_data <-
  get_bdoe_data(login = "john.doe@ofb.gouv.fr",
                mdp = 'geobs_mon_amour',
                nom_dossier = "data_bdoe",
                lecture = TRUE)
} # }
```
