# Récupérer le classement Liste 1 et 2 des Cours d'eau sous forme spatiale

Récupérer le classement Liste 1 et 2 des Cours d'eau sous forme spatiale

## Usage

``` r
get_classCE_wfs(liste = "Liste2", geo)
```

## Arguments

- liste:

  texte. Nom du classement de continuité écologique ('Liste1', 'Liste2')

- geo:

  objet spatial de type 'sf'

## Value

un data.frame au format 'sf'

## Examples

``` r
if (FALSE) { # \dontrun{
get_classCE_wfs(liste = 'Liste2', shape_area)
} # }
```
