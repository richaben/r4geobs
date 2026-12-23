# Récupérer les données de la base GEOBS à partir du flux WFS (BRGM)

Récupérer les données de la base GEOBS à partir du flux WFS (BRGM)

## Usage

``` r
get_geobs_wfs_data(couche, geo)
```

## Arguments

- couche:

  nom de la couche à charger

- geo:

  objet spatial de type 'sf'

## Value

un data.frame au format 'sf'

## Examples

``` r
if (FALSE) { # \dontrun{
get_geobs_wfs_data("ROE_MONDE", shape_area)
} # }
```
