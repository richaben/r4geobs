# Comment télécharger des données avec r4geobs ?

## Installer le package

``` r

devtools::install_github("richaben/r4geobs", 
                         build_vignettes = TRUE)
```

## Données ROE via le flux WFS

### Pour savoir quelles couches et attributs sont disponibles

- Pour les couches :

``` r

## Noms des couches
r4geobs::get_geobs_wfs_couches()
#>  [1] "LIEN"                   "OBSTACLE"               "OBSTACLE_REF"          
#>  [4] "OBSTACLE_ICE"           "OBSTACLE_ICE_FILTERED"  "OBSTACLE_STATUT"       
#>  [7] "OBSTACLE_MASQUE"        "ROE_MONDE"              "REFERENTIEL_ROE_MONDE" 
#> [10] "OBSTACLE_BDOE"          "OBSTACLE_BDOE_FILTERED" "OBSTACLE_PARTENAIRE"
```

- Pour les attributs d’une couche (par exemple `REFERENTIEL_ROE_MONDE`
  ici) :

``` r

r4geobs::get_geobs_wfs_attributs("REFERENTIEL_ROE_MONDE")
#>  [1] "msGeometry"                  "ref_id"                     
#>  [3] "identifiant_roe"             "statut_code"                
#>  [5] "statut_nom"                  "etat_code"                  
#>  [7] "etat_nom"                    "nom_principal"              
#>  [9] "nom_secondaire"              "type_code"                  
#> [11] "type_nom"                    "stype_code"                 
#> [13] "stype_nom"                   "x_l93"                      
#> [15] "y_l93"                       "x_rraf91"                   
#> [17] "y_rraf91"                    "x_rgfg95"                   
#> [19] "y_rgfg95"                    "x_rgm04"                    
#> [21] "y_rgm04"                     "x_rgr92"                    
#> [23] "y_rgr92"                     "fpi_code1"                  
#> [25] "fpi_nom1"                    "fpi_code2"                  
#> [27] "fpi_nom2"                    "fpi_code3"                  
#> [29] "fpi_nom3"                    "fpi_code4"                  
#> [31] "fpi_nom4"                    "fpi_code5"                  
#> [33] "fpi_nom5"                    "emo_code1"                  
#> [35] "emo_nom1"                    "emo_code2"                  
#> [37] "emo_nom2"                    "emo_code3"                  
#> [39] "emo_nom3"                    "fnt_code1"                  
#> [41] "fnt_nom1"                    "fnt_code2"                  
#> [43] "fnt_nom2"                    "fnt_code3"                  
#> [45] "fnt_nom3"                    "usage_code1"                
#> [47] "usage_nom1"                  "usage_code2"                
#> [49] "usage_nom2"                  "usage_code3"                
#> [51] "usage_nom3"                  "usage_code4"                
#> [53] "usage_nom4"                  "hauteur_terrain"            
#> [55] "hauteur_chute_etiage"        "hauteur_chute_etiage_classe"
#> [57] "hauteur_chute_icemesuree"    "date_modification_ouvrage"  
#> [59] "date_validation_ouvrage"     "ouvrage_grenelle"           
#> [61] "ouvrages_lies"               "id_troncon_carthage"        
#> [63] "nom_carthage"                "code_hydro_carthage"        
#> [65] "cgenelin_carthage"           "zone_hydro_carthage"        
#> [67] "id_troncon_topo"             "nom_topo"                   
#> [69] "dept_code"                   "dept_nom"                   
#> [71] "commune_code"                "commune_nom"                
#> [73] "bassin_administratif"        "masse_eau_code"             
#> [75] "id_troncon_syrah"            "altitude"                   
#> [77] "pk_carthage"                 "position_bd_topo"           
#> [79] "position_bd_carthage"
```

### Exemple de récupération de données sur la Normandie

``` r

bbox_normandie <- 
  c(xmin = -1.944580,
    ymin = 48.133101,
    xmax = 1.966553,
    ymax = 50.145226) %>%
  sf::st_bbox(crs = 4326)

normandie_area <- 
  bbox_normandie %>%
  sf::st_as_sfc() %>%
  sf::st_sf()

# mapview::mapview(normandie_area)

roe_normandie <- 
  r4geobs::get_geobs_wfs_data("REFERENTIEL_ROE_MONDE", normandie_area)
```

## Données BDOE via GéObs

- Téléchargement des données BDOE (*Base de Données des Obstacles à
  l’Ecoulement*) :

La *Base de Données des Obstacles à l’Ecoulement* (**BDOE**) est un
module complémentaire du *Référentiel des Obstacles à l’Ecoulement*
(**ROE**).

La fonction `get_bdoe_data` permet de télécharger les données BDOE à
partir de [geobs](https://geobs.eaufrance.fr). Il faut disposer d’un
compte (login et mot de passe) pour l’accès. Les données téléchargées
sont sous forme de fichiers zip.

``` r

r4geobs::get_bdoe_data(login = "john.doe@ofb.gouv.fr",
                       mdp = 'geobs_mon_amour',
                       nom_dossier = "data_bdoe",
                       lecture = FALSE)
```

Il est possible de lire les données depuis le fichier zip avec
l’argument `lecture = TRUE`.

``` r

data_bdoe <-
  r4geobs::get_bdoe_data(login = "john.doe@ofb.gouv.fr",
                         mdp = 'geobs_mon_amour',
                         nom_dossier = "data_bdoe",
                         lecture = TRUE)
```

## Checker la présence de photos pour un ouvrage ROE

- Exemple sur l’ouvrage `ROE39268`.

``` r

# initier la session de connexion geobs avec le `init_geobs_session()`
ma_session <- 
  r4geobs::init_geobs_session(login = "john.doe@ofb.gouv.fr", 
                              mdp = "geobs_mon_amour")

presence_photos <-
  r4geobs::check_photos_roe_data(id_ouvrage = 39268, 
                                 session = ma_session)
```
