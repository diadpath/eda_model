tooltip_ouvrages_potentiels <- tagList(
  tags$strong("Ouvrages potentiels"),
  tags$br(),
  iconv("Ne s'applique qu'à la dévalaison, (DEVALPOMI)", "UTF-8"),
  tags$br(),
  iconv("Données manquante = 'Non' :", "UTF-8"),
  tags$br(),
  iconv("les ouvrages pour lesquels il n'est pas possible d'effectuer un calcul (car les données de diamètre, vitesse de rotation, et débit sont mal renseignées) sont considérés comme ayant une mortalité = 0 .","UTF-8"),
  tags$br(),
  iconv("Données manquante = 'Oui' :", "UTF-8"),
  tags$br(),
  iconv("une mortalité moyenne s'applique à l'échelle de l'ouvrage, calculée à partir des mortalités moyennes de l'ensemble des ouvrages du bassin pour chaque débit classé.","UTF-8")
)

tooltip_debit_migration <- iconv("A quels débits se font les migrations ? Hypothèses concernant les débits de dévalaison : vous pouvez modifier ces hypothèses à l'aide de l'onglet migration dans le menu à gauche","UTF-8")

tooltip_carte_mortalite <- iconv("La taille des points est proportionelle à la mortalité, données geobs dump du 26/05/2024 - données brutes","UTF-8")

tooltip_debit <- iconv("Proportion du débit passant au niveau des déversoirs de l'ouvrage et dans les turbines pour chaque débit classé.","UTF-8")

tooltip_debit_class <- iconv("Taux de mortalité à l'ouvrage en fonction des débits classés","UTF-8")

tooltip_population_size <- iconv("Structure en taille des migrants","UTF-8")

tooltip_mortalite_perc <- iconv("Pourcentage de mortalité du bassin","UTF-8")

tooltip_tx_mortalite1 <- iconv("Taux de mortalité : \n 
									Sur les parcours aval : ","UTF-8")
tooltip_tx_mortalite2 <- iconv("En amont des premiers ouvrages : ","UTF-8")

tooltip_prod_aval1 <- iconv("Avec","UTF-8")
tooltip_prod_aval2 <- iconv("produits en aval des premiers ouvrages","UTF-8")
                
tooltip_selectize_choix_scenario <-  iconv("Les scenarios sont édités dans la page scénario. Ils correspondent à une sélection d'ouvrages dont on veut modifier les caractéristiques.","UTF-8")

tooltip_repartition <- tagList(
                            tags$strong("Montaison"),
                            tags$br(),
                            iconv("Pour les saumons, `Current` correspond à l'aire de distribution actuelle des saumons, 
                             `Pristine` correspond à l'aire de distribution actuelle et tous les secteurs dont les saumons ont disparu. 
                             Les habitats non productifs sont exclus de la liste. Pour les anguilles, l'ensemble des habitats potentiels est analysée","UTF-8"),
                            tags$br(),
                            tags$strong("Dévalaison"),
                            tags$br(),
                            iconv("Pour les deux espèces anguille et saumons, `Current` correspond à l'aire de distribution actuelle,
                             `Pristine` correspond à l'aire historique avec une distribution sur le bassin modélisée sans barrages à la montée.","UTF-8")
                            )


tooltip_selectize_scenario_ref <- iconv("Si des corrections doivent être apportées aux ouvrages du bassin, par exemple, des passes ont été oubliées ou les hauteurs sont mauvaise,
alors dans ce cas il faut éditer un scenario (bouton générer le tableau de référence dans l'onglet Scenarios), faire les corrections, et le selectionner comme référence (en tappant son nom) 
dans le champ choix du scenario de réference. 
Par défaut le scénario de référernce est la situation actuelle (actuel).","UTF-8")