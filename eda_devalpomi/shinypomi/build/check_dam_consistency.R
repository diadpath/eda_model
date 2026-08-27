#chargement des donn?es depuis la base
library(DBI)
library(RPostgres)
params <- list()
params$server <- "distant"
cred <- read_yaml("../../credentials.yml")
if (params$server == "localhost"){
  options(eda.dbname= "eda2.3",
          eda.host= "localhost",
          eda.password= passwordlocal,
          eda.user= userlocal,
          eda.port= 5432)
} else {
  if (!exists("mainpass")) stop("mainpass must be provided, configure R at startup")
  options(
    eda.dbname = cred$dbnameeda,
    eda.host = decrypt_string(cred$hostdistant, mainpass),
    eda.password = decrypt_string(cred$passworddistant, mainpass),
    eda.user = decrypt_string(cred$userdistant, mainpass),
    eda.port = cred$port
  )
} 
  con <- dbConnect(Postgres(),
                   dbname = getOption("eda.dbname"),
                   host = getOption("eda.host"),
                   port = getOption("eda.port"),
                   user = getOption("eda.user"),
                   password = getOption("eda.password")
  )



# Chargement des donn?es directement depuis la base

arzal <- dbGetQuery(con, "SELECT * FROM montepomi.dbeel_obstruction_place o JOIN
montepomi.dbeel_physical_obstruction p 
ON    o.op_id=p.ob_op_id WHERE op_placename LIKE '%Arzal%'")
op_id_arzal <- arzal$op_id[1]  "74f87af5-3c23-4254-afbc-2854f1727791"
ddatawd <- "C:/workspace/eda_model/eda_devalpomi/shiny/data"
load(file.path(ddatawd,"dam_rios.Rdata"))

# Est ce que le Arzal est dans le fichier

op_id_arzal %in% dam_rios@datadam$op_id # FALSE
dam_rios@datadam[dam_rios@datadam$op_placename=="Barrage d'Arzal"& !is.na(dam_rios@datadam$op_placename),"op_id"]
'cdb49e5e-dad8-4333-a963-f1e34830eec3'

# Le fichier dam_rios n'est pas bon.

# rrp et dam_rios viennent de l? : "C:/workspace/eda_model/eda2.3/report/montepomi/data"

# je vais voir sur le serveur.

