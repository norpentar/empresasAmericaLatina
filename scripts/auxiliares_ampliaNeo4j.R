#auxiliares_ampliaNeo4j.R
#en este script ampliaremos la información de la red.
#en primer lugar incluiremos los propietarios últimos de los accionistas identificados

library(dplyr)
#library(neo4r)
library(visNetwork)
library(bolt4jr)
library(reticulate)
library(readxl)
library(qs2)


use_virtualenv("~/.venvs/neo4j_env", required = TRUE)

user_neo4j <- "neo4j"
password_neo4j <- "72746489L"

#cargo el archivo con la información

tabla_adicional_accionistas <- read_excel(here::here("tablas_input","auxiliares","listado_accionistas_total_completo.xlsx"))

tabla_propiedades_adicionales_accionistas <- tabla_adicional_accionistas |>
  select(
    accionista,
    accionista_sector,
    accionista_pais,
    tipo_persona
  )

tabla_nodos_matrices_ultimas <- tibble(matriz_ultima=sort(unique(tabla_adicional_accionistas$matriz_ultima)))
tabla_nodos_matrices_ultimas <- tabla_nodos_matrices_ultimas |>
  left_join(
    tabla_adicional_accionistas |> select(matriz_ultima, matriz_ultima_pais) %>% distinct(),
    by = join_by(matriz_ultima == matriz_ultima)
    )

tabla_relaciones_matrices_ultimas <- tibble(
  source=tabla_adicional_accionistas$matriz_ultima,
  target=tabla_adicional_accionistas$accionista
  ) |>
  filter(source != target)

write.csv(
  tabla_propiedades_adicionales_accionistas,
  "/home/inigo/programas/neo4j/import/tabla_propiedades_adicionales_accionistas.csv", row.names = FALSE
  )
write.csv(
  tabla_nodos_matrices_ultimas,
  "/home/inigo/programas/neo4j/import/tabla_nodos_matrices_ultimas.csv", row.names = FALSE
  )
write.csv(
  tabla_relaciones_matrices_ultimas,
  "/home/inigo/programas/neo4j/import/tabla_relaciones_matrices_ultimas.csv", row.names = FALSE
)

query_propiedades_adicionales <- "
  LOAD CSV WITH HEADERS
  FROM 'file:///tabla_propiedades_adicionales_accionistas.csv' as row
  MATCH (e{name: row.accionista})
  set
    e.country_region = row.accionista_pais,
    e.industry_reclassified = row.accionista_sector,
    e.tipo_persona = row.tipo_persona;
"

query_nodos_matrices_ultimas <- "
  LOAD CSV WITH HEADERS
  FROM 'file:///tabla_nodos_matrices_ultimas.csv' as row
  MERGE (e{name: row.matriz_ultima})
  set
    e.name = row.matriz_ultima,
    e.country_region = row.matriz_ultima_pais;
"

query_relaciones_matrices_ultimas <- "
  LOAD CSV WITH HEADERS
  FROM 'file:///tabla_relaciones_matrices_ultimas.csv' as row
  MATCH (source{name: row.source})
  MATCH (target{name: row.target})
  MERGE (source) -[r:accionista]-> (target)
  
"






result_query_propiedades_adicionales <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_propiedades_adicionales)
#data_1 <- convert_df(result_query_1, field_names = names(result_query_1[[1]]))
result_query_nodos_matrices_ultimas <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_nodos_matrices_ultimas)
result_query_relaciones_matrices_ultimas <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_relaciones_matrices_ultimas)









