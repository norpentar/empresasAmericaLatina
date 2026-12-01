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

################################################################################
######################## DATOS GENERALES #############################

query_1 <- "
match (empresa{entidad_principal: 'si'})<-[r:accionista]-(accionista) 
return
accionista.name,
accionista.country_region,
r.outstanding,
r.value,
r.value_ajustado,
empresa.name,
empresa.ultimate_parent,
empresa.incorporated_date,
empresa.grupo_familiar,
empresa.country_region,
empresa.industry,
empresa.industry_reclassified,
empresa.industry_reclassified_2,
empresa.market_cap,
empresa.market_cap_ajustado,
empresa.total_revenue,
empresa.total_revenue_ajustado
"
query_2 <- "
match (empresa{entidad_principal: 'si'})<-[r:accionista]-(accionista) 
with distinct empresa
return
empresa.name,
empresa.ultimate_parent,
empresa.incorporated_date,
empresa.grupo_familiar,
empresa.country_region,
empresa.industry,
empresa.industry_reclassified,
empresa.industry_reclassified_2,
empresa.market_cap,
empresa.market_cap_ajustado,
empresa.total_revenue,
empresa.total_revenue_ajustado,
empresa.employees
"
query_2_aux <- "
match path=(empresa{entidad_principal:'si'})<-[r:filial*1..]-(filial)
with empresa, collect(distinct filial) as filiales
unwind filiales as filial
return empresa.name,
count(filial) as total_filiales,
count(CASE WHEN filial.type = 'Public' THEN 1 END) AS total_filiales_public,
count(CASE WHEN filial.type = 'Private' THEN 1 END) AS total_filiales_private,
count(CASE WHEN filial.country_region = empresa.country_region THEN 1 END) AS filiales_mismo_pais,
count(CASE WHEN filial.country_region <> empresa.country_region THEN 1 END) AS filiales_distinto_pais,
count(CASE WHEN filial.country_region IN ['Argentina', 'Peru', 'Panama', 'Costa Rica', 'Paraguay', 'Uruguay', 'Colombia', 'Chile', 'Brazil', 'Bolivia', 'Mexico', 'Puerto Rico'] THEN 1 END) AS filiales_america_latina,
count(CASE WHEN filial.industry_reclassified = 'Mining' THEN 1 END) AS filiales_mining,
count(CASE WHEN filial.industry_reclassified = 'Traditional Energy (Non-renewable Energy)' THEN 1 END) AS filiales_traditional_energy,
count(CASE WHEN filial.industry_reclassified = 'Renewable Energy' THEN 1 END) AS filiales_renewable_energy,
count(CASE WHEN filial.industry_reclassified = 'Fishing & Farming' THEN 1 END) AS filiales_fishing_farming,
count(CASE WHEN filial.industry_reclassified = 'Forestry' THEN 1 END) AS filiales_forestry,
count(CASE WHEN filial.industry_reclassified = 'Food' THEN 1 END) AS filiales_food,
count(CASE WHEN filial.industry_reclassified = 'Beverages' THEN 1 END) AS filiales_beverages,
count(CASE WHEN filial.industry_reclassified = 'Manufacturing' THEN 1 END) AS filiales_manufacturing,
count(CASE WHEN filial.industry_reclassified = 'Biotechnology' THEN 1 END) AS filiales_biotechnology,
count(CASE WHEN filial.industry_reclassified = 'Electronics' THEN 1 END) AS filiales_electronics,
count(CASE WHEN filial.industry_reclassified = 'Machinery Manufacturing' THEN 1 END) AS filiales_machinery_manufacturing,
count(CASE WHEN filial.industry_reclassified = 'Chemicals' THEN 1 END) AS filiales_chemicals,
count(CASE WHEN filial.industry_reclassified = 'Utilities' THEN 1 END) AS filiales_utilities,
count(CASE WHEN filial.industry_reclassified = 'Investment Companies' THEN 1 END) AS filiales_investment_companies,
count(CASE WHEN filial.industry_reclassified = 'Banking' THEN 1 END) AS filiales_banking,
count(CASE WHEN filial.industry_reclassified = 'Corporate Financial Service Industry' THEN 1 END) AS filiales_corporate_financial_service,
count(CASE WHEN filial.industry_reclassified = 'Trusts and Funds' THEN 1 END) AS filiales_corporate_trust_funds,
count(CASE WHEN filial.industry_reclassified = 'Insurance' THEN 1 END) AS filiales_insurance,
count(CASE WHEN filial.industry_reclassified = 'Construction' THEN 1 END) AS filiales_construction,
count(CASE WHEN filial.industry_reclassified = 'Real Estate' THEN 1 END) AS filiales_real_state,
count(CASE WHEN filial.industry_reclassified = 'Retail and Commerce' THEN 1 END) AS filiales_retail_commerce,
count(CASE WHEN filial.industry_reclassified = 'Transport and Logistics' THEN 1 END) AS filiales_transport_logistics,
count(CASE WHEN filial.industry_reclassified = 'Business Support' THEN 1 END) AS filiales_business_support,
count(CASE WHEN filial.industry_reclassified = 'Media' THEN 1 END) AS filiales_media,
count(CASE WHEN filial.industry_reclassified = 'Telecommunication' THEN 1 END) AS filiales_telecommunication,
count(CASE WHEN filial.industry_reclassified = 'Leisure' THEN 1 END) AS filiales_leisure,
count(CASE WHEN filial.industry_reclassified = 'Healthcare' THEN 1 END) AS filiales_healthcare,
count(CASE WHEN filial.industry_reclassified = 'Others' THEN 1 END) AS filiales_others
"

##Estas las uso también para el paper 4 de Manu
query_tabla_accionistas <- "
MATCH (n{entidad_principal:'si'})<-[r:accionista]-(a)
RETURN
n.name as empresa,
n.condicion_paper_4 as condiciones,
n.industry_reclassified as empresa_sector,
n.country_region as empresa_pais,
r.value as value,
r.value_ajustado as value_ajustado,
r.outstanding as outstanding,
a.name as accionista,
a.country_region as accionista_pais,
a.industry_reclassified as accionista_sector,
a.type as accionista_tipo,
a.grupo_familiar as accionista_grupo_familiar,
a.tipo_persona as tipo_persona
"
query_cuadro_empresas_agrupado_paper_4 <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n {entidad_principal: 'si'})
WITH n, sectores,
     n.industry_reclassified IN sectores AS matriz_en_sector,
     EXISTS {
       MATCH (n)<-[:filial*..]-(f)
       WHERE f.industry_reclassified IN sectores
     } AS filial_en_sector
SET n.condicion_paper_4 = 
  CASE
    WHEN matriz_en_sector IS NULL THEN 'sin sector asignado'
    WHEN matriz_en_sector AND filial_en_sector THEN 'matriz y filiales del sector'
    WHEN matriz_en_sector AND NOT filial_en_sector THEN 'solo matriz del sector'
    WHEN NOT matriz_en_sector AND filial_en_sector THEN 'solo filiales del sector'
    ELSE 'ni matriz ni filiales del sector'
  END
RETURN
  n.condicion_paper_4 as condiciones,
  count(*) AS total
  // string.join(collect(n.name), '; ') as empresas
ORDER BY total DESC
"
query_2_cuadro_empresas_agrupado_paper_4 <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n {entidad_principal: 'si'})
WITH n, sectores,
     n.industry_reclassified IN sectores AS matriz_en_sector,
     EXISTS {
       MATCH (n)<-[:filial*..]-(f)
       WHERE f.industry_reclassified IN sectores
     } AS filial_en_sector
SET n.condicion_paper_4 = 
  CASE
    WHEN matriz_en_sector IS NULL THEN 'sin sector asignado'
    WHEN matriz_en_sector AND filial_en_sector THEN 'matriz y filiales del sector'
    WHEN matriz_en_sector AND NOT filial_en_sector THEN 'solo matriz del sector'
    WHEN NOT matriz_en_sector AND filial_en_sector THEN 'solo filiales del sector'
    ELSE 'ni matriz ni filiales del sector'
  END
RETURN
  n.industry_reclassified as empresa_sector,
  count(*) AS total
  // string.join(collect(n.name), '; ') as empresas
ORDER BY total DESC
"

query_cuadro_empresas_listado_paper_4 <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n {entidad_principal: 'si'})
WITH n, sectores,
     n.industry_reclassified IN sectores AS matriz_en_sector,
     COLLECT {
       MATCH (n)<-[:filial*1..]-(f)
       WHERE f.industry_reclassified IN sectores
       RETURN DISTINCT f
     } AS filiales_sector
WITH n, matriz_en_sector, filiales_sector,
     size(filiales_sector) > 0 AS filial_en_sector
RETURN
  n.name AS empresa,
  n.industry_reclassified as empresa_sector,
    CASE
    WHEN matriz_en_sector IS NULL THEN 'sin sector asignado'
    WHEN matriz_en_sector AND filial_en_sector THEN 'matriz y filiales del sector'
    WHEN matriz_en_sector AND NOT filial_en_sector THEN 'solo matriz del sector'
    WHEN NOT matriz_en_sector AND filial_en_sector THEN 'solo filiales del sector'
    ELSE 'ni matriz ni filiales del sector'
  END AS condiciones,
  string.join([f IN filiales_sector | f.name ], '; ') AS filiales_nombre,
  string.join([f IN filiales_sector | f.industry_reclassified], '; ') AS filiales_sector

ORDER BY empresa
"

query_subsidiarias <- "
match 
p=(n{entidad_principal:'si'}) <-[r:filial*1..]-(f)
return 
  n.name as empresa,
  n.country_region as empresa_pais,
  n.industry_reclassified as empresa_sector,
  length(p) as nivel,  
  f.name as filial,
  f.country_region as filial_pais,
  f.industry_reclassified as filial_sector
"

  
################# Ejecuto las Queries
result_query_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_1)
data_1 <- convert_df(result_query_1, field_names = names(result_query_1[[1]]))
columnas_numericas_1 <- c("r.outstanding", "r.value", "r.value_ajustado", "empresa.market_cap", "empresa.market_cap_ajustado", "empresa.total_revenue", "empresa.total_revenue_ajustado")
data_1 <- data_1 %>% mutate(across(all_of(columnas_numericas_1), as.numeric))
result_query_2 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_2)
data_2 <- convert_df(result_query_2, field_names = names(result_query_2[[1]]))
columnas_numericas_2 <- c("empresa.market_cap", "empresa.market_cap_ajustado", "empresa.total_revenue", "empresa.total_revenue_ajustado", "empresa.employees")
data_2 <- data_2 %>% mutate(across(all_of(columnas_numericas_2), as.numeric))
result_query_2_aux <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_2_aux)
data_2_aux <- convert_df(result_query_2_aux, field_names = names(result_query_2_aux[[1]]))
result_query_tabla_accionistas <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_tabla_accionistas)
tabla_accionistas <- convert_df(result_query_tabla_accionistas, field_names = names(result_query_tabla_accionistas[[1]]))
result_query_cuadro_empresas_agrupado_paper_4 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_cuadro_empresas_agrupado_paper_4)
cuadro_empresas_agrupado_paper_4 <- convert_df(result_query_cuadro_empresas_agrupado_paper_4, field_names = names(result_query_cuadro_empresas_agrupado_paper_4[[1]]))
result_2_query_cuadro_empresas_agrupado_paper_4 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_2_cuadro_empresas_agrupado_paper_4)
cuadro_2_empresas_agrupado_paper_4 <- convert_df(result_2_query_cuadro_empresas_agrupado_paper_4, field_names = names(result_2_query_cuadro_empresas_agrupado_paper_4[[1]]))
result_query_cuadro_empresas_listado_paper_4 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_cuadro_empresas_listado_paper_4)
cuadro_empresas_listado_paper_4 <- convert_df(result_query_cuadro_empresas_listado_paper_4, field_names = names(result_query_cuadro_empresas_listado_paper_4[[1]]))
result_query_subsidiarias <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_subsidiarias)
tabla_subsidiarias <- convert_df(result_query_subsidiarias, field_names = names(result_query_subsidiarias[[1]]))


##### Procesamiento final
data_4 <- data_1 %>% group_by(empresa.name) %>% 
  mutate(r.value_per = round(100*as.numeric(r.value)/sum(as.numeric(r.value), na.rm = TRUE),2)) %>%
  arrange(desc(r.value_per)) %>%
  slice_head() %>%
  ungroup()
data_4 <- data_4 %>% mutate(r.value_per = ifelse(r.value_per == "NaN", 0, r.value_per))
data_final <- data_4 |> left_join(data_2_aux, by="empresa.name")
columnas_num <- c("r.value", "r.value_per", names(result_query_2_aux[[1]]))
columnas_num <- columnas_num[-3]
data_final <- data_final %>% mutate(across(all_of(columnas_num), \(x) as.numeric(x)))
tabla_0 <- data_final %>% mutate(across(all_of(columnas_num), \(x) ifelse(is.na(x), 0, x)))

tabla_subsidiarias <- tabla_subsidiarias |>
  mutate(
    nivel = as.numeric(nivel)
  )

################ Guardo los datos #############
qs_save(data_1, file = here::here("export", "tablas", "peticiones_febrero_2026", "data_1.qs2"))
qs_save(data_2, file = here::here("export", "tablas", "peticiones_febrero_2026", "data_2.qs2"))
qs_save(tabla_0, file = here::here("export", "tablas", "peticiones_febrero_2026", "tabla_0.qs2"))
qs_save(tabla_accionistas, file = here::here("export","tablas","generales","tabla_accionistas.qs2"))
qs_save(cuadro_empresas_agrupado_paper_4, file = here::here("export", "tablas", "generales", "cuadro_empresas_agrupado_paper_4.qs2"))
qs_save(cuadro_2_empresas_agrupado_paper_4, file = here::here("export", "tablas", "generales", "cuadro_2_empresas_agrupado_paper_4.qs2"))
qs_save(cuadro_empresas_listado_paper_4, file = here::here("export", "tablas", "generales", "cuadro_empresas_listado_paper_4.qs2"))
qs_save(tabla_subsidiarias, file = here::here("export", "tablas", "generales", "tabla_subsidiarias.qs2"))

################################################################################

################################################################################
############## PROYECCIONES ####################################################
#### Definir las proyecciones

query_proyeccion_accionistas_total <-"
MATCH (empresa_2)-[r:accionista]->(empresa_1)
WHERE empresa_1 <> empresa_2
WITH gds.graph.project('accionistas_empresas_total',
      empresa_1,
      empresa_2,
      {
      relationshipProperties:
        { 
          value: coalesce(toFloat(r.value), 0.0),
          outstanding: coalesce(toFloat(r.outstanding), 0.0)
        } 
      },
      {}) AS g
RETURN g.graphName, g.nodeCount, g.relationshipCount
"

query_proyeccion_accionistas_nivel_1 <- "
match (empresa{entidad_principal:'si'})<-[r:accionista]-(accionista)
with gds.graph.project(
  'accionistas_empresas_nivel_1',
  empresa,
  accionista,
  {
    relationshipProperties:{
      value: coalesce(toFloat(r.value), 0.0),
      outstanding: coalesce(toFloat(r.outstanding), 0.0)
    }

  }
) as g
return
g.graphName, g.nodeCount, g.relationshipCount
"

query_proyeccion_accionistas_extractive_total <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (e {entidad_principal: 'si'})
WHERE e.industry_reclassified in sectores
CALL apoc.path.subgraphAll(e, {relationshipFilter: '<accionista', maxLevel: 10})
YIELD nodes, relationships
UNWIND relationships AS r
WITH DISTINCT r
WITH startNode(r) AS accionista, endNode(r) AS empresa, r
WHERE accionista <> empresa
WITH gds.graph.project(
  'accionistas_empresas_extractive_total',
  empresa,
  accionista,
  { relationshipProperties: { 
    value: coalesce(toFloat(r.value), 0.0),
    outstanding: coalesce(toFloat(r.outstanding), 0.0)
    } 
  },
  {}
) AS g
RETURN g.graphName AS graph, g.nodeCount AS nodes, g.relationshipCount AS rels
"

query_proyeccion_accionistas_extractive_nivel_1 <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
match (empresa{entidad_principal:'si'})<-[r:accionista]-(accionista)
where empresa.industry_reclassified IN sectores
with gds.graph.project(
  'accionistas_empresas_extractive_nivel_1',
  empresa,
  accionista,
  {
    relationshipProperties:{
      value: coalesce(toFloat(r.value), 0.0),
      outstanding: coalesce(toFloat(r.outstanding), 0.0)
    }

  }
) as g
return
g.graphName, g.nodeCount, g.relationshipCount
"
#### Sacar los nodos y relaciones de las proyecciones

query_nodos_accionistas_extractive_total <- "
CALL gds.pageRank.stream('accionistas_empresas_extractive_total')
YIELD nodeId, score
WITH gds.util.asNode(nodeId) AS nodo, score as page_rank
RETURN
nodo.name as Id,
nodo.name as name,
nodo.country_region as pais,
coalesce(nodo.industry_reclassified, 'no clasificado') as sector,
page_rank
ORDER BY page_rank DESC
"
query_relaciones_accionistas_extractive_total <- "
CALL gds.graph.relationships.stream('accionistas_empresas_extractive_total')
YIELD sourceNodeId, targetNodeId, relationshipType
RETURN gds.util.asNode(sourceNodeId).name AS source,
       gds.util.asNode(targetNodeId).name AS target
"

############## Ejecuto las Queries
result_query_proyeccion_accionistas_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_proyeccion_accionistas_total)
result_query_proyeccion_accionistas_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_proyeccion_accionistas_nivel_1)
result_query_proyeccion_accionistas_extractive_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_proyeccion_accionistas_extractive_total)
result_query_proyeccion_accionistas_extractive_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_proyeccion_accionistas_extractive_nivel_1)
result_query_nodos_accionistas_extractive_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_nodos_accionistas_extractive_total)
tabla_nodos_accionistas_extractive_total <- convert_df(result_query_nodos_accionistas_extractive_total, field_names = names(result_query_nodos_accionistas_extractive_total[[1]]))
result_query_relaciones_accionistas_extractive_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_relaciones_accionistas_extractive_total)
tabla_relaciones_accionistas_extractive_total <- convert_df(result_query_relaciones_accionistas_extractive_total, field_names = names(result_query_relaciones_accionistas_extractive_total[[1]]))
############# Realizo ajustes
#los nodos que comienzan por números gephi no los lee bien, ajusto eso.
nodos <- c("1832 Asset Management LP" = "_1832 Asset Management LP", "180 Wealth Advisors LLC" = "_180 Wealth Advisors LLC", "10396010 Canada Inc" = "_10396010 Canada Inc")
tabla_nodos_accionistas_extractive_total <- tabla_nodos_accionistas_extractive_total |>
  mutate(
    Id = coalesce(unname(nodos[Id]), Id),
    name = coalesce(unname(nodos[name]), name)
  )
tabla_relaciones_accionistas_extractive_total <- tabla_relaciones_accionistas_extractive_total |>
  mutate(
    source = coalesce(unname(nodos[source]), source),
    target = coalesce(unname(nodos[target]), target)
    
  )

############## Guardo los resultados
write.csv(tabla_nodos_accionistas_extractive_total, here::here("export","proyecciones","tabla_nodos_accionistas_extractive_total.csv"), row.names = FALSE)
write.csv(tabla_relaciones_accionistas_extractive_total, here::here("export","proyecciones","tabla_relaciones_accionistas_extractive_total.csv"), row.names = FALSE)


################################################################################

################################################################################
#################### PARÁMETROS TOPOLÓGICOS ####################################
query_page_rank_accionistas_total <- "
CALL gds.pageRank.stream('accionistas_empresas_total', {})
YIELD nodeId, score
RETURN gds.util.asNode(nodeId).name AS nombre, score
ORDER BY score DESC
LIMIT 50
"
query_page_rank_accionistas_nivel_1 <- "
CALL gds.pageRank.stream('accionistas_empresas_nivel_1', {relationshipWeightProperty: 'value'})
YIELD nodeId, score
RETURN gds.util.asNode(nodeId).name AS nombre, score
ORDER BY score DESC
LIMIT 50
"

query_page_rank_accionistas_extractive_total <- "
CALL gds.pageRank.stream('accionistas_empresas_extractive_total', {})
YIELD nodeId, score
WITH gds.util.asNode(nodeId) AS n, score AS page_rank, ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n)-[r:accionista*1..]->(e{entidad_principal:'si'})
RETURN n.name as accionista, page_rank, n.country_region as accionista_pais,
count(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END) as empresas_total,
string.join(collect(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END), '; ') as empresas
ORDER BY page_rank DESC
LIMIT 50
"

query_page_rank_accionistas_extractive_nivel_1 <- "
CALL gds.pageRank.stream('accionistas_empresas_extractive_nivel_1', {})
YIELD nodeId, score
WITH gds.util.asNode(nodeId) AS n, score AS page_rank, ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n)-[r:accionista]->(e{entidad_principal:'si'})
RETURN n.name as accionista, page_rank, n.country_region as accionista_pais,
count(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END) as empresas_total,
string.join(collect(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END), '; ') as empresas
ORDER BY page_rank DESC
LIMIT 50
"

query_degree_accionistas_nivel_1 <- "
match (e{entidad_principal:'si'})<-[r:accionista]-(a)
RETURN a.name as accionista, count(r) as degree, a.country_region as accionista_pais,
string.join(collect(e.name), '; ') as empresas
ORDER BY degree DESC
LIMIT 50
"

query_degree_accionistas_extractive_nivel_1 <- "
WITH ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
match (e{entidad_principal:'si'})<-[r:accionista]-(a)
where e.industry_reclassified IN sectores
RETURN a.name as accionista, count(r) as degree, sum(r.value) as sum_value,
a.country_region as accionista_pais,
string.join(collect(e.name), '; ') as empresas
ORDER BY degree DESC
LIMIT 50
"

query_betweenness_accionistas_total <- "
CALL gds.betweenness.stream('accionistas_empresas_total', {})
YIELD nodeId, score
WITH gds.util.asNode(nodeId) AS n, score AS betweenness
MATCH (n)-[r:accionista*1..]->(e{entidad_principal:'si'})
RETURN n.name as accionista, betweenness, n.country_region as accionista_pais, n.entidad_principal as empresa_principal,
count(e.name) as empresas_total,
string.join(collect(e.name), '; ') as empresas
ORDER BY betweenness DESC
LIMIT 50
"

query_betweenness_accionistas_extractive_total <- "
CALL gds.betweenness.stream('accionistas_empresas_extractive_total', {})
YIELD nodeId, score
WITH gds.util.asNode(nodeId) AS n, score AS betweenness, ['Traditional Energy (Non-renewable Energy)', 'Mining'] AS sectores
MATCH (n)-[r:accionista*1..]->(e{entidad_principal:'si'})
RETURN n.name as accionista, betweenness, n.country_region as accionista_pais, n.entidad_principal as empresa_principal,
count(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END) as empresas_total,
string.join(collect(DISTINCT CASE WHEN e.industry_reclassified IN sectores THEN e.name END), '; ') as empresas
ORDER BY betweenness DESC
LIMIT 50
"
############### Ejecuto las Queries
result_query_page_rank_accionistas_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_page_rank_accionistas_total)
tabla_page_rank_accionistas_total <- convert_df(result_query_page_rank_accionistas_total, field_names = names(result_query_page_rank_accionistas_total[[1]]))
result_query_page_rank_accionistas_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_page_rank_accionistas_nivel_1)
tabla_page_rank_accionistas_nivel_1 <- convert_df(result_query_page_rank_accionistas_nivel_1, field_names = names(result_query_page_rank_accionistas_nivel_1[[1]]))
result_query_page_rank_accionistas_extractive_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_page_rank_accionistas_extractive_total)
tabla_page_rank_accionistas_extractive_total <-convert_df(result_query_page_rank_accionistas_extractive_total, field_names = names(result_query_page_rank_accionistas_extractive_total[[1]]))
result_query_page_rank_accionistas_extractive_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_page_rank_accionistas_extractive_nivel_1)
tabla_page_rank_accionistas_extractive_nivel_1 <- convert_df(result_query_page_rank_accionistas_extractive_nivel_1, field_names = names(result_query_page_rank_accionistas_extractive_nivel_1[[1]]))
result_query_degree_accionistas_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_degree_accionistas_nivel_1)
tabla_degree_accionistas_nivel_1 <- convert_df(result_query_degree_accionistas_nivel_1, field_names = names(result_query_degree_accionistas_nivel_1[[1]]))
result_query_degree_accionistas_extractive_nivel_1 <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_degree_accionistas_extractive_nivel_1)
tabla_degree_accionistas_extractive_nivel_1 <- convert_df(result_query_degree_accionistas_extractive_nivel_1, field_names = names(result_query_degree_accionistas_extractive_nivel_1[[1]]))
#result_query_betweenness_accionistas_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_betweenness_accionistas_total)
#tabla_betweenness_accionistas_total <- convert_df(result_query_betweenness_accionistas_total, field_names = names(result_query_betweenness_accionistas_total[[1]]))
result_query_betweenness_accionistas_extractive_total <- run_query("bolt://localhost:7687", user_neo4j, password_neo4j, query_betweenness_accionistas_extractive_total)
tabla_betweenness_accionistas_extractive_total <- convert_df(result_query_betweenness_accionistas_extractive_total, field_names = names(result_query_betweenness_accionistas_extractive_total[[1]]))
############## Guardo los resultados
qs_save(tabla_page_rank_accionistas_total, file = here::here("export", "tablas", "generales", "tabla_page_rank_accionistas_total.qs2"))
qs_save(tabla_page_rank_accionistas_nivel_1, file = here::here("export", "tablas", "generales", "tabla_page_rank_accionistas_nivel_1.qs2"))
qs_save(tabla_page_rank_accionistas_extractive_total, file = here::here("export", "tablas", "generales", "tabla_page_rank_accionistas_extractive_total.qs2"))
qs_save(tabla_page_rank_accionistas_extractive_nivel_1, file = here::here("export", "tablas", "generales", "tabla_page_rank_accionistas_extractive_nivel_1.qs2"))
qs_save(tabla_degree_accionistas_nivel_1, file = here::here("export", "tablas", "generales", "tabla_degree_accionistas_nivel_1.qs2"))
qs_save(tabla_degree_accionistas_extractive_nivel_1, file = here::here("export", "tablas", "generales", "tabla_degree_accionistas_extractive_nivel_1.qs2"))
#qs_save(tabla_betweenness_accionistas_total, file = here::here("export", "tablas", "generales", "tabla_betweenness_accionistas_total.qs2"))
qs_save(tabla_betweenness_accionistas_extractive_total, file = here::here("export", "tablas", "generales", "tabla_betweenness_accionistas_extractive_total.qs2"))

