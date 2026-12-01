library(dplyr)
#library(neo4r)
library(visNetwork)
library(bolt4jr)
library(reticulate)
library(readxl)

#Paraísos fiscales según la Tax Justice Network
#Disponible en https://cthi.taxjustice.net/full-list

cthi_2026 <- tibble::tribble(
  ~country,                   ~rank, ~haven_score, ~gsw_txt, ~cthi_value, ~cthi_share_txt,
  "British Virgin Islands",       1, 100, "2.5%",  2915, "7.0%",
  "Cayman Islands",               2, 100, "2.2%",  2793, "6.7%",
  "Bermuda",                      3, 100, "1.1%",  2252, "5.4%",
  "Switzerland",                  4,  89, "2.7%",  2116, "5.1%",
  "Singapore",                    5,  87, "3.4%",  2098, "5.1%",
  "Hong Kong",                    6,  78, "6.6%",  1896, "4.6%",
  "Netherlands",                  7,  74, "8.7%",  1790, "4.3%",
  "Jersey",                       8, 100, "0.5%",  1760, "4.3%",
  "Ireland",                      9,  78, "2.7%",  1407, "3.4%",
  "Luxembourg",                  10,  69, "7.0%",  1374, "3.3%",
  "Bahamas",                     11, 100, "0.2%",  1342, "3.2%",
  "Guernsey",                    12, 100, "0.2%",  1151, "2.8%",
  "Isle of Man",                 13, 100, "0.1%",  1138, "2.7%",
  "United Arab Emirates",        14,  86, "0.5%",  1065, "2.6%",
  "Cyprus",                      15,  79, "0.9%",  1054, "2.5%",
  "Mauritius",                   16,  80, "0.7%",   954, "2.3%",
  "Malta",                       17,  77, "0.9%",   953, "2.3%",
  "China",                       18,  62, "6.6%",   943, "2.3%",
  "United Kingdom",              19,  61, "6.8%",   916, "2.2%",
  "France",                      20,  63, "2.7%",   748, "1.8%",
  "Germany",                     21,  56, "3.7%",   592, "1.4%",
  "Belgium",                     22,  62, "1.4%",   560, "1.4%",
  "Spain",                       23,  60, "1.7%",   542, "1.3%",
  "Sweden",                      24,  60, "1.1%",   472, "1.1%",
  "USA",                         25,  45, "13.5%",  458, "1.1%",
  "Hungary",                     26,  65, "0.5%",   456, "1.1%",
  "Panama",                      27,  72, "0.1%",   424, "1.0%",
  "Mexico",                      28,  58, "0.9%",   406, "1.0%",
  "Curacao",                     29,  72, "0.1%",   330, "0.8%",
  "Poland",                      30,  59, "0.4%",   313, "0.8%",
  "Liechtenstein",               31,  67, "0.1%",   307, "0.7%",
  "Costa Rica",                  32,  71, "0.1%",   303, "0.7%",
  "Gibraltar",                   33,  67, "0.1%",   276, "0.7%",
  "Anguilla",                    34, 100, "<0.1%",  272, "0.7%",
  "Finland",                     35,  57, "0.3%",   260, "0.6%",
  "Estonia",                     36,  68, "0.1%",   257, "0.6%",
  "Turks and Caicos Islands",    37, 100, "<0.1%",  256, "0.6%",
  "Austria",                     38,  52, "0.6%",   254, "0.6%",
  "Latvia",                      39,  71, "<0.1%",  254, "0.6%",
  "Italy",                       40,  48, "1.2%",   245, "0.6%",
  "Czech Republic",              41,  55, "0.3%",   233, "0.6%",
  "Romania",                     42,  58, "0.1%",   211, "0.5%",
  "Denmark",                     43,  49, "0.5%",   190, "0.5%",
  "Liberia",                     44,  67, "<0.1%",  189, "0.5%",
  "Bulgaria",                    45,  60, "0.1%",   187, "0.5%",
  "Seychelles",                  46,  70, "<0.1%",  182, "0.4%",
  "Lebanon",                     47,  72, "<0.1%",  170, "0.4%",
  "Macao",                       48,  57, "0.1%",   165, "0.4%",
  "Taiwan",                      49,  49, "0.2%",   157, "0.4%",
  "South Africa",                50,  47, "0.3%",   145, "0.4%",
  "Lithuania",                   51,  56, "0.1%",   141, "0.3%",
  "Aruba",                       52,  71, "<0.1%",  135, "0.3%",
  "Portugal",                    53,  45, "0.3%",   127, "0.3%",
  "Greece",                      54,  50, "0.1%",   126, "0.3%",
  "Slovakia",                    55,  51, "0.1%",   126, "0.3%",
  "Croatia",                     56,  51, "0.1%",   118, "0.3%",
  "Monaco",                      57,  66, "<0.1%",  102, "0.2%",
  "Kenya",                       58,  56, "<0.1%",  100, "0.2%",
  "Ghana",                       59,  54, "<0.1%",   86, "0.2%",
  "Andorra",                     60,  62, "<0.1%",   80, "0.2%",
  "Slovenia",                    61,  47, "<0.1%",   72, "0.2%",
  "Peru",                        62,  42, "0.1%",    72, "0.2%",
  "Botswana",                    63,  53, "<0.1%",   67, "0.2%",
  "Montserrat",                  64,  64, "<0.1%",   63, "0.2%",
  "Brazil",                      65,  30, "0.9%",    56, "0.1%",
  "Argentina",                   66,  35, "0.2%",    53, "0.1%",
  "Tanzania",                    67,  47, "<0.1%",   49, "0.1%",
  "Ecuador",                     68,  43, "<0.1%",   45, "0.1%",
  "San Marino",                  69,  60, "<0.1%",   38, "0.1%",
  "Gambia",                      70,  45, "<0.1%",   14, "<0.1%"
) |>
  dplyr::mutate(
    # Proporciones numéricas (0–1); "<0.1%" queda como NA
    gsw        = suppressWarnings(readr::parse_number(gsw_txt, na = "<0.1%")) / 100,
    cthi_share = suppressWarnings(readr::parse_number(cthi_share_txt, na = "<0.1%")) / 100,
    # Nombres alineados con tu columna de países
    country = dplyr::recode(country, "USA" = "United States", "China" = "China (Mainland)")
  )


#Archivo con variables y funciones auxiliares para el markdown que genera los datos en formato html

columnas_tabla_empresas <- c("name", "country_region", "industry_reclassified_2", "total_revenue", "employees", "market_cap")
variables_financieras_seleccionadas <- c("total revenue", "market capitalization", "total assets")


colores_industria <- c(
  "Food"                      = "#e6550d",  # naranja
  "Finance"                   = "#3182bd",  # azul
  "Real Estate/Construction"  = "#756bb1",  # púrpura
  "Commerce"                  = "#e6ab02",  # dorado/mostaza
  "Telecommunication"         = "#1b9e77",  # verde azulado (teal)
  "Productive Industry"       = "#a50026",  # rojo oscuro/vino
  "Utilities"                 = "#33a02c",  # verde
  "Extractive Industry"       = "#a6761d",  # marrón
  "Transport and Logistics"   = "#e7298a",  # magenta/rosado fuerte
  "Government Finance"        = "#08519c",  # azul marino (más oscuro que Finance)
  "Mining"                    = "#636363",  # gris oscuro
  "Government"                = "#cab2d6",  # lavanda (distinto del púrpura de Real Estate)
  "Other"                     = "#bdbdbd",  # gris claro
  "Agroindustry"              = "#b2df8a"   # verde lima (distinto del verde de Utilities)
)

colores_industria_2 <- c(
  "Mining"                                    = "#e6550d",  # naranja
  "Traditional Energy (Non-renewable Energy)" = "#3182bd",  # azul
  "Extractive Industries"                     = "#e6550d",  # naranja
  "Renewable Energy"                          = "#756bb1",  # púrpura
  "Fishing & Farming"                         = "#e6ab02",  # dorado/mostaza
  "Forestry"                                  = "#1b9e77",  # verde azulado (teal)
  "Food"                                      = "#a50026",  # rojo oscuro/vino
  "Beverages"                                 = "#33a02c",  # verde
  "Manufacturing"                             = "#a6761d",  # marrón
  "Biotechnology"                             = "#e7298a",  # magenta/rosado fuerte
  "Electronics"                               = "#08519c",  # azul marino
  "Machinery Manufacturing"                   = "#636363",  # gris oscuro
  "Chemicals"                                 = "#cab2d6",  # lavanda
  "Utilities"                                 = "#bdbdbd",  # gris claro
  "Investment Companies"                      = "#b2df8a",  # verde lima
  "Banking"                                   = "#17becf",  # cian
  "Corporate Financial Service Industry"      = "#9ecae1",  # celeste
  "Trusts and Funds"                          = "#54278f",  # violeta oscuro
  "Insurance"                                 = "#fb9a99",  # salmón
  "Construction"                              = "#fdbf6f",  # melocotón
  "Real Estate"                               = "#80cdc1",  # verde agua
  "Retail and Commerce"                       = "#e31a1c",  # rojo vivo
  "Transport and Logistics"                   = "#01665e",  # verde petróleo
  "Business Support"                          = "#dfc27d",  # arena
  "Media"                                     = "#b15928",  # óxido
  "Telecommunication"                         = "#7a0177",  # ciruela
  "Leisure"                                   = "#ffed6f",  # amarillo claro
  "Healthcare"                                = "#f781bf",  # rosa
  "Others"                                    = "#969696"   # gris medio
)

colores_condiciones_empresas <- c(
  "sin sector asignado"                            = "#636363",  # gris oscuro
  "matriz y filiales del sector"                   = "#33a02c",  # verde
  "solo matriz del sector"                         = "#17becf",  # cian
  "solo filiales del sector"                       = "#7a0177",  # ciruela
  "ni matriz ni filiales del sector"               = "#e7298a"  # magenta/rosado fuerte
)

# Función generadora del filtro de rango (reutilizable para varias columnas numéricas)
range_filter <- function(table_id) {
  function(values, name) {
    min_var <- paste0("min_", name)
    max_var <- paste0("max_", name)
    
    tagList(
      tags$input(
        type = "number",
        placeholder = "Mín",
        style = "width:48%; margin-right:4%; font-size:12px;",
        oninput = sprintf(
          "window.%s = this.value === '' ? undefined : Number(this.value);
           Reactable.setFilter('%s', '%s', { min: window.%s, max: window.%s });",
          min_var, table_id, name, min_var, max_var
        )
      ),
      tags$input(
        type = "number",
        placeholder = "Máx",
        style = "width:48%; font-size:12px;",
        oninput = sprintf(
          "window.%s = this.value === '' ? undefined : Number(this.value);
           Reactable.setFilter('%s', '%s', { min: window.%s, max: window.%s });",
          max_var, table_id, name, min_var, max_var
        )
      )
    )
  }
}

# filterMethod correspondiente, que ahora recibe un objeto {min, max} en vez de un solo valor
filtro_rango_js <- JS("function(rows, columnId, filterValue) {
  return rows.filter(function(row) {
    var valor = row.values[columnId]
    if (filterValue === undefined) return true
    if (filterValue.min !== undefined && valor < filterValue.min) return false
    if (filterValue.max !== undefined && valor > filterValue.max) return false
    return true
  })
}")

personalized_bar <- function(column, tabla, color) {
  formatting_function <- if (column %in% c("total_revenue", "market_cap", "sum_ingresos_totales", "sum_cap_mercado")) {
    scales::label_number(
      suffix = 'B',
      scale = 1e-9,
      accuracy = 0.1,
      big.mark = ','
    )
  } else {
    scales::label_comma(
      accuracy = if (column == 'pop_per_km2') 1 else 0.01
    )
  }
  bar_max_value <- if (column %in% c("total_revenue", "market_cap", "sum_ingresos_totales", "sum_cap_mercado")) {
    max(tabla[,column], na.rm = TRUE)
  } else {
    NULL
  }
  bar_min_value <- if (column %in% c("total_revenue", "market_cap", "sum_ingresos_totales", "sum_cap_mercado")) {
    0
  } else {
    NULL
  } 
  data_bars(
    data = tabla |> select(any_of(column)),
    text_position = 'above',
    bar_height = 20,
    number_fmt = formatting_function,
    fill_color = color,
    max_value = bar_max_value,
    min_value = bar_min_value
  )
}

refinaAccionistasPrincipales <- function(
    tabla_accionistas_in,
    tabla_empresas,
    ruta_archivo_1 = here::here("tablas_input", "auxiliares", "tabla_info_accionistas.xlsx"),
    ruta_archivo_2 = here::here("tablas_input", "auxiliares", "accionistas_principales_refinado.xlsx")
    ){
  
  tabla_accionistas <- tabla_accionistas_in
  tabla_info_accionistas <- read_excel(ruta_archivo_1) %>%
    mutate(
      investor_name = parseaNombres(investor_name)
    )
  
  tabla_accionistas_refinado <- read_excel(ruta_archivo_2) %>%
    mutate(
      investor_name = parseaNombres(investor_name)
    )
  
  tabla_accionistas_filtrada <- tabla_accionistas %>%
    arrange(investor_name) %>%
    inner_join(tabla_info_accionistas %>%
      select(
        investor_name, ownership_structure, ownership_specific, ownership_family, principal_activity, finance, country, region
        ),
      by = "investor_name") %>%
    inner_join(tabla_empresas %>% select(name, industry_reclassified_2), by = c("empresa_principal" = "name")) %>%
    left_join(tabla_accionistas_refinado %>%
                select(investor_name, mod_ownership_structure, mod_ownership_specific, mod_ownership_holder_or_family),
              by = "investor_name"
              ) %>%
    rename(
      ownership_holder_or_family = ownership_family
    ) %>%
    mutate(
      ownership_structure = mod_ownership_structure,
      ownership_specific = mod_ownership_specific,
      ownership_holder_or_family = mod_ownership_holder_or_family
           ) %>%
    select(-c(mod_ownership_structure, mod_ownership_specific, mod_ownership_holder_or_family))
  
  return(tabla_accionistas_filtrada)
}





