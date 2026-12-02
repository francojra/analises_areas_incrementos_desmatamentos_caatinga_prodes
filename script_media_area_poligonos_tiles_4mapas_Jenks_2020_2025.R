# ============================================================
# AREA MEDIA DOS POLIGONOS DE INCREMENTO DO PRODES POR TILE
# Caatinga | Media 2020-2025 e ano de 2025
#
# QUATRO MAPAS:
# 1. Media da area dos poligonos por tile - 2020 a 2025 (km2)
# 2. Media da area dos poligonos por tile - 2020 a 2025 (ha)
# 3. Media da area dos poligonos por tile - 2025 (km2)
# 4. Media da area dos poligonos por tile - 2025 (ha)
#
# METODOLOGIA:
# - 2020-2025: media da area dos poligonos individuais dos seis anos,
#   agrupados por tile.
# - 2025: media da area dos poligonos individuais de 2025,
#   agrupados por tile.
# - A metrica e a area media por poligono, NAO a area total desmatada.
# - Campo area_km dos shapefiles PRODES em km2; hectares = km2 * 100.
# - Tiles sem poligonos no periodo ficam sem dado (cinza).
#
# CLASSIFICACAO:
# - Natural Breaks (Jenks), com ate seis classes.
# - Os mesmos intervalos sao usados para 2020-2025 e 2025,
#   permitindo comparar os periodos.
# - Os mapas em hectares usam os mesmos intervalos convertidos
#   de km2 para ha.
#
# CARTOGRAFIA:
# - Coordenadas geograficas (longitude e latitude).
# - Grade de coordenadas.
# - Seta do norte geografico/verdadeiro.
# - Sem titulo principal e sem barra de escala.
#
# IMPORTANTE:
# A seta representa o norte geografico, nao o norte magnetico.
# O norte magnetico exigiria aplicar a declinacao magnetica local
# para uma data de referencia.
# ============================================================


# 0. PACOTES --------------------------------------------------
pacotes <- c(
  "sf", "dplyr", "ggplot2", "patchwork",
  "readr", "RColorBrewer", "ggspatial", "classInt"
)

faltantes <- pacotes[
  !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
]
if (length(faltantes) > 0) {
  install.packages(faltantes)
}
invisible(lapply(pacotes, library, character.only = TRUE))


# 1. SELECIONAR A PASTA PRINCIPAL -----------------------------
# Selecione analises_areas_desmatamentos_prodes.
pasta_base <- utils::choose.dir(
  default = path.expand("~/Desktop"),
  caption = "Selecione a pasta analises_areas_desmatamentos_prodes"
)

if (is.na(pasta_base) || pasta_base == "") {
  stop("Nenhuma pasta foi selecionada.")
}

# Pasta de saida exclusiva para os resultados por tile.
# Os resultados por municipio nao serao sobrescritos.
pasta_saida <- file.path(
  pasta_base,
  "resultados_media_poligonos_por_tile_2020_2025"
)
dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)


# 2. CAMADA DE TILES ------------------------------------------
arquivo_tiles <- file.path(
  pasta_base,
  "regioes_mapeamento_cinturoes_tiles_bdc_caatinga.shp"
)

if (!file.exists(arquivo_tiles)) {
  stop("Shapefile de tiles nao encontrado: ", arquivo_tiles)
}

# Campo identificador confirmado na camada de tiles.
campo_tile <- "tile"

# SRC projetado para operacoes espaciais e apresentacao.
crs_mapa <- 5880


# 3. LER SHAPEFILES ANUAIS DO PRODES --------------------------
# Serao lidos os seis anos: 2020, 2021, 2022, 2023, 2024 e 2025.
ler_shp_ano <- function(ano, pasta_base) {

  pasta_ano <- file.path(
    pasta_base,
    paste0("incremento_prodes", ano)
  )

  if (!dir.exists(pasta_ano)) {
    stop("Pasta nao encontrada: ", pasta_ano)
  }

  arquivos_shp <- list.files(
    pasta_ano,
    pattern = "\\.shp$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(arquivos_shp) != 1) {
    stop(
      "Era esperado exatamente um shapefile na pasta ",
      pasta_ano, ". Encontrados: ", length(arquivos_shp)
    )
  }

  message("Lendo PRODES ", ano, "...")
  x <- sf::st_read(arquivos_shp, quiet = TRUE)

  if (!"area_km" %in% names(x)) {
    stop(
      "Campo area_km nao encontrado no ano ", ano,
      ". Campos: ", paste(names(x), collapse = ", ")
    )
  }

  x |>
    dplyr::mutate(
      ano_arquivo = as.integer(ano),
      area_km2 = as.numeric(area_km)
    ) |>
    dplyr::filter(
      !is.na(area_km2),
      is.finite(area_km2),
      area_km2 > 0
    )
}

anos <- 2020:2025

lista_incrementos <- lapply(
  anos,
  ler_shp_ano,
  pasta_base = pasta_base
)

incrementos <- dplyr::bind_rows(lista_incrementos)

cat("\nQuantidade de poligonos lidos por ano:\n")
print(table(incrementos$ano_arquivo))


# 4. LER E PREPARAR TILES -------------------------------------
tiles <- sf::st_read(arquivo_tiles, quiet = TRUE)

if (!campo_tile %in% names(tiles)) {
  stop(
    "Campo '", campo_tile, "' nao encontrado na camada de tiles. ",
    "Campos disponiveis: ", paste(names(tiles), collapse = ", ")
  )
}

tiles <- tiles |>
  sf::st_make_valid() |>
  sf::st_transform(crs_mapa) |>
  dplyr::mutate(
    id_tile = as.character(.data[[campo_tile]])
  )

if (any(is.na(tiles$id_tile) | tiles$id_tile == "")) {
  stop("Ha tiles sem identificador no campo ", campo_tile, ".")
}

if (anyDuplicated(tiles$id_tile)) {
  stop(
    "O campo ", campo_tile,
    " possui identificadores repetidos. Verifique a camada de tiles."
  )
}

incrementos <- incrementos |>
  sf::st_make_valid() |>
  sf::st_transform(crs_mapa)

cat("\nTiles lidos:", nrow(tiles), "\n")


# 5. ASSOCIAR CADA POLIGONO A UM TILE -------------------------
# Cada poligono e atribuido a um unico tile pelo ponto interno.
# Isso evita contar o mesmo poligono em dois tiles quando cruza limites.

pontos <- sf::st_sf(
  id_poligono = seq_len(nrow(incrementos)),
  geometry = sf::st_point_on_surface(sf::st_geometry(incrementos))
)

tiles_ref <- tiles |>
  dplyr::select(id_tile)

associacao <- sf::st_join(
  pontos,
  tiles_ref,
  join = sf::st_within,
  left = TRUE
)

if (anyDuplicated(associacao$id_poligono)) {
  stop(
    "Ha tiles sobrepostos: algum poligono foi associado a mais de um tile. ",
    "Verifique a camada de tiles."
  )
}

atributos_incremento <- incrementos |>
  sf::st_drop_geometry() |>
  dplyr::mutate(id_poligono = dplyr::row_number()) |>
  dplyr::select(id_poligono, ano_arquivo, area_km2)

dados <- associacao |>
  sf::st_drop_geometry() |>
  dplyr::left_join(atributos_incremento, by = "id_poligono")

n_sem_tile <- sum(is.na(dados$id_tile))
cat(
  "\nPoligonos associados a tiles:",
  sum(!is.na(dados$id_tile)), "de", nrow(incrementos), "\n"
)
cat("Poligonos sem tile associado:", n_sem_tile, "\n")

dados <- dados |>
  dplyr::filter(!is.na(id_tile))


# 6. CALCULAR MEDIA DA AREA DOS POLIGONOS ---------------------
# Seis anos: media de todos os poligonos de 2020-2025
# agrupados por tile.
media_6anos <- dados |>
  dplyr::group_by(id_tile) |>
  dplyr::summarise(
    area_media_km2 = mean(area_km2, na.rm = TRUE),
    n_poligonos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    area_media_ha = area_media_km2 * 100
  )

# Apenas os poligonos do ano de 2025.
media_2025 <- dados |>
  dplyr::filter(ano_arquivo == 2025) |>
  dplyr::group_by(id_tile) |>
  dplyr::summarise(
    area_media_km2 = mean(area_km2, na.rm = TRUE),
    n_poligonos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    area_media_ha = area_media_km2 * 100
  )

# Exportar tabelas com os valores e o numero de poligonos por tile.
readr::write_csv(
  media_6anos,
  file.path(pasta_saida, "media_area_poligonos_tiles_2020_2025.csv")
)

readr::write_csv(
  media_2025,
  file.path(pasta_saida, "media_area_poligonos_tiles_2025.csv")
)


# 7. JUNTAR ESTATISTICAS AOS LIMITES DOS TILES ----------------
mapa_6anos <- dplyr::left_join(
  tiles, media_6anos, by = "id_tile"
)

mapa_2025 <- dplyr::left_join(
  tiles, media_2025, by = "id_tile"
)


# 8. NATURAL BREAKS (JENKS) ----------------------------------
# Os intervalos sao calculados com os valores dos dois periodos
# combinados. A mesma classificacao e aplicada aos dois periodos.
# Os intervalos em hectares sao a conversao dos intervalos em km2.

valores_jenks <- c(
  mapa_6anos$area_media_km2,
  mapa_2025$area_media_km2
)

valores_jenks <- valores_jenks[
  is.finite(valores_jenks) & !is.na(valores_jenks)
]

if (length(unique(valores_jenks)) < 2) {
  stop("Variacao insuficiente nos valores para classificacao Jenks.")
}

n_classes <- min(6, length(unique(valores_jenks)))

breaks_km2 <- sort(unique(
  classInt::classIntervals(
    valores_jenks,
    n = n_classes,
    style = "jenks"
  )$brks
))

if (length(breaks_km2) < 2) {
  stop("Nao foi possivel gerar intervalos de classes Jenks.")
}

breaks_ha <- breaks_km2 * 100

formatar <- function(x, casas = 3) {
  format(
    round(x, casas),
    decimal.mark = ",",
    big.mark = ".",
    nsmall = casas,
    trim = TRUE,
    scientific = FALSE
  )
}

rotulos_km2 <- paste0(
  formatar(head(breaks_km2, -1)),
  " – ",
  formatar(tail(breaks_km2, -1))
)

rotulos_ha <- paste0(
  formatar(head(breaks_ha, -1), 1),
  " – ",
  formatar(tail(breaks_ha, -1), 1)
)

n_intervalos <- length(breaks_km2) - 1

cores <- RColorBrewer::brewer.pal(9, "YlOrRd")[
  seq_len(n_intervalos) + 1
]

classificar <- function(x, breaks, rotulos) {
  cut(
    x,
    breaks = breaks,
    include.lowest = TRUE,
    right = TRUE,
    labels = rotulos
  )
}

mapa_6anos$classe_km2 <- classificar(
  mapa_6anos$area_media_km2,
  breaks_km2,
  rotulos_km2
)

mapa_2025$classe_km2 <- classificar(
  mapa_2025$area_media_km2,
  breaks_km2,
  rotulos_km2
)

mapa_6anos$classe_ha <- classificar(
  mapa_6anos$area_media_ha,
  breaks_ha,
  rotulos_ha
)

mapa_2025$classe_ha <- classificar(
  mapa_2025$area_media_ha,
  breaks_ha,
  rotulos_ha
)


# 9. FUNCAO PARA CONSTRUIR MAPAS ------------------------------
# Inclui coordenadas geograficas e seta do norte verdadeiro.
# A legenda mantem todas as classes, mesmo quando alguma nao
# possui tiles naquela camada.

fazer_mapa <- function(camada, campo_classe, rotulos,
                       subtitulo, titulo_legenda) {

  ggplot2::ggplot(camada) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = .data[[campo_classe]]),
      color = "grey40",
      linewidth = 0.12,
      show.legend = TRUE
    ) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(cores, rotulos),
      breaks = rotulos,
      drop = FALSE,
      na.value = "grey90",
      name = titulo_legenda
    ) +
    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      style = ggspatial::north_arrow_fancy_orienteering,
      height = grid::unit(0.85, "cm"),
      width = grid::unit(0.85, "cm"),
      pad_x = grid::unit(0.25, "cm"),
      pad_y = grid::unit(0.25, "cm")
    ) +
    ggplot2::coord_sf(
      crs = sf::st_crs(crs_mapa),
      datum = sf::st_crs(4674),
      label_axes = list(bottom = "E", left = "N"),
      expand = TRUE
    ) +
    ggplot2::labs(
      title = NULL,
      subtitle = subtitulo,
      x = "Longitude",
      y = "Latitude"
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_line(
        color = "grey80",
        linewidth = 0.25
      ),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(
        size = 7,
        color = "grey25"
      ),
      axis.title = ggplot2::element_text(
        size = 8,
        face = "bold"
      ),
      plot.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_text(
        size = 11,
        face = "bold"
      ),
      legend.title = ggplot2::element_text(
        size = 8,
        face = "bold"
      ),
      legend.text = ggplot2::element_text(size = 7),
      legend.key.height = grid::unit(0.4, "cm"),
      plot.margin = ggplot2::margin(8, 8, 8, 8)
    )
}


# 10. GERAR OS QUATRO MAPAS ----------------------------------
p1 <- fazer_mapa(
  mapa_6anos,
  "classe_km2",
  rotulos_km2,
  "Média da área dos polígonos de incremento por tile — 2020 a 2025",
  "Área média\n(km²/polígono)"
)

p2 <- fazer_mapa(
  mapa_6anos,
  "classe_ha",
  rotulos_ha,
  "Média da área dos polígonos de incremento por tile — 2020 a 2025",
  "Área média\n(ha/polígono)"
)

p3 <- fazer_mapa(
  mapa_2025,
  "classe_km2",
  rotulos_km2,
  "Média da área dos polígonos de incremento por tile — 2025",
  "Área média\n(km²/polígono)"
)

p4 <- fazer_mapa(
  mapa_2025,
  "classe_ha",
  rotulos_ha,
  "Média da área dos polígonos de incremento por tile — 2025",
  "Área média\n(ha/polígono)"
)


# 11. SALVAR OS QUATRO MAPAS INDIVIDUAIS ----------------------
ggplot2::ggsave(
  file.path(pasta_saida, "media_2020_2025_tiles_km2.png"),
  p1, width = 10, height = 9, dpi = 300, bg = "white"
)

ggplot2::ggsave(
  file.path(pasta_saida, "media_2020_2025_tiles_ha.png"),
  p2, width = 10, height = 9, dpi = 300, bg = "white"
)

ggplot2::ggsave(
  file.path(pasta_saida, "media_2025_tiles_km2.png"),
  p3, width = 10, height = 9, dpi = 300, bg = "white"
)

ggplot2::ggsave(
  file.path(pasta_saida, "media_2025_tiles_ha.png"),
  p4, width = 10, height = 9, dpi = 300, bg = "white"
)


# 12. COMPOSICAO DOS QUATRO MAPAS -----------------------------
composicao <- (p1 | p2) / (p3 | p4) +
  patchwork::plot_layout(guides = "collect") +
  patchwork::plot_annotation(
    subtitle = paste(
      "Área média dos polígonos de incremento do PRODES por tile",
      "| Média 2020–2025 e ano de 2025"
    ),
    caption = paste(
      "Fonte: PRODES/INPE. Classificação: Natural Breaks (Jenks).",
      "Os mapas em hectares e km² representam os mesmos valores convertidos."
    ),
    theme = ggplot2::theme(
      plot.subtitle = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.caption = ggplot2::element_text(size = 8)
    )
  ) &
  ggplot2::theme(legend.position = "right")

print(composicao)

ggplot2::ggsave(
  file.path(
    pasta_saida,
    "composicao_4_mapas_media_poligonos_tiles.png"
  ),
  composicao,
  width = 18,
  height = 14,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  file.path(
    pasta_saida,
    "composicao_4_mapas_media_poligonos_tiles.pdf"
  ),
  composicao,
  width = 18,
  height = 14,
  bg = "white"
)


# 13. RESUMO FINAL --------------------------------------------
cat("\n============================================\n")
cat("PROCESSAMENTO CONCLUIDO\n")
cat("============================================\n")
cat("Poligonos PRODES processados:", nrow(incrementos), "\n")
cat("Tiles na camada:", nrow(tiles), "\n")
cat(
  "Tiles com dados em 2020-2025:",
  sum(!is.na(mapa_6anos$area_media_km2)), "\n"
)
cat(
  "Tiles com dados em 2025:",
  sum(!is.na(mapa_2025$area_media_km2)), "\n"
)
cat("Classes Jenks:", n_intervalos, "\n")
cat("Pasta de saida:", pasta_saida, "\n")
cat("============================================\n")

