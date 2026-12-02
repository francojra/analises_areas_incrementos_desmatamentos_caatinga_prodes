# ============================================================
# AREA MEDIA DOS POLIGONOS DE INCREMENTO DO PRODES POR MUNICIPIO
# Periodos: media 2020-2025 e media de 2025
# Quatro mapas: cada periodo em km2 e em hectares
# Estatistica: media da area dos poligonos individuais por municipio.
# Classificacao: Natural Breaks (Jenks), com intervalos comuns aos periodos.
# Norte: seta do norte geografico/verdadeiro. Norte magnetico exige
# declinacao local e data especifica; nao e representado por esta seta.
# ============================================================

# 0. PACOTES
pacotes <- c("sf", "dplyr", "ggplot2", "patchwork", "readr",
             "scales", "RColorBrewer", "ggspatial", "classInt")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes)
invisible(lapply(pacotes, library, character.only = TRUE))

# 1. SELECIONAR A PASTA PRINCIPAL
pasta_base <- utils::choose.dir(
  default = path.expand("~/Desktop"),
  caption = "Selecione analises_areas_desmatamentos_prodes"
)
if (is.na(pasta_base) || pasta_base == "") stop("Nenhuma pasta selecionada.")

pasta_saida <- file.path(pasta_base, "resultados_media_poligonos_por_municipio_2020_2025")
dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

# 2. CAMADA MUNICIPAL E CAMPOS CONFIRMADOS
arquivo_municipios <- file.path(pasta_base, "municipios_caatinga.shp")
if (!file.exists(arquivo_municipios)) stop("Nao encontrei: ", arquivo_municipios)
campo_municipio <- "CD_MUN"
campo_nome <- "NM_MUN"
crs_mapa <- 5880

# 3. LER SHAPEFILES PRODES 2020-2025
ler_shp_ano <- function(ano) {
  pasta_ano <- file.path(pasta_base, paste0("incremento_prodes", ano))
  if (!dir.exists(pasta_ano)) stop("Pasta nao encontrada: ", pasta_ano)
  shp <- list.files(pasta_ano, pattern = "\\.shp$", recursive = TRUE,
                    full.names = TRUE, ignore.case = TRUE)
  if (length(shp) != 1) stop("Esperava um .shp em ", pasta_ano,
                             "; encontrados: ", length(shp))
  x <- sf::st_read(shp, quiet = TRUE)
  if (!"area_km" %in% names(x)) stop("Campo area_km ausente no ano ", ano)
  x |>
    dplyr::mutate(ano_arquivo = as.integer(ano),
                  area_km2 = as.numeric(area_km)) |>
    dplyr::filter(!is.na(area_km2), is.finite(area_km2), area_km2 > 0)
}
anos <- 2020:2025
incrementos <- dplyr::bind_rows(lapply(anos, ler_shp_ano))
cat("Poligonos por ano:\n")
print(table(incrementos$ano_arquivo))

# 4. LER E PREPARAR MUNICIPIOS
municipios <- sf::st_read(arquivo_municipios, quiet = TRUE)
if (!campo_municipio %in% names(municipios)) {
  stop("Campo CD_MUN nao encontrado. Campos: ", paste(names(municipios), collapse = ", "))
}
if (!campo_nome %in% names(municipios)) campo_nome <- campo_municipio

municipios <- municipios |>
  sf::st_make_valid() |>
  sf::st_transform(crs_mapa) |>
  dplyr::mutate(
    id_municipio = as.character(.data[[campo_municipio]]),
    nome_municipio = as.character(.data[[campo_nome]])
  )
incrementos <- incrementos |>
  sf::st_make_valid() |>
  sf::st_transform(crs_mapa)

# 5. ASSOCIAR CADA POLIGONO A UM MUNICIPIO PELO PONTO INTERNO
pontos <- sf::st_sf(
  id_poligono = seq_len(nrow(incrementos)),
  geometry = sf::st_point_on_surface(sf::st_geometry(incrementos))
)
associacao <- sf::st_join(
  pontos,
  municipios |> dplyr::select(id_municipio),
  join = sf::st_within,
  left = TRUE
)
if (anyDuplicated(associacao$id_poligono)) {
  stop("Ha municipios sobrepostos; verifique a camada municipal.")
}
atributos <- incrementos |>
  sf::st_drop_geometry() |>
  dplyr::mutate(id_poligono = dplyr::row_number()) |>
  dplyr::select(id_poligono, ano_arquivo, area_km2)
dados <- associacao |>
  sf::st_drop_geometry() |>
  dplyr::left_join(atributos, by = "id_poligono")
cat("Poligonos sem municipio:", sum(is.na(dados$id_municipio)), "\n")
dados <- dados |> dplyr::filter(!is.na(id_municipio))

# 6. MEDIA DA AREA DOS POLIGONOS POR MUNICIPIO
# Seis anos: media de todos os poligonos de 2020-2025 agrupados por municipio.
media_5anos <- dados |>
  dplyr::group_by(id_municipio) |>
  dplyr::summarise(
    area_media_km2 = mean(area_km2, na.rm = TRUE),
    n_poligonos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(area_media_ha = area_media_km2 * 100)

# Apenas poligonos de 2025.
media_2025 <- dados |>
  dplyr::filter(ano_arquivo == 2025) |>
  dplyr::group_by(id_municipio) |>
  dplyr::summarise(
    area_media_km2 = mean(area_km2, na.rm = TRUE),
    n_poligonos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(area_media_ha = area_media_km2 * 100)

readr::write_csv(media_5anos, file.path(pasta_saida, "media_area_poligonos_municipios_2020_2025.csv"))
readr::write_csv(media_2025, file.path(pasta_saida, "media_area_poligonos_municipios_2025.csv"))

mapa_5anos <- dplyr::left_join(municipios, media_5anos, by = "id_municipio")
mapa_2025 <- dplyr::left_join(municipios, media_2025, by = "id_municipio")

# 7. NATURAL BREAKS (JENKS) - INTERVALOS COMUNS AOS DOIS PERIODOS
valores <- c(mapa_5anos$area_media_km2, mapa_2025$area_media_km2)
valores <- valores[is.finite(valores)]
if (length(unique(valores)) < 2) stop("Variacao insuficiente para Jenks.")
n_classes <- min(6, length(unique(valores)))
breaks_km2 <- sort(unique(classInt::classIntervals(
  valores, n = n_classes, style = "jenks"
)$brks))
if (length(breaks_km2) < 2) stop("Nao foi possivel gerar classes Jenks.")
breaks_ha <- breaks_km2 * 100

fmt <- function(x, digits = 3) {
  format(round(x, digits), decimal.mark = ",", big.mark = ".",
         nsmall = digits, trim = TRUE, scientific = FALSE)
}
rot_km2 <- paste0(fmt(head(breaks_km2, -1)), " – ", fmt(tail(breaks_km2, -1)))
rot_ha <- paste0(fmt(head(breaks_ha, -1), 1), " – ", fmt(tail(breaks_ha, -1), 1))
n_intervalos <- length(breaks_km2) - 1
cores <- RColorBrewer::brewer.pal(9, "YlOrRd")[seq_len(n_intervalos) + 1]

classificar <- function(x, breaks, labels) {
  cut(x, breaks = breaks, include.lowest = TRUE, right = TRUE, labels = labels)
}
mapa_5anos$classe_km2 <- classificar(mapa_5anos$area_media_km2, breaks_km2, rot_km2)
mapa_2025$classe_km2 <- classificar(mapa_2025$area_media_km2, breaks_km2, rot_km2)
mapa_5anos$classe_ha <- classificar(mapa_5anos$area_media_ha, breaks_ha, rot_ha)
mapa_2025$classe_ha <- classificar(mapa_2025$area_media_ha, breaks_ha, rot_ha)

# 8. FUNCAO DE MAPA: SUBTITULO, EIXOS/COORDENADAS E SETA NORTE
# A seta indica norte geografico verdadeiro, nao norte magnetico.
fazer_mapa <- function(camada, campo_classe, rotulos, subtitulo, legenda) {
  ggplot2::ggplot(camada) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = .data[[campo_classe]]),
      color = "grey40", linewidth = 0.08,
      show.legend = TRUE
    ) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(cores, rotulos),
      breaks = rotulos, drop = FALSE, na.value = "grey90",
      name = legenda
    ) +
    ggspatial::annotation_north_arrow(
      location = "tr", which_north = "true",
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
      title = NULL, subtitle = subtitulo,
      x = "Longitude", y = "Latitude"
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_line(color = "grey80", linewidth = 0.25),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 7, color = "grey25"),
      axis.title = ggplot2::element_text(size = 8, face = "bold"),
      plot.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_text(size = 11, face = "bold"),
      legend.title = ggplot2::element_text(size = 8, face = "bold"),
      legend.text = ggplot2::element_text(size = 7),
      legend.key.height = grid::unit(0.4, "cm"),
      plot.margin = ggplot2::margin(8, 8, 8, 8)
    )
}

# 9. QUATRO MAPAS: 2 PERIODOS x 2 UNIDADES
p1 <- fazer_mapa(
  mapa_5anos, "classe_km2", rot_km2,
  "Média da área dos polígonos por município — 2020 a 2025",
  "Área média\n(km²/polígono)"
)
p2 <- fazer_mapa(
  mapa_5anos, "classe_ha", rot_ha,
  "Média da área dos polígonos por município — 2020 a 2025",
  "Área média\n(ha/polígono)"
)
p3 <- fazer_mapa(
  mapa_2025, "classe_km2", rot_km2,
  "Média da área dos polígonos por município — 2025",
  "Área média\n(km²/polígono)"
)
p4 <- fazer_mapa(
  mapa_2025, "classe_ha", rot_ha,
  "Média da área dos polígonos por município — 2025",
  "Área média\n(ha/polígono)"
)

# 10. EXPORTAR MAPAS INDIVIDUAIS
ggplot2::ggsave(file.path(pasta_saida, "media_2020_2025_municipios_km2.png"),
                p1, width = 10, height = 9, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(pasta_saida, "media_2020_2025_municipios_ha.png"),
                p2, width = 10, height = 9, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(pasta_saida, "media_2025_municipios_km2.png"),
                p3, width = 10, height = 9, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(pasta_saida, "media_2025_municipios_ha.png"),
                p4, width = 10, height = 9, dpi = 300, bg = "white")

# 11. COMPOSICAO FINAL
composicao <- (p1 | p2) / (p3 | p4) +
  patchwork::plot_layout(guides = "collect") +
  patchwork::plot_annotation(
    subtitle = "Área média dos polígonos de incremento do PRODES por município",
    caption = paste(
      "Fonte: PRODES/INPE. Classificação: Natural Breaks (Jenks).",
      "Os mapas em hectares e km² representam os mesmos valores convertidos."
    ),
    theme = ggplot2::theme(
      plot.subtitle = ggplot2::element_text(face = "bold", size = 14),
      plot.caption = ggplot2::element_text(size = 8)
    )
  ) &
  ggplot2::theme(legend.position = "right")

print(composicao)

ggplot2::ggsave(
  file.path(pasta_saida, "composicao_4_mapas_media_poligonos_municipios.png"),
  composicao, width = 18, height = 14, dpi = 300, bg = "white"
)
ggplot2::ggsave(
  file.path(pasta_saida, "composicao_4_mapas_media_poligonos_municipios.pdf"),
  composicao, width = 18, height = 14, bg = "white"
)

cat("\nConcluido. Resultados salvos em: ", pasta_saida, "\n")
cat("Municipios com dados 2020-2025: ", sum(!is.na(mapa_5anos$area_media_km2)), "\n")
cat("Municipios com dados 2025: ", sum(!is.na(mapa_2025$area_media_km2)), "\n")
cat("Classes Jenks: ", n_intervalos, "\n")
