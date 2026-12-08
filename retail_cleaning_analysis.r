# ==============================================================================
# Online Retail II - Data Auditing, Cleaning & Exploratory Analysis
# ==============================================================================

# --- 1. Paquetes y rutas del proyecto ---
library(tidyverse)
library(readxl)
library(scales)

base_dir <- "~/Desktop/Retail data"
raw_dir  <- file.path(base_dir, "Raw data")
proc_dir <- file.path(base_dir, "Processed data")
out_dir  <- file.path(base_dir, "Output")

dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- 2. Carga de datos (unificando ambas hojas anuales) ---
archivos <- list.files(raw_dir, pattern = "\\.xlsx$", full.names = TRUE)
if (length(archivos) == 0) {
  stop("No se encontró ningún archivo .xlsx en Raw data.")
}
ruta_archivo <- archivos[1]

hojas <- excel_sheets(ruta_archivo)

retail_raw <- hojas %>%
  set_names() %>%
  map_dfr(~ read_excel(ruta_archivo, sheet = .x), .id = "sheet_name")

# --- 3. Auditoría de calidad de datos ---
auditoria <- retail_raw %>%
  mutate(
    invoice_str = as.character(Invoice),
    es_cancelacion = str_starts(invoice_str, "C"),
    cant_no_pos = is.na(Quantity) | Quantity <= 0,
    precio_no_pos = is.na(Price) | Price <= 0,
    sin_cliente = is.na(`Customer ID`)
  )

resumen_problemas <- auditoria %>%
  summarise(
    total_filas = n(),
    cancelaciones_C = sum(es_cancelacion, na.rm = TRUE),
    cantidad_menor_igual_0 = sum(cant_no_pos, na.rm = TRUE),
    precio_menor_igual_0 = sum(precio_no_pos, na.rm = TRUE),
    sin_customer_id = sum(sin_cliente, na.rm = TRUE),
    filas_validas_sin_filtro_cliente = sum(!es_cancelacion & !cant_no_pos & !precio_no_pos, na.rm = TRUE),
    filas_validas_con_cliente = sum(!es_cancelacion & !cant_no_pos & !precio_no_pos & !sin_cliente, na.rm = TRUE)
  )

# --- 4. Limpieza y tablas resumen ---
retail_clean <- retail_raw %>%
  mutate(
    invoice_str = as.character(Invoice),
    es_cancelacion = str_starts(invoice_str, "C"),
    total_linea = Quantity * Price
  ) %>%
  filter(
    !es_cancelacion,
    !is.na(Quantity), Quantity > 0,
    !is.na(Price), Price > 0
  )

retail_clean_clientes <- retail_clean %>%
  filter(!is.na(`Customer ID`))

resumen_general <- retail_clean %>%
  summarise(
    filas_limpias = n(),
    porcentaje_retenido = round(n() / nrow(retail_raw) * 100, 2),
    facturacion_total = sum(total_linea, na.rm = TRUE),
    facturas_unicas = n_distinct(invoice_str),
    productos_unicos = n_distinct(StockCode),
    paises_unicos = n_distinct(Country)
  )

top_paises <- retail_clean %>%
  group_by(Country) %>%
  summarise(
    facturacion = sum(total_linea, na.rm = TRUE),
    ordenes = n_distinct(invoice_str),
    lineas = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(facturacion)) %>%
  slice_head(n = 10)

evolucion_mensual <- retail_clean %>%
  mutate(mes = floor_date(as.Date(InvoiceDate), "month")) %>%
  group_by(mes) %>%
  summarise(
    facturacion = sum(total_linea, na.rm = TRUE),
    ordenes = n_distinct(invoice_str),
    ticket_promedio = facturacion / ordenes,
    .groups = "drop"
  ) %>%
  arrange(mes)

cobertura_cliente <- retail_clean %>%
  mutate(tiene_cliente = !is.na(`Customer ID`)) %>%
  group_by(tiene_cliente) %>%
  summarise(
    lineas = n(),
    facturacion = sum(total_linea, na.rm = TRUE),
    pct_facturacion = round(facturacion / sum(retail_clean$total_linea, na.rm = TRUE) * 100, 2),
    .groups = "drop"
  )

# --- 5. Exportación de datos procesados ---
saveRDS(retail_clean, file.path(proc_dir, "retail_clean.rds"))
write_csv(resumen_problemas, file.path(proc_dir, "01_auditoria_calidad.csv"))
write_csv(top_paises, file.path(proc_dir, "02_top_paises.csv"))
write_csv(evolucion_mensual, file.path(proc_dir, "03_evolucion_mensual.csv"))
write_csv(cobertura_cliente, file.path(proc_dir, "04_cobertura_cliente.csv"))

# --- 6. Gráficos exploratorios ---
p_mensual <- evolucion_mensual %>%
  mutate(
    estado_mes = if_else(
      mes == as.Date("2011-12-01"),
      "Mes parcial (hasta 9 dic)",
      "Mes completo"
    )
  ) %>%
  ggplot(aes(x = mes, y = facturacion / 1e6, fill = estado_mes)) +
  geom_col(width = 22) +
  scale_fill_manual(
    values = c(
      "Mes completo" = "#1f4e78",
      "Mes parcial (hasta 9 dic)" = "#9dc3e6"
    )
  ) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  scale_y_continuous(labels = label_number(prefix = "£", suffix = "M", accuracy = 0.2)) +
  labs(
    title = "Facturación mensual limpia (Dic 2009 - Dic 2011)",
    subtitle = "Picos estacionales en noviembre; dic-2011 refleja cobertura parcial",
    x = NULL,
    y = "Facturación neta (millones)",
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 30, hjust = 1)
  )

ggsave(
  file.path(out_dir, "facturacion_mensual.png"),
  p_mensual,
  width = 9,
  height = 4.8,
  dpi = 300
)

p_clientes <- cobertura_cliente %>%
  mutate(
    categoria = if_else(tiene_cliente, "Con Customer ID", "Sin Customer ID (NA)"),
    etiqueta = paste0("£", round(facturacion / 1e6, 2), "M (", pct_facturacion, "%)")
  ) %>%
  ggplot(aes(x = categoria, y = facturacion / 1e6, fill = categoria)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = etiqueta), vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(
    values = c(
      "Con Customer ID" = "#2e75b6",
      "Sin Customer ID (NA)" = "#a6a6a6"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 21),
    labels = label_number(prefix = "£", suffix = "M")
  ) +
  labs(
    title = "Facturación según disponibilidad de Customer ID",
    subtitle = "Filtrar por cliente excluye el 15,4% de los ingresos totales (£3,23M)",
    x = NULL,
    y = "Facturación neta (millones)"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

ggsave(
  file.path(out_dir, "cobertura_customer_id.png"),
  p_clientes,
  width = 7,
  height = 4.5,
  dpi = 300
)