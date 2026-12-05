# =============================================================================
# Pix recebidos por pessoa física, por município e mês (colaboração com Alvaro Franco Martins)
# Follows analise-pix-regioes (github.com/alvarofrancomartins/analise-pix-regioes): QT_RecebedorPF and
# VL_RecebedorPF from BCB Olinda, Pix_DadosAbertos · TransacoesPixPorMunicipio, monthly since Nov 2020.
# Also IPCA (BCB SGS series 433, monthly % change) to deflate values. Boundaries and IBGE population
# estimates are copied from 30DMC day 20.
# Run from the project root: Rscript R/get_data.R
# =============================================================================
library(httr2)
DATA <- "data"
f_pix <- file.path(DATA, "pix_pf_recebedor_monthly.rds")
if (!file.exists(f_pix)) {
  OLINDA <- "https://olinda.bcb.gov.br/olinda/servico/Pix_DadosAbertos/versao/v1/odata/TransacoesPixPorMunicipio(DataBase=@DataBase)"
  months <- format(seq(as.Date("2020-11-01"), Sys.Date(), by = "month"), "%Y%m")
  get_month <- function(m) {
    j <- request(OLINDA) |>
      req_url_query(`@DataBase` = paste0("'", m, "'"), `$filter` = paste("AnoMes eq", m),
                    `$select` = "AnoMes,Municipio_Ibge,Estado_Ibge,QT_RecebedorPF,QT_PES_RecebedorPF,VL_RecebedorPF",
                    `$top` = 10000, `$format` = "json") |>
      req_retry(max_tries = 4) |> req_timeout(300) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
    j$value
  }
  pix <- do.call(rbind, lapply(months, \(m) { d <- get_month(m); cat(m, NROW(d), "\n"); Sys.sleep(1); d }))
  saveRDS(pix, f_pix)
}
f_ipca <- file.path(DATA, "ipca_monthly.rds")
if (!file.exists(f_ipca)) {
  j <- request("https://api.bcb.gov.br/dados/serie/bcdata.sgs.433/dados?formato=json&dataInicial=01/11/2020") |>
    req_retry(max_tries = 4) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
  saveRDS(data.frame(date = as.Date(j$data, "%d/%m/%Y"), ipca = as.numeric(j$valor)), f_ipca)
}
pix <- readRDS(f_pix); cat(nrow(pix), "rows,", length(unique(pix$AnoMes)), "months:", min(pix$AnoMes), "-", max(pix$AnoMes), "\n")
