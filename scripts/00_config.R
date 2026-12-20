# ==============================================================================
# 00_config.R: pacotes, pastas, parâmetros e funções comuns
#
# Não precisa ser rodado à parte: os scripts 01 a 04 o carregam no início.
# Rode tudo a partir da pasta raiz do repositório ou defina a variável de
# ambiente TESE_DIR.
# ==============================================================================

pkgs <- c("dplyr", "tidyr", "openxlsx", "readxl", "lubridate", "pscl", "sandwich",
          "lmtest", "nnet", "ggplot2", "MatchIt", "estimatr", "PNADcIBGE", "haven")
novos <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(novos) > 0) install.packages(novos)
invisible(lapply(pkgs, library, character.only = TRUE))
options(dplyr.summarise.inform = FALSE, warn = 1)

# Pasta raiz do repositório (rode a partir dela) ou defina a variável de ambiente TESE_DIR
base_dir  <- Sys.getenv("TESE_DIR", ".")
dados_dir <- file.path(base_dir, "Dados")
cache_dir <- file.path(dados_dir, "pnadc_cache")
priv_dir  <- file.path(dados_dir, "privado")    # bases com ids do SIGA (fora do Git)
trat_dir  <- file.path(dados_dir, "tratados")   # saída do 01_tratamento.R
saida_dir <- file.path(base_dir, "Resultados_2026-11-11")

# Recorte temporal: matrículas com ingresso entre 2022 e 2024 e questionário até dez./2024
ANO_INI <- 2022
ANO_FIM <- 2024
graf_dir  <- file.path(saida_dir, "graficos")
dir.create(graf_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(trat_dir, showWarnings = FALSE, recursive = TRUE)

saidas <- list()
guardar <- function(nome, df) {
  nome <- substr(nome, 1, 31)
  saidas[[nome]] <<- as.data.frame(df)
  invisible(df)
}

blocos <- list(
  "Institucionais"  = c("tipo_turma", "modalidade", "turno"),
  "Socioeconômicas" = c("renda", "RS", "ocupado", "ocupacao2", "inativo", "horas",
                        "tempo2", "psocial_beneficiario", "trabalho_mudanca",
                        "formal_mudanca"),
  "Demográficas"    = c("mulher", "idade", "cor", "escolaridade", "moradia"),
  "Ano de ingresso" = c("ano_f")
)
vars_ordem <- unlist(blocos, use.names = FALSE)

bloco_de <- function(term) {
  for (b in names(blocos)) for (v in blocos[[b]]) if (startsWith(term, v)) return(b)
  NA_character_
}
ordem_de <- function(term) {
  pos <- sapply(vars_ordem, function(v) startsWith(term, v))
  if (any(pos)) min(which(pos)) else 999
}

rotulo <- function(term) {
  r <- term
  r <- sub("^tipo_turma[01]-", "Tipo de curso: ", r)
  r <- sub("^tipo_turma", "Tipo de curso: ", r)
  r <- sub("^modalidade", "Modalidade: ", r)
  r <- sub("^turno", "Turno: ", r)
  r <- sub("^cor", "Cor/raça: ", r)
  r <- sub("^moradia", "Moradia: ", r)
  r <- sub("^ocupacao2", "Ocupação no ingresso: ", r)
  r <- sub("^RS", "RS: ", r)
  r <- sub("^ano_f", "Ano de ingresso: ", r)
  r <- sub("^horas_f", "Horas de trabalho: ", r)
  r <- sub("^escolaridade_f", "Escolaridade: ", r)
  r[r == "mulher"] <- "Mulher (ref.: homem)"
  r[r == "idade"] <- "Idade"
  r[r == "renda"] <- "Renda"
  r[r == "ocupado"] <- "Ocupado"
  r[r == "inativo"] <- "Inativo no ingresso (ref.: desocupado)"
  r[r == "horas"] <- "Horas de trabalho"
  r[r == "tempo2"] <- "Tempo de deslocamento"
  r[r == "psocial_beneficiario"] <- "Benefício social"
  r[r == "escolaridade"] <- "Escolaridade"
  r[r == "trabalho_mudanca"] <- "Transição para a ocupação"
  r[r == "formal_mudanca"] <- "Transição para a formalização"
  r[r == "renda:ocupado"] <- "Renda × Ocupado"
  r
}

estrelas <- function(p) cut(p, c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                            labels = c("***", "**", "*", ".", ""))

vc_hc1 <- function(m) sandwich::vcovHC(m, type = "HC1")
vc_cl  <- function(m, cl) sandwich::vcovCL(m, cluster = cl, type = "HC1")

tab_glm <- function(m, V, nome) {
  b  <- coef(m)
  se <- sqrt(diag(V))[names(b)]
  z  <- b / se
  p  <- 2 * pnorm(-abs(z))
  df <- data.frame(Modelo = nome, termo = names(b), b = b, ep = se, p = p,
                   stringsAsFactors = FALSE)
  df <- df[df$termo != "(Intercept)", ]
  df$Bloco    <- sapply(df$termo, bloco_de)
  df$ordem    <- sapply(df$termo, ordem_de)
  df$Variavel <- rotulo(df$termo)
  df$OR       <- exp(df$b)
  df$IC_inf   <- exp(df$b - 1.96 * df$ep)
  df$IC_sup   <- exp(df$b + 1.96 * df$ep)
  df$Sig      <- estrelas(df$p)
  df <- df[order(df$ordem, df$termo), ]
  df[, c("Modelo", "Bloco", "Variavel", "OR", "IC_inf", "IC_sup", "p", "Sig")]
}

ajuste <- function(m, nome) {
  invisible(capture.output(r <- suppressMessages(pscl::pR2(m))))
  data.frame(Modelo = nome, McFadden = r[["McFadden"]], Cox_Snell = r[["r2ML"]],
             Nagelkerke = r[["r2CU"]], AIC = AIC(m), N = nobs(m))
}

cc <- function(d, vars) d[stats::complete.cases(d[, vars, drop = FALSE]), , drop = FALSE]

ajusta_logit <- function(formula, d, w = NULL) {
  if (is.null(w)) glm(formula, data = d, family = binomial("logit"))
  else {
    d$peso_ipw <- w
    glm(formula, data = d, family = quasibinomial("logit"), weights = peso_ipw)
  }
}

wald_bloco <- function(m, V, vars, nome, bloco) {
  idx <- which(sapply(names(coef(m)), function(t) any(startsWith(t, vars))))
  b <- coef(m)[idx]
  W <- as.numeric(t(b) %*% solve(V[idx, idx, drop = FALSE]) %*% b)
  data.frame(Modelo = nome, Bloco = bloco, Wald = W, gl = length(idx),
             p = pchisq(W, length(idx), lower.tail = FALSE))
}

pred_media <- function(m, beta, nd) {
  X <- model.matrix(delete.response(terms(m)), nd, xlev = m$xlevels)
  X <- X[, names(beta), drop = FALSE]
  mean(plogis(X %*% beta))
}

ame <- function(m, d, V, nome, fixar = NULL) {
  vars <- intersect(all.vars(formula(m))[-1], vars_ordem)
  vars <- c(vars, setdiff(all.vars(formula(m))[-1], c(vars, "ano_f")))
  beta <- coef(m)
  beta <- beta[!is.na(beta)]
  V <- V[names(beta), names(beta)]
  if (!is.null(fixar)) for (f in names(fixar)) d[[f]] <- fixar[[f]]
  contrastes <- list()
  for (v in vars) {
    if (!is.null(fixar) && v %in% names(fixar)) next
    x <- d[[v]]
    if (is.factor(x)) {
      lv <- levels(droplevels(x))
      for (l in lv[-1]) {
        d0 <- d; d1 <- d
        d0[[v]] <- factor(lv[1], levels = levels(x))
        d1[[v]] <- factor(l, levels = levels(x))
        contrastes[[paste0(v, l)]] <- list(d0 = d0, d1 = d1, termo = paste0(v, l))
      }
    } else if (all(na.omit(unique(x)) %in% c(0, 1))) {
      d0 <- d; d1 <- d
      d0[[v]] <- 0; d1[[v]] <- 1
      contrastes[[v]] <- list(d0 = d0, d1 = d1, termo = v)
    } else {
      d0 <- d; d1 <- d
      d1[[v]] <- d1[[v]] + 1
      contrastes[[v]] <- list(d0 = d0, d1 = d1, termo = v)
    }
  }
  h <- 1e-5
  res <- lapply(contrastes, function(cn) {
    f <- function(bb) pred_media(m, bb, cn$d1) - pred_media(m, bb, cn$d0)
    est <- f(beta)
    g <- sapply(seq_along(beta), function(j) {
      e <- rep(0, length(beta)); e[j] <- h
      (f(beta + e) - f(beta - e)) / (2 * h)
    })
    se <- sqrt(as.numeric(t(g) %*% V %*% g))
    data.frame(Modelo = nome, termo = cn$termo, AME = est, ep = se)
  })
  out <- do.call(rbind, res)
  out$IC_inf <- out$AME - 1.96 * out$ep
  out$IC_sup <- out$AME + 1.96 * out$ep
  out$p      <- 2 * pnorm(-abs(out$AME / out$ep))
  out$Bloco  <- sapply(out$termo, bloco_de)
  out$ordem  <- sapply(out$termo, ordem_de)
  out$Variavel <- rotulo(out$termo)
  out <- out[order(out$ordem, out$termo), ]
  rownames(out) <- NULL
  out[, c("Modelo", "Bloco", "Variavel", "AME", "IC_inf", "IC_sup", "p")]
}

grafico_ame <- function(tab, arquivo, titulo) {
  tab <- tab[tab$Bloco != "Ano de ingresso", ]
  tab$Variavel <- factor(tab$Variavel, levels = rev(unique(tab$Variavel)))
  tab$sig <- ifelse(tab$p < 0.05, "p < 0,05", "n.s.")
  g <- ggplot(tab, aes(x = 100 * AME, y = Variavel, colour = sig)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_errorbarh(aes(xmin = 100 * IC_inf, xmax = 100 * IC_sup), height = 0.25) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = c("p < 0,05" = "#1D6FA3", "n.s." = "#9A9A9A"), name = NULL) +
    labs(x = "Efeito marginal médio (pontos percentuais)", y = NULL, title = titulo) +
    theme_minimal(base_size = 12, base_family = "serif") +
    theme(legend.position = "bottom")
  ggsave(file.path(graf_dir, arquivo), g, width = 8, height = 0.35 * nrow(tab) + 2,
         dpi = 300, bg = "white")
}

smd <- function(d, grupo, vars) {
  out <- list()
  for (v in vars) {
    x <- d[[v]]
    if (is.numeric(x) && length(unique(na.omit(x))) > 2) {
      a <- x[d[[grupo]] == 1]; b <- x[d[[grupo]] == 0]
      s <- sqrt((var(a, na.rm = TRUE) + var(b, na.rm = TRUE)) / 2)
      out[[v]] <- data.frame(Variavel = rotulo(v), Categoria = "média",
                             Grupo1 = mean(a, na.rm = TRUE), Grupo0 = mean(b, na.rm = TRUE),
                             SMD = (mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE)) / s)
    } else {
      x <- as.character(x)
      for (l in sort(unique(na.omit(x)))) {
        a <- mean(x[d[[grupo]] == 1] == l, na.rm = TRUE)
        b <- mean(x[d[[grupo]] == 0] == l, na.rm = TRUE)
        s <- sqrt((a * (1 - a) + b * (1 - b)) / 2)
        out[[paste(v, l)]] <- data.frame(Variavel = rotulo(v), Categoria = l,
                                         Grupo1 = a, Grupo0 = b, SMD = (a - b) / s)
      }
    }
  }
  do.call(rbind, out)
}

# --- Complemento para os gráficos em Python ---
# Lista que reúne as tabelas exportadas para complemento_graficos_2026-11.xlsx
# e funções auxiliares usadas nas seções 2 a 5.

comp <- list()

prob_prevista <- function(m, d, V, var, vals, nome) {
  beta <- coef(m)
  beta <- beta[!is.na(beta)]
  V <- V[names(beta), names(beta)]
  h <- 1e-5
  do.call(rbind, lapply(vals, function(v) {
    nd <- d
    nd[[var]] <- v
    f <- function(bb) pred_media(m, bb, nd)
    est <- f(beta)
    g <- sapply(seq_along(beta), function(j) {
      e <- rep(0, length(beta)); e[j] <- h
      (f(beta + e) - f(beta - e)) / (2 * h)
    })
    se <- sqrt(as.numeric(t(g) %*% V %*% g))
    data.frame(Modelo = nome, Variavel = var, Valor = v, Prob = est,
               IC_inf = est - 1.96 * se, IC_sup = est + 1.96 * se, N = nrow(d))
  }))
}

esc_rot <- c("Sem instrução", "Fundamental incompleto", "Fundamental completo",
             "Médio incompleto", "Médio completo", "Superior incompleto", "Superior completo")
renda_rot <- c("Sem renda", "Até 1 SM", "Mais de 1 a 2 SM", "Mais de 2 a 5 SM",
               "Mais de 5 a 7 SM", "Mais de 7 a 10 SM", "Mais de 10 SM")
faixa_idade <- function(x) as.character(cut(x, c(15, 24, 29, 39, 49, 59, Inf),
                                            labels = c("Até 24 anos", "25 a 29 anos", "30 a 39 anos", "40 a 49 anos",
                                                       "50 a 59 anos", "60 anos ou mais")))

categorias <- function(d) {
  data.frame(
    Sexo = ifelse(d$mulher == 1, "Mulher", ifelse(d$mulher == 0, "Homem", NA)),
    `Faixa etária` = faixa_idade(d$idade),
    `Cor/raça` = as.character(d$cor),
    Escolaridade = esc_rot[d$escolaridade + 1],
    Moradia = as.character(d$moradia),
    `Renda no ingresso` = renda_rot[d$renda + 1],
    `Situação ocupacional no ingresso` = recode(as.character(d$ocupacao2),
                                                "Desocupação" = "Desocupado"),
    `Tipo de curso` = recode(as.character(d$tipo_turma), "0-Capacitação" = "Capacitação",
                             "1-Qualificação" = "Qualificação", "Tecnico/Superior" = "Técnico/Superior"),
    check.names = FALSE, stringsAsFactors = FALSE)
}

dist_cat <- function(cat_df, grupo, w = rep(1, nrow(cat_df))) {
  do.call(rbind, lapply(names(cat_df), function(v) {
    x <- cat_df[[v]]
    ok <- !is.na(x)
    t <- tapply(w[ok], x[ok], sum)
    data.frame(Grupo = grupo, Variavel = v, Categoria = names(t),
               N = as.numeric(tapply(rep(1, sum(ok)), x[ok], sum)[names(t)]),
               Proporcao = as.numeric(t) / sum(w[ok]))
  }))
}

faixa5 <- function(x) c("Sem renda", "Até 1 SM", "Mais de 1 a 2 SM", "Mais de 2 a 5 SM",
                        "Mais de 5 SM", "Mais de 5 SM", "Mais de 5 SM")[x + 1]

# ==============================================================================

# ==============================================================================
# Parâmetros e funções usados em mais de um script
# ==============================================================================

# Variáveis institucionais dos modelos de êxito e de empregabilidade
inst <- "tipo_turma + modalidade + turno"

# Salário mínimo por ano (faixas de renda da PNAD Contínua)
sm <- c(`2022` = 1212, `2023` = 1320, `2024` = 1412)

# Cortes de idade do CEM e das faixas etárias do painel
cortes_idade <- c(16, 18, 24, 30, 40, 50, 65, 100)

num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# Escolaridade em quatro grupos a partir do código da VD3004 (1 a 7)
esc4 <- function(cod_pnad) cut(cod_pnad, c(0, 3, 4, 5, 7),
                               labels = c("Até fundamental completo", "Médio incompleto",
                                          "Médio completo", "Superior"))

faixa <- function(idade) cut(idade, cortes_idade, right = FALSE, include.lowest = TRUE)

# Faixa de renda em salários mínimos, escala 0 a 6 (0 = sem renda)
faixa_sm7 <- function(r, s) case_when(
  is.na(r) ~ NA_real_, r <= 0 ~ 0, r <= s ~ 1, r <= 2 * s ~ 2, r <= 5 * s ~ 3,
  r <= 7 * s ~ 4, r <= 10 * s ~ 5, TRUE ~ 6)

# Grava uma lista de tabelas num .xlsx, aba por aba. Se o arquivo já existe, só
# substitui as abas com o mesmo nome, o que permite que os scripts 02 a 04
# escrevam no mesmo resultados_tese_2026-11.xlsx em qualquer ordem.
exportar <- function(lista, arquivo) {
  if (length(lista) == 0) return(invisible(NULL))
  arq <- file.path(saida_dir, arquivo)
  wb <- if (file.exists(arq)) loadWorkbook(arq) else createWorkbook()
  for (nm in names(lista)) {
    if (nm %in% names(wb)) removeWorksheet(wb, nm)
    addWorksheet(wb, nm)
    writeData(wb, nm, lista[[nm]])
  }
  saveWorkbook(wb, arq, overwrite = TRUE)
  cat("Gravado:", arq, "\n")
  invisible(arq)
}

# Lê as bases geradas pelo 01_tratamento.R
carregar <- function(nome) {
  arq <- file.path(trat_dir, paste0(nome, ".rds"))
  if (!file.exists(arq)) stop("Não encontrei ", arq, ". Rode antes o 01_tratamento.R.")
  readRDS(arq)
}
