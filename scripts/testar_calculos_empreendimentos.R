# Testes isolados em arquivos temporários. Não modifica dados do painel.
# As funções de empreendimentos_dados.R e empreendimentos_server.R devem estar carregadas.
# Não precisa executar este teste para usar a aba.
local({
  stopifnot(all(c("emp_recorte", "emp_agrupar_mapa", "emp_selecionar") %in% ls(envir = .GlobalEnv)))
  raiz <- tempfile("emp_teste_"); dir.create(raiz)
  on.exit(unlink(raiz, recursive = TRUE), add = TRUE)
  dir.create(file.path(raiz, "01_cadastros"))
  cad <- data.frame(codigo_pnl = c("1001", "1002", "2001"),
    empreendimento = c("Rodovia A", "Rodovia B", "Ferrovia C"), modal = c("Rodoviário", "Rodoviário", "Ferroviário"))
  assoc <- data.frame(codigo_pnl = c("1001","1002","1002","2001"), fisico = c("1|10|20","1|10|20","2|30|40","2|30|40"))
  write.csv2(cad, file.path(raiz, "01_cadastros", "cadastro_empreendimentos_disponiveis.csv"), row.names = FALSE)
  write.csv2(assoc, file.path(raiz, "01_cadastros", "associacao_empreendimentos_links.csv"), row.names = FALSE)
  b <- emp_ler_cadastro(raiz)
  stopifnot(length(unique(b$cadastro$modal)) == 2L)
  selecao <- emp_selecionar(b, c("Rodoviário", "Ferroviário"), c("1001", "2001"))
  stopifnot(nrow(selecao$cadastro) == 2L, length(selecao$chaves) == 2L)
  selecao <- emp_selecionar(b, "Rodoviário", c("1001", "1002"))
  stopifnot(length(selecao$chaves) == 2L) # Trecho compartilhado não duplicado.
  cache <- file.path(raiz, "cache"); dir.create(file.path(cache, "volumes"), recursive = TRUE)
  m <- list(diretorio = cache, assinatura = "teste")
  meta <- data.frame(no = c("1","1","2"), from = c("10","20","30"), to = c("20","10","40"),
    gtype = c("1","1","2"), km_geometria = c(5,5,7), indice = 1:3, com_geometria = TRUE)
  meta$chave <- paste(meta$no,meta$from,meta$to,sep="|")
  saveRDS(meta, file.path(cache, "links.rds"))
  saveRDS(c(11,22,33), file.path(cache,"volumes","TOTAL.rds"))
  gs <- c("CGC","CGNC","GL","GSA","GSM","OGSM")
  for (g in gs) saveRDS(if (g == "CGC") c(10,20,30) else if (g == "CGNC") c(1,2,3) else c(0,0,0),
    file.path(cache,"volumes",paste0("G_",g,".rds")))
  diretorio <- emp_diretorio(raiz, "meta_v01"); dir.create(diretorio,recursive=TRUE)
  x <- data.frame(chave=meta$chave,TIPOEMPR=c("Rodo","Rodo","Ferr"),FATOREMPR=.85,LENGTH=c(5,5,7))
  for (g in gs) x[[paste0("BETA_",g)]] <- if (g=="CGC") 2 else if(g=="CGNC") 4 else NA_real_
  attr(x,"origem") <- list(assinatura_carregamentos="teste")
  saveRDS(x,file.path(diretorio,"atributos.rds"))
  custos <- do.call(rbind,lapply(gs,function(g)data.frame(chave=meta$chave,grupo=g,
    custo_unitario_r_t=if(g=="CGC")3 else if(g=="CGNC")5 else NA_real_)))
  write.csv2(custos,file.path(diretorio,"custos_links.csv"),row.names=FALSE)
  ler_original <- if(exists("ler_rds_carregamento",envir=.GlobalEnv)) get("ler_rds_carregamento",envir=.GlobalEnv) else NULL
  assign("ler_rds_carregamento", readRDS, envir=.GlobalEnv)
  on.exit({if(is.null(ler_original))rm("ler_rds_carregamento",envir=.GlobalEnv) else assign("ler_rds_carregamento",ler_original,envir=.GlobalEnv)},add=TRUE)
  d <- emp_recorte(m, selecao$chaves,c("CGC","CGNC"),raiz,"meta_v01")
  r <- emp_resumir(d,"meta_v01",selecao$chaves)
  stopifnot(nrow(d)==3L,r$links_fisicos==2L,r$extensao_km==12,r$tu_max==33,
    isTRUE(all.equal(r$tku,396)),isTRUE(all.equal(r$custo_r,210)),
    isTRUE(all.equal(r$beta_distancia,864)),isTRUE(all.equal(r$emissao_tco2e,.0135465)))
  d2 <- emp_recorte(m,selecao$chaves,c("CGC","CGC","CGNC"),raiz,"meta_v01")
  stopifnot(identical(d$tu,d2$tu))
  dm <- emp_agrupar_mapa(d)
  stopifnot(nrow(dm)==2L,sum(dm$tku)==396,all(dm$fator_empreendimento==.85))
  stopifnot(identical(emp_soma_ponderada(c(0,1),c(NA,NA)),c(0,NA_real_)))
  stopifnot(is.na(emp_soma(c(1,NA))),emp_soma(c(0,0))==0)
  meta$gtype[3] <- "12";saveRDS(meta,file.path(cache,"links.rds"))
  d3 <- emp_recorte(m,selecao$chaves,"CGC",raiz,"meta_v01")
  stopifnot(is.na(d3$emissao_tco2e[3])) # Não atribui fator ferroviário a um porto.
  stopifnot(nrow(emp_recorte(m,"999|1|2",character(),raiz,"meta_v01"))==0L)
  stopifnot(nrow(emp_selecionar(b,"Hidroviário",character())$cadastro)==0L)
  stopifnot(identical(emp_map_palette(character()),character()))
  message("OK: multisseleção, união sem duplicação, sentidos, TKU, extensão, emissões, custos por grupo, NA e mapa físico.")
})
