monitora_cbc_docx_indice_final <- function(arquivo_docx, arquivo_auditoria=NULL) {
  conferido <- FALSE
  status <- "pendente_paginacao_word"
  if (.Platform$OS.type == "windows") {
    ps <- tempfile("monitora_indice_", fileext=".ps1")
    copia <- tempfile("monitora_indice_", tmpdir=dirname(arquivo_docx), fileext=".docx")
    on.exit(unlink(c(ps,copia)), add=TRUE)
    writeLines(MONITORA_INDICE_POWERSHELL, ps, useBytes=TRUE)
    log <- tryCatch({
      if (!file.copy(arquivo_docx,copia)) stop("Não foi possível preparar cópia para paginar no Word.")
      system2("powershell.exe", c("-NoProfile","-NonInteractive","-ExecutionPolicy","Bypass",
        "-File",shQuote(normalizePath(ps,winslash="/"),type="cmd"),"-DocumentPath",
        shQuote(normalizePath(copia,winslash="/"),type="cmd")),stdout=TRUE,stderr=TRUE,timeout=180)
    }, error=function(e) structure(conditionMessage(e),status=2L))
    conferido <- is.null(attr(log,"status")) &&
      sum(grepl("^MONITORA_INDICE_WORD_OK [1-9][0-9]*$",log)) == 1L
    if (conferido) {
      pub <- monitora_arquivo_publicar_candidato(copia,arquivo_docx)
      if (!isTRUE(pub$ok)) stop("Não foi possível gravar o DOCX paginado.",call.=FALSE)
      status <- "paginado_word_e_conferido_na_reabertura"
    }
    if (!is.null(arquivo_auditoria)) {
      writeLines(c(paste0("Atualização PAGEREF/Word: status ",
        if (is.null(attr(log,"status"))) 0L else attr(log,"status")),log),
        sub("[.]csv$","_indice_word.log",arquivo_auditoria))
    }
  }
  pasta <- tempfile("indice_gate_")
  dir.create(pasta)
  on.exit(unlink(pasta,recursive=TRUE,force=TRUE),add=TRUE)
  utils::unzip(arquivo_docx,files="word/document.xml",exdir=pasta)
  d <- xml2::read_xml(file.path(pasta,"word/document.xml"))
  ns <- xml2::xml_ns(d)
  campos <- xml2::xml_find_all(d,".//w:fldSimple[contains(@w:instr,'PAGEREF')]",ns)
  instr <- xml2::xml_text(xml2::xml_find_all(d,".//w:instrText",ns))
  referencias <- length(campos) + sum(grepl("PAGEREF",instr,fixed=TRUE))
  cat(sprintf("[Word] Índice: %s; %d referências.\n",status,referencias))
  if (!is.null(arquivo_auditoria)) {
    data.table::fwrite(data.table::data.table(status=status,referencias=referencias,
      conferencia_destinos_aprovada=conferido),sub("[.]csv$","_indice_status.csv",arquivo_auditoria),bom=TRUE)
  }
  invisible(conferido)
}
