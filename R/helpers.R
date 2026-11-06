isWindows <- function() {
  .Platform$OS.type == "windows"
}

getUrlBase <- function(onStaging) {
  production <- paste0("https://", PRODUCTION)
  staging <- paste0("https://", STAGING)

  if (exists("labkey.url.base", .GlobalEnv)) {
    labkeyUrlBase <- get("labkey.url.base", .GlobalEnv)
    labkeyUrlBase <- gsub("/$", "", labkeyUrlBase)
    assert_that(
      labkeyUrlBase == production || labkeyUrlBase == staging,
      msg = paste(
        "labkey.url.base should be either",
        production, "or", staging
      )
    )
  } else {
    if (onStaging) {
      labkeyUrlBase <- staging
    } else {
      labkeyUrlBase <- production
    }
  }

  labkeyUrlBase <- gsub("http:", "https:", labkeyUrlBase)
  if (length(grep("^https://", labkeyUrlBase)) == 0) {
    labkeyUrlBase <- paste0("https://", labkeyUrlBase)
  }

  labkeyUrlBase
}

getUserEmail <- function(labkeyUrlBase, login) {
  if (exists("labkey.user.email", .GlobalEnv)) {
    labkeyUserEmail <- get("labkey.user.email", .GlobalEnv)
  } else if (!is.null(login)) {
    labkeyUserEmail <- login
  } else if (file.exists(getNetrcPath())) {
    netrc <- readNetrc(getNetrcPath())
    url.base <- gsub("https://", "", labkeyUrlBase)
    netrc[, machine := gsub("https://", "", machine) ]
    labkeyUserEmail <-
      netrc[which(machine == url.base), login] |>
      rev() |>
      _[1]
  } else {
    labkeyUserEmail <- ""
  }
  labkeyUserEmail
}

getStudyUrlPaths <- function(studies) {
    if (is.null(studies)) {
      if (exists("labkey.url.path", .GlobalEnv)) {
        return(get("labkey.url.path", .GlobalEnv))
      } else {
        stop("'studies' cannot be NULL.", call. = FALSE)
      }
    } else {
      paths <- file.path("", "CAVD", tolower(studies))
      names(paths) <- tolower(studies)
      return(paths)
    }
}

getValidStudies <- function(labkeyUrlBase) {
  folderPath <- "CAVD"
  folders <- basename(lsFolders(getSession(labkeyUrlBase, folderPath = "CAVD")))
  return(folders[folders != folderPath])
}

checkStudies <- function(studies, labkeyUrlBase) {
  validStudies <- getValidStudies(labkeyUrlBase)

  missingStudies <- setdiff(studies, validStudies)
  if( length(missingStudies) != 0 )
    warning("Studies queried are not valid: ", paste(missingStudies, collapse = ", "))

  return( setdiff(studies, missingStudies) )
}

getNetrc <- function(login, password, onStaging = FALSE) {
  if (!is.null(login) && !is.null(password)) {
    netrc <- writeNetrc(
      login, password,
      onStaging = onStaging,
      netrcFile = tempfile()
    )
  } else if (exists("labkey.netrc.file", .GlobalEnv)) {
    netrc <- get("labkey.netrc.file", .GlobalEnv)
  } else {
    netrc <- getNetrcPath()
  }

  netrc
}

readNetrc <- function(netrcPath = getNetrc()){

  netvals <-
    readLines(netrcPath) |>
    grep("^[^#]", x = _, value = T) |>
    gsub(" +", " ", x = _) |>
    paste(collapse = " ") |>
    strsplit(" ") |>
    unlist()

  netnms <- c("machine", "login", "password")
  netvals <- netnms |>
    lapply( \(.) netvals[which(netvals == .) + 1] )

  names(netvals) <- netnms

  if(!Reduce(all, Map(\(nr, len) length(nr) == len, netvals, length(netvals[[1]]))))
    stop("Something wrong with the `.netrc` file. See  and `?writeNetrc` and `https://everything.curl.dev/usingcurl/netrc.html`.")

  netvals <- netvals |>
    setDT()

  return(netvals)
}

setCurlOptions <- function(netrcFile) {
  useragent <- paste0(
    "R/", R.version$major, ".", R.version$minor,
    " (", Sys.info()["sysname"], " ", Sys.info()["machine"], ")",
    " Rlabkey/", packageVersion("Rlabkey"),
    " DataSpaceR/", packageVersion("DataSpaceR")
  )

  curlOptions <- labkey.setCurlOptions(
    netrc_file = netrcFile,
    useragent = useragent
  )

  curlOptions
}

checkCredential <- function(labkeyUrlBase, verbose) {
  url <- file.path(labkeyUrlBase, "/login-whoami.view")

  if (verbose) message("Checking credential at ", labkeyUrlBase, " ...")

  res <- GET(url, labkey.getRequestOptions())

  if (res$status_code == 200) {
    if (grepl("json", res$headers$`content-type`)) {
      parsed <- content(res)

      if (parsed$displayName == "guest") {
        stop(
          "Invalid credential or deactivated account. ",
          "Check your account in the portal.",
          call. = FALSE
        )
      } else {
        return(TRUE)
      }
    } else {
      stop(
        "Something went wrong. Check the portal and try again.",
        call. = FALSE
      )
    }
  } else if (res$status_code == 401) {
    stop(
      "Invalid credential or deactivated account. ",
      "Check your account in the portal.",
      call. = FALSE
    )
  } else if (res$status_code == 403) {
    stop(
      "The portal is in admin-only mode. ",
      "Please try again later.",
      call. = FALSE
    )
  } else {
    stop(
      "Something went wrong. ",
      "Check the portal and try again.",
      call. = FALSE
    )
  }
}

truncatePrintable <- function(text, len = 70) {
  if( nchar(text) > len ){
    paste0( substr(text, 1, len), "..." )
  } else {
    text
  }
}

generateFasta <- function(sequences, seqIds=NULL, sequenceType="nt"){
  if(length(sequences) == 0) stop("Please run `loadDaash()` to access fasta file for sequences available.")

  if(sequenceType == "nt")
    sequences[, sequence := sequence_nt]
  else if(sequenceType == "aa")
    sequences[, sequence := sequence_aa]
  else
    stop("`sequenceType` provided is not valid. Use `aa` for amino acid or `nt` for nucleotide.")

  sequences <- sequences[,.(header = header, sequence)]

  fasta <- apply(sequences, 1, \(l) {
    header <- l[1]
    sets <- nchar(l[2]) %/% 60
    c(
      ifelse(!grepl("^>", header), paste0(">", header), header),
      sapply( 1:sets, \(set) substr(l[2], (set - 1) * 60 + 1, set * 60) ),
      substr(l[2], sets * 60 + 1, nchar(l[2]))
    )
  }) |> unlist()
  names(fasta) <- NULL

  return(fasta)
}

limitFilters <- function(values, name, limit = 250){
  srts <- seq(1, length(values), limit)
  ends <- shift(seq(0, length(values), limit), fill = length(values), type="lead")
  if(length(values) %% limit == 0) # glitch when the modulus is zero, full filter is produced as last item.
    ends <- unique(ends)
  return(
    Map(\(srt, end){
      c(name, "IN", paste(values[srt:end], collapse = ";")) |> makeFilter()
    }, srts, ends)
  )
}

splitSeqFilter <- function(seqFilter, limit = 250){
  seqFilters <-
    gsub("^query.sequence_id~in=", "", seqFilter[grepl("^query.sequence_id~in=", seqFilter)]) |> 
    strsplit("%3B") |>
    unlist() |>
    limitFilters("sequence_id")

  return(seqFilters)
}

fetchDaash <- function(filter, config){

  daash <- list(
    topCalls        = data.table(),
    alignments      = data.table(),
    sequences       = data.table(),
    alleleSequences = data.table(),
    runInformation  = data.table(),
    pdbAccession    = data.table()
  )

  getSeqs <- function(filter)
    labkey.selectRows(
      baseUrl = config$labkeyUrlBase,
      folderPath = "/CAVD",
      schemaName = "CDS",
      queryName = "donor_mab_sequence_header_source",
      colNameOpt = "fieldname",
      colFilter = filter,
      method = "GET"
    ) |>
      setDT() |>
      suppressWarnings()

  getTopCalls <- function(filter){
    if(any(grepl("^query.sequence_id~in", filter)))
      filter <- filter[grepl("^query.sequence_id~in", filter)]
    labkey.selectRows(
      baseUrl = config$labkeyUrlBase,
      folderPath = "/CAVD",
      schemaName = "CDS",
      queryName = "donor_mab_sequence_germline",
      colNameOpt = "fieldname",
      colSelect = "mab_id,sequence_id,allele,percent_identity,matches,alignment_length,score,run_application",
      colFilter = filter,
      method = "GET"
    ) |>
      setDT() |>
      unique() |> # because multiple donors may be associated with some mabs
      suppressWarnings()
  }

  getPdb <- function(filter)
    labkey.selectRows(
      baseUrl = config$labkeyUrlBase,
      folderPath = "/CAVD",
      schemaName = "CDS",
      queryName = "donor_mab_sequence_pdb_accession",
      colNameOpt = "fieldname",
      colSelect = "mab_id,sequence_id,pdb_accession_id,pident,length,mismatch,gapopen,qstart,qend,sstart,send,evalue,bitscore",
      colFilter = filter,
      method = "GET"
    ) |>
      setDT() |>
      unique() |>
      suppressWarnings()

  getPreferred <- function(filter)
    labkey.selectRows(
      baseUrl = config$labkeyUrlBase,
      folderPath = "/CAVD",
      schemaName = "CDS",
      queryName = "preferred_allele",
      colNameOpt = "fieldname",
      colSelect = "sequence_id,allele,note",
      colFilter = filter,
      method = "GET"
    ) |>
      setDT() |>
      suppressWarnings()

  if(any(grepl("sequence_id~in=", filter))){

    seqFilters <- splitSeqFilter(filter)

    filters <- lapply(
      seqFilters,
      \(sf) c(sf, filter[!grepl("^query.sequence_id", filter)]) |> as.matrix()
    )

    daash$sequences <- filters |>
      lapply(\(filter){
        getSeqs(filter)
      }) |> rbindlist()

    daash$topCalls <- filters |>
      lapply(\(filter){
        getTopCalls(filter)
      }) |> rbindlist()

    daash$pdbAccession <- filters |>
      lapply(\(filter){
        getPdb(filter)
      }) |> rbindlist()

    preferred <- filters |>
      lapply(\(filter){
        getPreferred(filter)
      }) |> rbindlist()

  } else {

    daash$sequences <- getSeqs(filter)
    daash$topCalls <- getTopCalls(filter)
    daash$pdbAccession <- getPdb(filter)
    preferred <- getPreferred(filter)

  }

  daash$topCalls <- daash$topCalls |>
    unique()

  daash$pdbAccesssion <- daash$pdbAccesssion |>
    unique()

  preferred <- preferred |>
    unique() |>
    _[,.(note=paste0(note, collapse = " || ")),.(sequence_id, allele)]

  daash$topCalls[
    order(-score, allele),
    rank:=seq(1, nrow(.SD)),
    .(mab_id, sequence_id, substr(allele, 1, 4))
  ]

  seqs <- daash$sequences[
   ,.( sequence_id, mab_id, donor_id, mab_name_std, donor_code )
  ] |> unique()

  daash$topCalls <-
    daash$topCalls[
     ,preferred:=FALSE ][
       preferred,
       `:=`(preferred = TRUE, preferred_source = note),
       on = c("sequence_id", "allele")
     ]

  daash$alleleSequences <-
    labkey.selectRows(
      baseUrl = config$labkeyUrlBase,
      folderPath = "/CAVD",
      schemaName = "CDS",
      queryName = "allele_sequence",
      colNameOpt = "fieldname",
      method = "GET"
    ) |>
    setDT() |>
    removeContainerId() |>
    _[allele %in% daash$topCalls$allele,]

  seqFilters <- daash$sequences$sequence_id |>
    unique() |>
    limitFilters("sequence_id")

  if(length(seqFilters) > 1)
    message(
      paste0(
        "Presently querying ", length(unique(daash$sequence$sequence_id)), " sequences."
      )
    )

  daash$alignments <- Map(\(seqFilter) {
      labkey.selectRows(
        baseUrl = config$labkeyUrlBase,
        folderPath = "/CAVD",
        schemaName = "CDS",
        queryName = "alignment",
        colNameOpt = "fieldname",
        colSelect = "sequence_id,stop_codon,vj_in_frame,productive,rev_comp,complete_vdj,v_call,d_call,j_call,sequence_alignment,germline_alignment,sequence_alignment_aa,germline_alignment_aa,v_alignment_start,v_alignment_end,d_alignment_start,d_alignment_end,j_alignment_start,j_alignment_end,v_sequence_alignment,v_sequence_alignment_aa,v_germline_alignment,v_germline_alignment_aa,d_sequence_alignment,d_sequence_alignment_aa,d_germline_alignment,d_germline_alignment_aa,j_sequence_alignment,j_sequence_alignment_aa,j_germline_alignment,j_germline_alignment_aa,fwr1,fwr1_aa,cdr1,cdr1_aa,fwr2,fwr2_aa,cdr2,cdr2_aa,fwr3,fwr3_aa,fwr4,fwr4_aa,cdr3,cdr3_aa,junction,junction_length,junction_aa,junction_aa_length,v_score,d_score,j_score,v_cigar,d_cigar,j_cigar,v_support,d_support,j_support,v_identity,d_identity,j_identity,v_sequence_start,v_sequence_end,v_germline_start,v_germline_end,d_sequence_start,d_sequence_end,d_germline_start,d_germline_end,j_sequence_start,j_sequence_end,j_germline_start,j_germline_end,fwr1_start,fwr1_end,cdr1_start,cdr1_end,fwr2_start,fwr2_end,cdr2_start,cdr2_end,fwr3_start,fwr3_end,fwr4_start,fwr4_end,cdr3_start,cdr3_end,np1,np1_length,np2,np2_length,run_application",
        colFilter = seqFilter,
        method = "GET"
      ) |> setDT()
  }, seqFilters) |>
    rbindlist() |>
    unique()

  daash$runInformation <- labkey.selectRows(
    baseUrl = config$labkeyUrlBase,
    folderPath = "/CAVD",
    schemaName = "cds",
    queryName = "alignment_run",
    colSelect = "run_application,run_information",
    colNameOpt = "fieldname",
    method = "GET"
  ) |>
    setDT() |>
    _[run_application %in% unique(daash$topCalls$run_application)]

  daash$alignments[,total_score:=unlist(Map(sum, v_score, d_score, j_score, MoreArgs=list(na.rm=T)))]
  data.table::setcolorder(daash$alignments, "total_score", after = "j_score")

  daash$runInformation[,run_information:=lapply(gsub("\"\"", "\"", run_information), fromJSON)]

  daash$alignments <- merge(
    daash$alignments,
    daash$sequences[,.(sequence_id, chain)] |> unique(),
    by = "sequence_id", all.x = T
  )

  daash$topCalls <- merge(
    daash$topCalls,
    daash$sequences[,.(sequence_id, chain)] |> unique(),
    by = "sequence_id", all.x = T
  )

  daash$topCalls[,region:=gsub("IG[HKL]([VDJCG]).+", "\\1", allele)]
  daash$topCalls[region=="G", region:="C"]

  daash$topCalls[, preferred_top_rank:=FALSE ][
    daash$topCalls[
      ,
      .SD[if(any(preferred)) preferred else rank==1,][rank==min(rank)],
      .(sequence_id, mab_id, region)
    ],
    preferred_top_rank := TRUE,
    on = .(sequence_id, mab_id, region, allele, rank)
  ]

  daash$alignments <-
    daash$alignments[
     ,preferred_top_rank:=FALSE
    ][
      data.table::dcast(
        daash$topCalls[preferred_top_rank == TRUE, -"mab_id"] |> unique(),
        sequence_id~region,
        value.var = "allele"
      ) |>
        setnames(c("V", "D", "J"), c("v_call", "d_call", "j_call"), skip_absent = TRUE) |>
        unique(),
      preferred_top_rank:=TRUE,
      on = {
        if("D" %in% daash$topCalls$region)
          c("sequence_id", "v_call", "d_call", "j_call")
        else
          c("sequence_id", "v_call", "j_call")
      }
    ] |> unique()

  daash$topCalls <- merge(
    daash$topCalls,
    daash$sequence[,.(sequence_id, mab_id, mab_name_std)] |> unique(),
    by = c("mab_id", "sequence_id")
  )

  daash$alignments <- merge(
    daash$alignments,
    daash$sequence[,.(sequence_id, mab_id, mab_name_std)] |> unique(),
    by = "sequence_id",
    allow.cartesian = TRUE
  )

  daash$pdbAccession <- merge(
    daash$pdbAccession,
    daash$sequence[,.(sequence_id, mab_id, mab_name_std)] |> unique(),
    by = c("mab_id", "sequence_id")
  )

  keycols <- c("sequence_id","mab_id","mab_name_std","chain")

  data.table::setcolorder(daash$alignments,     c(keycols,"stop_codon","vj_in_frame","productive","rev_comp","complete_vdj","v_call","d_call","j_call","sequence_alignment","germline_alignment","sequence_alignment_aa","germline_alignment_aa","v_alignment_start","v_alignment_end","d_alignment_start","d_alignment_end","j_alignment_start","j_alignment_end","v_sequence_alignment","v_sequence_alignment_aa","v_germline_alignment","v_germline_alignment_aa","d_sequence_alignment","d_sequence_alignment_aa","d_germline_alignment","d_germline_alignment_aa","j_sequence_alignment","j_sequence_alignment_aa","j_germline_alignment","j_germline_alignment_aa","fwr1","fwr1_aa","cdr1","cdr1_aa","fwr2","fwr2_aa","cdr2","cdr2_aa","fwr3","fwr3_aa","fwr4","fwr4_aa","cdr3","cdr3_aa","junction","junction_length","junction_aa","junction_aa_length","v_score","d_score","j_score","total_score","v_cigar","d_cigar","j_cigar","v_support","d_support","j_support","v_identity","d_identity","j_identity","v_sequence_start","v_sequence_end","v_germline_start","v_germline_end","d_sequence_start","d_sequence_end","d_germline_start","d_germline_end","j_sequence_start","j_sequence_end","j_germline_start","j_germline_end","fwr1_start","fwr1_end","cdr1_start","cdr1_end","fwr2_start","fwr2_end","cdr2_start","cdr2_end","fwr3_start","fwr3_end","fwr4_start","fwr4_end","cdr3_start","cdr3_end","np1","np1_length","np2","np2_length","preferred_top_rank","run_application"))
  data.table::setcolorder(daash$topCalls,       c(keycols,"region","allele","percent_identity","matches","alignment_length","score","rank","preferred","preferred_source","preferred_top_rank","run_application"))
  data.table::setcolorder(daash$sequences,      c(keycols,"sequence_aa","sequence_nt"))
  data.table::setcolorder(daash$runInformation, c("run_application","run_information"))

  data.table::setorderv(daash$alignments, keycols)
  data.table::setorderv(daash$topCalls,   c(keycols, "rank"))
  data.table::setorderv(daash$sequences,  keycols)

  return(daash)
}

fetchDaashVariableDefinitions <- function(daash, config) {

  queries <- list(
    "topCalls"        = "sequence_germline"               ,
    "alignments"      = "alignment"                       ,
    "sequences"       = "donor_mab_sequence_header_source",
    "alleleSequences" = "allele_sequence"                 ,
    "runInformation"  = "alignment_run"                   ,
    "pdbAccession"    = "donor_mab_sequence_pdb_accession"
  )

  varInfo <- Map(f = \(query, query_name){
    getVarInfo(query, names(daash[[query_name]]), config$labkeyUrlBase, "CDS")
  }, queries, names(queries))

  names(varInfo) <- names(queries)

  return(varInfo)
}

publicationSqlCall <- function(){
"
SELECT publication.id as publication_id, label, author_first as first_author, author_all as all_authors, title, journal_short journal, date publication_date,
link, pmid as pubmed_id, related_studies, studies_with_data, filename IS NOT NULL as publication_data_available, document_id,
filename as remote_path
FROM publication
LEFT OUTER JOIN
  (
    SELECT GROUP_CONCAT(DISTINCT prot, ', ') AS related_studies, publication_id
    FROM studypublication
    GROUP BY publication_id
  ) sp
  ON sp.publication_id = publication.id
LEFT OUTER JOIN
  (
  SELECT GROUP_CONCAT(DISTINCT prot, ', ') AS studies_with_data, publication_id
  FROM (
    studypublication
    LEFT OUTER JOIN
      (
        SELECT study_name, data_availability FROM study
      ) sdy
      ON sdy.study_name = prot
    )
  WHERE data_availability IS NOT NULL
  GROUP BY publication_id
  ) da
  ON da.publication_id = publication.id
LEFT OUTER JOIN
  (
    SELECT filename, document_id, label, publication_id FROM learn_publicationdata
  ) pd
  ON pd.publication_id = publication.id
"
}

datasetCountQuery <- function(group = NULL, group_label = NULL) {
  paste(
    "SELECT",
    "ds.Name AS assay_identifier,",
    "ds.Label AS assay_label,",
    "ds_n.n",
    "FROM",
    "(",
    makeCountQuery("ICS", group, group_label),
    "UNION",
    makeCountQuery("BAMA", group, group_label),
    "UNION",
    makeCountQuery("ELISPOT", group, group_label),
    "UNION",
    makeCountQuery("NAb", group, group_label),
    "UNION",
    makeCountQuery("NABMAb", group, group_label),
    "UNION",
    makeCountQuery("PKMAb", group, group_label),
    "UNION",
    makeCountQuery("BCR_Sequence", group, group_label),
    "UNION",
    makeCountQuery("Demographics", group, group_label),
    ") AS ds_n",
    "INNER JOIN DataSets AS ds ON ds.Name = ds_n.Name",
    "WHERE ds_n.n > 0"
  )
}

makeCountQuery <- function(dataset, group = NULL, group_label = NULL) {
  paste(
    "SELECT",
    "COUNT(participantid) AS n,",
    paste0("'", dataset, "' AS Name"),
    "FROM",
    dataset,
    ifelse(
      !is.null(group),
      paste("WHERE", paste(paste0("participantid.\"", group, "\" = '", group_label, "'"), collapse = ' OR ')),
      ""
    )
  )
}

removeContainerId <- function(lk){
  suppressWarnings(
    lk[,-c("container","Container")]
  )
}

fetchLanlMetadata <- function(lanl_id){

  url <- paste0("https://www.hiv.lanl.gov/mojo/immunology/api/v1/epitope/ab?", paste0("id=", lanl_id, collapse = "&"))

  tryUrl <- function(url){
    tryCatch({
      httr::GET(url)
    }, error = function(e) {
      if(grepl("SSL certificate problem: unable to get local issuer certificate", e$message))
        stop("There was an error verifying the LANL SSL certificate. No metadata was retrieved.")
      if(grepl("Timeout was reached", e$message))
        return(list(status=408))
      return(list(status=-1))
    })
  }

  res <- tryUrl(url)

  timeout <- 0
  while(res$status != 200 & timeout <= 5){
    Sys.sleep(1)
    timeout <- timeout + 1
    res <- tryUrl(url)
  }

  if(res$status != 200){
    stop(
      sprintf(
        "Error status %s. LANL antibody metadata fetch failed. Metadata may be available via a web browser at `https://www.hiv.lanl.gov`.",
        ifelse(res$status == -1, "unknown", res$status)
      )
    )
  }

  tryCatch(
    json <- data.table(fromJSON(content(res, as="text")[[1]])[["epitopes"]]),
    error = \(e) stop("LANL antibody metadata fetch failed. Could not parse return from LANL to JSON.")
  )

  return(data.table(json[["epitopes"]]))

}


fetchProcessLanlMetadata <- function(mabMetadata){

  lanlIds <- mabMetadata$mab_lanl_id |> na.omit()
  if(length(lanlIds) == 0)

  message("Fetching metadata from LANL for ", length(mabMetadata$mab_lanl_id |> na.omit()), " mAbs.")

  getQueryLimits <- \(tab, field, limit = 100){
    sids <- unique(tab[[field]]) |> na.omit()
    srts <- seq(1, length(sids), limit)
    ends <- shift(seq(0, length(sids), limit), fill = length(sids), type="lead") |> unique()
    Map(\(srt, end){
      sids[srt:end]
    }, srts, ends)
  }

  raw <- lapply(
    getQueryLimits(mabMetadata, "mab_lanl_id"),
    fetchLanlMetadata
  )

  lanlMeta <- raw |>
    rbindlist(fill = TRUE)

  isolation_ref <- Map(\(cite, id) {
    setDT(cite)
    cite[
      isolation_ref == TRUE,
      .(
        isolation_ref =
          paste0(
            "pubmed_id: ", pubmed_id, ", ",
            "dio: ", doi, ", ",
            "issn: ", issn
          ),
        id = id
      )
    ]
  }, lanlMeta$cite, lanlMeta$id) |>
    rbindlist()

  lanlMeta <- merge(lanlMeta, isolation_ref, by = "id", all.x = TRUE)

  lanlMeta[,
           `:=`(
             patient=NULL, cite=NULL, note=NULL, keyword=NULL, origprotein_id=NULL, subprotein_id=NULL,
             ab_contacts = lapply(ab_contacts, \(.) {
               ifelse(length(.) != 0, paste(., collapse = ", "), NA)
             }) |> unlist()
           )]

  nestFill <- \(col, id){
    fill <- lapply(col, \(col) is.null(col) || length(col) == 0) |> unlist()
    col[fill]  <- Map(\(.) list(id = .), id[fill])
    col[!fill] <- Map(\(., ..){ .$id <- ..; return(.) }, col[!fill], id[!fill])
    return(col)
  }

  nestParse <- \(col, id){
    nestFill(col, id) |>
      Map(f = \(.) {
        . <- .[!grepl("_id$", names(.))]
        Map(\(.) {
          paste(., collapse = ",")
        }, .)
      })
  }

  flattenNames <- lapply(lanlMeta, is.list) |>
    unlist() |>
    which(x=_) |>
    names()

  lanlMeta[,id := as.character(id)]

  for(nm in flattenNames) {
    hold <- nestParse(lanlMeta[[nm]], lanlMeta$id) |>
      rbindlist(fill = TRUE) |>
      unique()
    lanlMeta[[nm]] <- NULL
    lanlMeta <- merge(lanlMeta, hold, by = "id", all.x = TRUE)
  }

  return(lanlMeta)

}

getVarInfo <- function(assay_identifier, fields, labkeyUrlBase, schema = "study"){
  labkey.getQueryDetails(
    baseUrl = labkeyUrlBase,
    folderPath = "CAVD",
    schemaName = schema,
    queryName = assay_identifier
  ) |>
    setDT() |>
    _[, .(field_name = fieldName, caption, description)] |>
    _[field_name %in% fields]
}

downloadDocuments <- function(availableDocuments, downloadDir = tempdir()) {

  availableDocuments <-
    availableDocuments[,
    {

      src <- remote_path
      dst <- file.path(downloadDir, basename(src))

      message("downloading ", basename(src), " to `", downloadDir, "`...")

      ret <-
        suppressMessages(
          tryCatch(
            labkey.webdav.getByUrl( url, localFilePath = dst, overwrite = TRUE ),
            error = \(e) FALSE
          )
        )

      success <- ifelse(
        !is.null(ret) && !is.na(ret) && ret == FALSE,
        FALSE,
        file.exists(dst)
      )

      .(source = src, destination = dst, success = success)

    }, url][ availableDocuments, on = "url" ]

  if(any(availableDocuments[,!success]))
    warning("Failed to download: ", paste0(availableDocuments[success == FALSE, basename(source)], collapse = ", "))

  attr(availableDocuments, "dsr_type") <- "downloadDocuments"

  return(availableDocuments)
}

unzipDocuments <- function(downloadDocuments){

  downloadDocuments[
    success & destination %like% ".+\\.zip",
    {
      suppressWarnings(
        dir.create(tools::file_path_sans_ext(destination))
      )
      unzip(destination, exdir = tools::file_path_sans_ext(destination), overwrite = TRUE)
      .(unzipDir = tools::file_path_sans_ext(destination))
    }, destination
  ][downloadDocuments, on = "destination"]

}

loadDocuments <- function(downloadDocuments){

  downloadDocuments[,.(
    datasets = unzipDir |>
      list.files("\\.csv$", full.names = T) |>
      lapply(fread)
  ), unzipDir
  ][downloadDocuments, on = "unzipDir"]

}

setDatasetNames <- function(datasets){
  for(i in datasets){
    setnames(
      i,
      c("prot", "study_prot", "SubjectId", "SubjectVisit/Visit"),
      c("study_id", "study_id", "subject_id", "subject_visit"),
      skip_absent=TRUE
    )
    setnames(
      i,
      names(i),
      tolower(names(i))
    )
    setcolorder(i, "study_id", before = 1, skip_absent = TRUE)
  }
}

cleanReservedDataSpaceR6 <- function(nm){
  nm <- nm[
    !nm %in% c(
      ".__enclos_env__", "clone", "refresh", "print", "initialize", "config",
      "getStudy", "getGroup", "getMab", "filterMabGrid", "resetMabGrid",
      "mabGridSummary", "mabGrid", "virusMetadata"
    )
  ] |>
    sort()
}

labkey.getRequestOptions <- getFromNamespace("labkey.getRequestOptions", "Rlabkey")
labkey.get <- getFromNamespace("labkey.get", "Rlabkey")
labkey.webdav.getByUrl <- getFromNamespace("labkey.webdav.getByUrl", "Rlabkey")

