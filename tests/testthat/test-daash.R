context("DAASH")

con <- connectDS(onStaging = onStaging)

test_that("DataSpaceDaash", {

  expect_error(
    daash <- con$getDaash(con$availablePublications),
    "Must pass an `availableMabs` or `availableDonors` object"
  )

  daash <- con$getDaash(con$availableDonors[donor_id == "cds_donor_44",])

  cap_output <- capture.output(daash$print())
  expect_length(cap_output, 41)

  expect_equal(cap_output[1],  "<DataSpaceDaash>")
  expect_equal(cap_output[2],  paste0("  URL: ", baseUrl))
  expect_match(cap_output[3],  "  User: \\S+@\\S+$")
  expect_match(cap_output[4],  "  Summary")
  expect_match(cap_output[5],  "  - \\d+ mAbs")
  expect_match(cap_output[6],  "  - \\d+ donors")
  expect_match(cap_output[7],  "  - \\d+ predicted structures")
  expect_match(cap_output[8],  "  MAbs loaded to object:")
  expect_match(cap_output[10], "  Donors loaded to object:")
  expect_match(cap_output[12], "  MAb structures to download:")

  expect_equal(
    cap_output[14:41],
    c(
      "  Available DAASH objects:",
      "    - availableStructures",
      "    - daashMetadata",
      "    - datasets",
      "    - donorMetadata",
      "    - mabMetadata",
      "    - variableDefinitions",
      "  Available DAASH methods:",
      "    - downloadAntibodyStructures",
      "    - getFastaFromSequences",
      "  Available Connection objects:",
      "    - availableDonors",
      "    - availableGroups",
      "    - availableMabMixtures",
      "    - availableMabs",
      "    - availablePublications",
      "    - availableStudies",
      "    - availableViruses",
      "    - lanlMabMetadata",
      "    - virusNameMappingTables",
      "  Available Connection methods:",
      "    - downloadPublicationData",
      "    - getDaash",
      "    - getDonors",
      "    - getGroups",
      "    - getMabs",
      "    - getStudies",
      "    - loadLanlMabMetadata"
    )
  )

  expect_true(
    daash$daashMetadata[,any(is.na(mab_id)) & any(!is.na(mab_id))]
  )

  expect_true(
    nrow(daash$mabMetadata) > 0 &
      nrow(daash$donorMetadata) > 0 &
      nrow(daash$daashMetadata) > 0
  )

  fasta <- daash$getFastaFromSequences()

  expect_true(
    fasta |>
      grep("^>", x=_) |>
      length() == nrow(daash$daashMetadata)
  )

  fastaPath <- tempfile()
  daash$getFastaFromSequences(path = fastaPath)
  expect_equal(
    length(readLines(fastaPath)), length(fasta)
  )

  fastaAa <- daash$getFastaFromSequences(sequenceType = "aa")
  fastaPathAa <- tempfile()
  daash$getFastaFromSequences(path = fastaPathAa, sequenceType = "aa")
  expect_equal(
    length(readLines(fastaPathAa)), length(fastaAa)
  )

  expect_true(
    all(strsplit(fasta[2], "")[[1]] %in% c("G", "A", "T", "C"))
  )

  expect_false(
    all(strsplit(fastaAa[2], "")[[1]] %in% c("G", "A", "T", "C"))
  )

  expect_true(
    grepl("j_score,total_score", paste(names(daash$datasets$alignments), collapse = ","))
  )

  expect_equal(
    length(daash$donorMetadata$donor_id), 1
  )
  
  expect_true(
    all(names(daash$datasets) %in% c("topCalls", "alignments", "sequences", "alleleSequences", "runInformation", "pdbAccession"))
  )

  daash <- con$getDaash(con$availableMabs[mab_name_std %like% "VRC01"])

  expect_true(
    all(names(daash$datasets) %in% c("topCalls", "alignments", "sequences", "alleleSequences", "runInformation", "pdbAccession"))
  )

  expect_equal(
    min(daash$datasets$topCalls$rank), 1
  )

  expect_equal(
    max(daash$datasets$topCalls$rank), 5
  )

  expect_true(
    all(grepl("VRC01", daash$mabMetadata$mab_name_std))
  )

  expect_true(
    any(grepl("NIH45", daash$donorMetadata$donor_code))
  )

  expect_true(
    all(grepl("VRC01", daash$daashMetadata$mab_name_std)) &
      any(grepl("NIH45", daash$daashMetadata$donor_code))
  )

  daash <- con$getDaash(con$availableMabs[mab_name_std %like% "VRC01"])

  ## test preferred_top_call for every mab queried, no dublicate regions
  expect_equal(
    daash$datasets$topCalls[
      preferred_top_rank == TRUE, .N, .(mab_id, sequence_id, region)
    ][N>1] |>
      nrow(),
    0,
    info=""
  )

  expect_true(
    any(grepl(" \\|\\| ", daash$datasets$topCalls$preferred_source)),
    info="expected collapsed `preferred_souce` values"
  )

  expect_equal(
    daash$datasets$topCalls[
        mab_name_std == "VRC01" &
          preferred_top_rank == TRUE &
          preferred == TRUE &
          allele %in% "IGHV1-2*02"
    ] |> nrow(),
    1
  )

  expect_true(
    nrow(daash$datasets$alignments) == nrow(unique(daash$datasets$alignments))
  )

  expect_true(
    all(names(daash$variableDefinitions) %in% names(daash$datasets))
  )

  dl <- tempdir()
  daash$downloadAntibodyStructures(dl)
  expect_true(
    length(list.files(dl, "\\.pdb$")) != 0
  )

  daashSeq <- con$getDaash("cds_seq_1")
  expect_error(
    daashSeq$downloadAntibodyStructures(dl)
  )

  daashSeq <- con$getDaash("cds_seq_100")
  daashSeq$downloadAntibodyStructures(dl)
  expect_true(
    any(grepl("cds_mab_410", list.files(dl, "\\.pdb$")))
  )

  vrc26 <- con$availableMabs[mab_name_std == "VRC26.UCA"] |>
    con$getDaash()

  expect_equal(
    nrow(vrc26$datasets$alignments[preferred_top_rank == TRUE]),
    1,
    info="light chain only query has unexpected alignment preferred top rank count"
  )

  expect_equal(
    nrow(vrc26$datasets$topCalls[preferred_top_rank == TRUE]),
    2,
    info="light chain only query has unexpected topCalls preferred top rank count"
  )

  c(
    "topCalls",
    "alignments",
    "sequences",
    "pdbAccession"
  ) |>
    sapply(\(nm) any(grepl("mab_name_std", names(daash$datasets[[nm]])))) |>
    all() |>
    expect_true(info="`mab_name_std` not found in daash datasets where required")

})
