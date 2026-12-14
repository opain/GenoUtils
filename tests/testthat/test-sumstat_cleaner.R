##########
# head_interp
##########

test_that("head_interp interprets standard headers correctly", {
  # Create a mock data frame with standard column names
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    OR = c(1.2, 0.8),
    SE = c(0.1, 0.2),
    Z = c(3.2, -1.5),
    INFO = c(0.9, 0.8),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    CHR = c(1, 1),
    BP = c(12345, 12346)
  )

  # Run the function
  header_info <- head_interp(mock_data)

  # Test if the function correctly interpreted the header
  expected_interpreted <- c("A1","A2","BETA","BP","CHR","INFO","N","OR","P","SE","SNP","Z")
  expect_equal(header_info$Interpreted, expected_interpreted)
})

test_that("head_interp handles alternative headers correctly", {
  # Create a mock data frame with alternative column names
  mock_data <- data.table(
    RSID = c("rs1", "rs2"),
    ALLELE1 = c("A", "G"),
    ALLELE2 = c("T", "C"),
    EFFECT = c(0.5, -0.3),
    ODDS_RATIO = c(1.2, 0.8),
    STDERR = c(0.1, 0.2),
    ZSCORE = c(3.2, -1.5),
    IMPINFO = c(0.9, 0.8),
    PVAL = c(0.001, 0.05),
    WEIGHT = c(1000, 2000),
    CHROM = c(1, 1),
    POS = c(12345, 12346)
  )

  # Run the function
  header_info <- head_interp(mock_data)

  # Test if the function correctly interpreted the alternative headers
  expected_interpreted <- c("A1","A2","BETA","BP","CHR","INFO","N","OR","P","SE","SNP","Z")
  expect_equal(header_info$Interpreted, expected_interpreted)
})

test_that("head_interp identifies and excludes unrecognized headers", {
  # Create a mock data frame with some unrecognized column names
  mock_data <- data.table(
    RSID = c("rs1", "rs2"),
    ALLELE1 = c("A", "G"),
    UNKNOWN_COL = c("X", "Y"),
    ANOTHER_UNKNOWN = c("X", "Y"),
    ODDS_RATIO = c(1.2, 0.8),
    PVAL = c(0.001, 0.05)
  )

  # Run the function
  header_info <- head_interp(mock_data)

  # Test if the function correctly identifies and excludes unrecognized headers
  expect_false("UNKNOWN_COL" %in% header_info$Interpreted)
  expect_true(any(header_info$Original == "UNKNOWN_COL" & header_info$Reason == "Not recognised"))

  # Every unrecognised column must be reported as such, not just the first
  expect_true(any(header_info$Original == "ANOTHER_UNKNOWN" & header_info$Reason == "Not recognised"))
})

test_that("head_interp only reports 'Duplicated' for genuine duplicates", {
  # PVAL and P_VALUE both interpret as P, so the second is a real duplicate
  mock_data <- data.table(
    RSID = c("rs1", "rs2"),
    PVAL = c(0.001, 0.05),
    P_VALUE = c(0.001, 0.05)
  )

  header_info <- head_interp(mock_data)

  expect_equal(header_info$Reason[header_info$Original == "P_VALUE"], "Duplicated")
  expect_equal(as.character(header_info$Keep[header_info$Original == "P_VALUE"]), "FALSE")
  expect_equal(as.character(header_info$Keep[header_info$Original == "PVAL"]), "TRUE")
})

test_that("head_interp recognises rs_id, N_case and N_ctrl", {
  mock_data <- data.table(
    rs_id = c("rs1", "rs2"),
    N_case = c(100, 100),
    N_ctrl = c(900, 900)
  )

  header_info <- head_interp(mock_data)

  expect_equal(header_info$Interpreted[header_info$Original == "rs_id"], "SNP")
  expect_equal(header_info$Interpreted[header_info$Original == "N_case"], "N_CAS")
  expect_equal(header_info$Interpreted[header_info$Original == "N_ctrl"], "N_CON")
  expect_true(all(header_info$Keep == "TRUE"))
})

############
# format_header
############

test_that("format_header updates header and validates required columns", {
  # Create a mock data frame with standard column names
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000)
  )

  # Run the function
  formatted_data <- format_header(mock_data)

  # Test if the function correctly updated the header
  expected_colnames <- c("SNP", "A1", "A2", "BETA", "P", "N")
  expect_equal(names(formatted_data), expected_colnames)
})

test_that("format_header handles missing required columns", {
  # Create a mock data frame missing required columns
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G")
    # Missing A2, BETA, P, and N columns
  )

  # Expect an error when required columns are missing
  expect_error(format_header(mock_data))
})

test_that("format_header logs messages to console or file", {
  # Create a mock data frame that will trigger a warning message
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    FRQ_A = c(0.1,0.2)
  )

  # Run the function with logging to console
  expect_output(print(format_header(mock_data)), "Warning:")

  # Run the function with logging to a file
  log_file <- tempfile()
  expect_silent(format_header(mock_data, log_file = log_file))
  log_content <- readLines(log_file)
  expect_true(any(grepl("Warning:", log_content)))
})

test_that("format_header handles alternative headers correctly", {
  # Create mock data with alternative column names that are valid in the dictionary
  mock_data <- data.table(
    RSID = c("rs1", "rs2"),
    ALLELE1 = c("A", "G"),
    ALLELE2 = c("T", "C"),
    EFFECT = c(0.5, -0.3),
    PVAL = c(0.001, 0.05),
    N = c(1000, 2000)
  )

  # Run the function
  formatted_data <- format_header(mock_data)

  # Test if the function correctly interpreted and updated the alternative headers
  expected_colnames <- c("SNP", "A1", "A2", "BETA", "P", "N")
  expect_equal(names(formatted_data), expected_colnames)
})

test_that("format_header validates related optional columns correctly", {
  # Create mock data where related optional columns are present/absent
  # Case 1: Both N_CAS and N_CON are present
  mock_data_1 <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    N_CAS = c(500, 1000),
    N_CON = c(500, 1000)
  )

  # Case 2: Only one of N_CAS or N_CON is present
  mock_data_2 <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N_CAS = c(500, 1000)
    # Missing N_CON
  )

  # Run the function and test
  formatted_data_1 <- format_header(mock_data_1)
  expect_true(all(c("N_CAS", "N_CON") %in% names(formatted_data_1)))

  expect_error(format_header(mock_data_2))
})

test_that("format_header functions correctly with no errors or warnings", {
  # Create mock data with no errors or warnings expected
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    CHR = c(1, 1),
    BP = c(12345, 12346)
  )

  # Run the function
  formatted_data <- format_header(mock_data)

  # Test if the function runs without errors or warnings and correctly updates the header
  expected_colnames <- c("SNP", "A1", "A2", "BETA", "P", "N", "CHR", "BP")
  expect_equal(names(formatted_data), expected_colnames)
})

test_that("head_interp retains a CHR column whose values carry a 'chr' prefix", {
  # Chromosome values like 'chr1' must not cause CHR to be dropped as non-numeric
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    CHR = c("chr1", "chr22"),
    BP = c(12345, 12346)
  )

  header_info <- head_interp(mock_data)

  expected_interpreted <- c("A1","A2","BETA","BP","CHR","N","P","SNP")
  expect_equal(header_info$Interpreted, expected_interpreted)
})

test_that("format_header strips a 'chr' prefix from chromosome values", {
  mock_data <- data.table(
    SNP = c("rs1", "rs2"),
    A1 = c("A", "G"),
    A2 = c("T", "C"),
    BETA = c(0.5, -0.3),
    P = c(0.001, 0.05),
    N = c(1000, 2000),
    CHR = c("chr1", "chr22"),
    BP = c(12345, 12346)
  )

  formatted_data <- format_header(mock_data)

  expect_true("CHR" %in% names(formatted_data))
  expect_equal(formatted_data$CHR, c("1", "22"))
})

#########
# sumstat_cleaner.R
#########

test_that("run sumstat_cleaner.R script with raw_sumstats_1", {
  # Specify location of relevent files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_1, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_1<-readRDS(system.file("extdata", "sumstat_cleaner_output_1.rds", package = "GenoUtils"))

  # Order columns
  cleaned<-cleaned[, names(sumstat_cleaner_output_1$sumstats), with=F]

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_1$sumstats, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_2<-readRDS(system.file("extdata", "sumstat_cleaner_output_2.rds", package = "GenoUtils"))

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_2$sumstats, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2 and --n_filter_flag T", {
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempfile(); dir.create(tmp_dir)
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --munged T --n_filter_flag T --output ", tmp_dir,"/clean"))
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))
  munged<-fread(paste0(tmp_dir,"/clean.munged.sumstats.gz"))
  sumstat_cleaner_output_2<-readRDS(system.file("extdata", "sumstat_cleaner_output_2.rds", package = "GenoUtils"))
  # Low-N variants are kept but flagged; the rest match the default (removing) output
  expect_true(sum(!cleaned$N_OK) > 0)
  expect_equal(cleaned[N_OK == TRUE][, N_OK := NULL][], sumstat_cleaner_output_2$sumstats)
  expect_equal(nrow(munged), sum(cleaned$N_OK))
  expect_match(paste(readLines(paste0(tmp_dir, "/clean.n_check.json")), collapse = ""), paste0('"n_flagged_low_n": ', sum(!cleaned$N_OK)))
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2 with allele codes in lower case", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Convert A1 and A2 to lower case
  raw_sumstats_2$A1<-tolower(raw_sumstats_2$A1)
  raw_sumstats_2$A2<-tolower(raw_sumstats_2$A2)

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_2<-readRDS(system.file("extdata", "sumstat_cleaner_output_2.rds", package = "GenoUtils"))

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_2$sumstats, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2 when N is not specified", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Remove N column
  raw_sumstats_2$N<-NULL

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  status <- system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"), ignore.stdout = TRUE, ignore.stderr = TRUE)

  # Expect that the status is not 0, indicating an error
  expect_true(status != 0, info = "The command should fail and return a non-zero exit status.")
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2 when N is provided as parameter", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Remove N column
  raw_sumstats_2$N<-NULL

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --n 10000 --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_2<-readRDS(system.file("extdata", "sumstat_cleaner_output_2.rds", package = "GenoUtils"))
  sumstat_cleaner_output_2$sumstats$N<-10000

  # N is the same for every variant, so no variants are removed for low sample size (the
  # example output, made with per-variant N, lacks the low-N variants); the rest are unchanged
  expect_true(all(cleaned$N == 10000))
  expect_equal(nrow(cleaned), 293)
  expect_equal(sumstat_cleaner_output_2$sumstats,
               cleaned[cleaned$SNP %in% sumstat_cleaner_output_2$sumstats$SNP, ])
})

test_that("run sumstat_cleaner.R script with raw_sumstats_2 and test restricted to chr22", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Write test GWAS sumstats as temporary file on disk
  fwrite(raw_sumstats_2, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean --test chr22"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_3<-readRDS(system.file("extdata", "sumstat_cleaner_output_3.rds", package = "GenoUtils"))

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_3, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_1 and but with '#' in column names", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  tmp <- raw_sumstats_1
  tmp <- tmp[, c("CHR", "SNP", "ORIGBP", "A1", "A2", "FREQ", "P", "BETA", "SE", "N"), with = F]
  names(tmp)[1] <- "#CHR"

  # Write test GWAS sumstats as temporary file on disk
  fwrite(tmp, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_1<-readRDS(system.file("extdata", "sumstat_cleaner_output_1.rds", package = "GenoUtils"))

  # Order columns
  cleaned<-cleaned[, names(sumstat_cleaner_output_1$sumstats), with=F]

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_1$sumstats, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_1 and but with CHR:BP:A1:A2 information in SNP column", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  tmp <- raw_sumstats_1
  tmp$SNP <- paste(tmp$`CHR`, tmp$ORIGBP, tmp$A1, tmp$A2, sep = ':')
  tmp$CHR <- NULL
  tmp$ORIGBP <- NULL

  # Write test GWAS sumstats as temporary file on disk
  fwrite(tmp, paste0(tmp_dir, '/raw.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data
  system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean"))

  # Read in cleaned sumstats
  cleaned<-fread(paste0(tmp_dir,"/clean.gz"))

  # Read in example output
  sumstat_cleaner_output_1<-readRDS(system.file("extdata", "sumstat_cleaner_output_1.rds", package = "GenoUtils"))

  # Order columns
  cleaned<-cleaned[, names(sumstat_cleaner_output_1$sumstats), with=F]

  # Test if the function runs without errors or warnings and correctly updates the header
  expect_equal(sumstat_cleaner_output_1$sumstats, cleaned)
})

test_that("run sumstat_cleaner.R script with raw_sumstats_1 subset missing chromosomes", {
  # Specify location of relevant files
  rscript_path <- file.path(Sys.getenv("R_HOME"), "bin", "Rscript")
  script_path <- system.file("scripts", "sumstat_cleaner.R", package = "GenoUtils")
  ref_path <- gsub( '22.rds','', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  tmp_dir<-tempdir()

  # Retain only chromosomes 21 and 22 so chromosomes 1-20 are absent from the target
  tmp <- data.table::copy(raw_sumstats_1)
  tmp <- tmp[tmp$CHR %in% c(21, 22), ]

  # Write test GWAS sumstats as temporary file on disk
  fwrite(tmp, paste0(tmp_dir, '/raw_missing_chr.txt'), sep=' ', na='NA', row.names=F)

  # Run sumstat_cleaner.R with test data (no --test, so ref_harmonise sees chr = 1:22)
  status <- system(paste0(rscript_path, " ", script_path ," --sumstats ",tmp_dir, "/raw_missing_chr.txt --ref_chr ",ref_path," --population EUR --output ", tmp_dir,"/clean_missing_chr"), ignore.stdout = TRUE, ignore.stderr = TRUE)

  # Script must complete without error
  expect_equal(status, 0L, info = "sumstat_cleaner.R must not error when the GWAS is missing chromosomes.")

  # Cleaned output must exist and contain only the chromosomes present in the target
  cleaned <- fread(paste0(tmp_dir, "/clean_missing_chr.gz"))
  expect_true(nrow(cleaned) > 0)
  expect_setequal(unique(cleaned$CHR), c(21, 22))

  # Log must record the absent chromosomes
  log_content <- readLines(paste0(tmp_dir, "/clean_missing_chr.log"))
  expect_true(any(grepl("absent from the target GWAS and skipped", log_content)))
})

##########
# discord_maf
##########

# Helper: build a target with reported FREQ and A1-oriented reference REF.FREQ.
.discord_targ <- function(ref, freq) {
  n <- length(ref)
  data.table(
    SNP = paste0("rs", seq_len(n)), A1 = "A", A2 = "G",
    BETA = 0, SE = 1, N = 1000, P = 0.5,
    FREQ = pmin(pmax(freq, 0), 1), REF.FREQ = pmin(pmax(ref, 0), 1)
  )
}

test_that("discord_maf keeps a concordant directional frequency and drops only discordant variants", {
  set.seed(1)
  ref <- runif(5000, 0.05, 0.95)
  res <- discord_maf(.discord_targ(ref, ref + rnorm(5000, 0, 0.02)), thresh = 0.2)
  expect_true("FREQ" %in% names(res))
  expect_gt(nrow(res), 4900)  # a few near-threshold variants may be removed, almost all kept
})

test_that("discord_maf keeps a concordant frequency even when the effect allele is always the minor allele", {
  # All reported values <= 0.5 but concordant with the reference => directional info must NOT be discarded.
  set.seed(2)
  ref <- runif(5000, 0.01, 0.49)
  res <- discord_maf(.discord_targ(ref, ref + rnorm(5000, 0, 0.02)), thresh = 0.2)
  expect_true("FREQ" %in% names(res))
  expect_gt(nrow(res), 4900)
})

test_that("discord_maf drops a folded minor-allele frequency, still filters on folded discordance, and proceeds (no error)", {
  # Folded MAF: magnitudes match the reference, effect allele often major. Direction is unusable
  # (so FREQ is dropped), but the per-variant magnitude check still applies: variants whose folded
  # MAF disagrees with the reference are removed, the rest proceed using REF.FREQ.
  set.seed(3)
  ref <- c(runif(2500, 0.02, 0.20), runif(2500, 0.80, 0.98))  # small reference MAF either side
  maf_ref <- pmin(ref, 1 - ref)
  freq <- maf_ref                                             # folded MAF, concordant in magnitude
  disc <- sample(5000, 500)                                   # 10% with a large folded-MAF discrepancy
  freq[disc] <- maf_ref[disc] + 0.30                          # still <= 0.5, so the column stays folded
  res <- discord_maf(.discord_targ(ref, freq), thresh = 0.2)
  expect_false("FREQ" %in% names(res))                        # direction-less column dropped
  expect_true("REF.FREQ" %in% names(res))
  expect_equal(nrow(res), 4500L)                              # the 500 folded-discordant variants removed
})

test_that("discord_maf errors when the reported frequency is the complement of the reference (alleles flipped)", {
  set.seed(4)
  ref <- runif(5000, 0.05, 0.95)
  expect_error(
    discord_maf(.discord_targ(ref, 1 - ref + rnorm(5000, 0, 0.02)), thresh = 0.2),
    "flipped"
  )
})

test_that("discord_maf errors when frequencies disagree even after folding (reference/population mismatch)", {
  set.seed(5)
  ref <- runif(5000, 0.05, 0.95)
  expect_error(
    discord_maf(.discord_targ(ref, runif(5000, 0.05, 0.95)), thresh = 0.2),
    "mismatch"
  )
})

##########
# resolve_ambig_strand
##########

# Harmonised-style input: 4 non-ambiguous + 4 ambiguous variants. REF.FREQ is aligned to A1.
.ambig_targ <- function(freq = TRUE){
  d <- data.table(
    A1 = c('A','C','G','T', 'A','C','T','G'),
    A2 = c('G','T','A','C', 'T','G','A','C'),
    BETA = c(0.1, 0.2, -0.1, 0.3, 0.5, -0.4, 0.2, 0.1),
    REF.FREQ = c(0.2, 0.3, 0.7, 0.1, 0.10, 0.80, 0.45, 0.30))
  d$IUPAC <- snp_iupac(d$A1, d$A2)
  if(freq) d$FREQ <- c(0.21, 0.31, 0.69, 0.12,
                       0.90,   # ambiguous, opposite side to REF.FREQ 0.10 -> complement
                       0.78,   # ambiguous, same side as REF.FREQ 0.80 -> keep
                       0.47,   # ambiguous, MAF > 0.4 -> unresolved
                       0.29)   # ambiguous, same side -> keep
  d
}

test_that("resolve_ambig_strand keeps ambiguous variants as reported on the forward strand", {
  res <- resolve_ambig_strand(.ambig_targ(), n_flipped = 5, n_nonambig_matched = 1000)
  expect_equal(attr(res, 'strand_check')$call, 'forward')
  expect_true(all(res$AMBIG_STRAND_OK))
  expect_equal(res$A1, .ambig_targ()$A1)
  expect_equal(res$REF.FREQ, .ambig_targ()$REF.FREQ)
})

test_that("resolve_ambig_strand complements ambiguous variants on the reverse strand", {
  res <- resolve_ambig_strand(.ambig_targ(), n_flipped = 995, n_nonambig_matched = 1000)
  expect_equal(attr(res, 'strand_check')$call, 'reverse')
  expect_true(all(res$AMBIG_STRAND_OK))
  expect_equal(res$A1, c('A','C','G','T', 'T','G','A','C'))    # only ambiguous complemented
  expect_equal(res$REF.FREQ, c(0.2, 0.3, 0.7, 0.1, 0.90, 0.20, 0.55, 0.70))
  expect_equal(res$BETA, .ambig_targ()$BETA)
})

test_that("resolve_ambig_strand resolves an inconsistent strand using reported frequency", {
  res <- resolve_ambig_strand(.ambig_targ(), n_flipped = 500, n_nonambig_matched = 1000)
  sc <- attr(res, 'strand_check')
  expect_equal(sc$call, 'inconsistent')
  expect_equal(sc$freq_resolution, 'used')
  expect_equal(res$AMBIG_STRAND_OK, c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_equal(res$A1[5:8], c('T','C','T','G'))                 # only variant 5 complemented
  expect_equal(res$REF.FREQ[5], 0.90)                           # now concordant with FREQ 0.90
  expect_equal(c(sc$n_freq_kept, sc$n_freq_flipped, sc$n_freq_maf_high), c(2, 1, 1))
})

test_that("resolve_ambig_strand cannot resolve an inconsistent strand without directional frequency", {
  res <- resolve_ambig_strand(.ambig_targ(freq = FALSE), n_flipped = 500, n_nonambig_matched = 1000)
  expect_equal(attr(res, 'strand_check')$freq_resolution, 'no_freq')
  expect_equal(res$AMBIG_STRAND_OK, rep(c(TRUE, FALSE), each = 4))
  expect_equal(res$A1, .ambig_targ()$A1)

  folded <- .ambig_targ()
  folded$FREQ <- pmin(folded$FREQ, 1 - folded$FREQ)
  res <- resolve_ambig_strand(folded, n_flipped = 500, n_nonambig_matched = 1000)
  expect_equal(attr(res, 'strand_check')$freq_resolution, 'folded')
  expect_equal(res$AMBIG_STRAND_OK, rep(c(TRUE, FALSE), each = 4))
})

# BBIS (sites inverted between GRCh37 and GRCh38), per segment (all non-ambiguous BBIS variants are
# BBIS sites; positions are segment base + offset):
# Segment 1 (SCZ-style): non-ambiguous flipped; 6 ambiguous with inverse frequency + 1 at MAF 0.48
#   -> frequency vote complements all 7, including the one frequency alone cannot resolve.
# Segment 2 (GWAS Catalog-style): non-ambiguous flipped, but 6 ambiguous with concordant frequency
#   + 1 at MAF 0.48 -> frequency vote keeps all 7 as reported.
# Segment 3: non-ambiguous not flipped; 1 ambiguous at MAF 0.48 (too few to vote) -> kept.
# Segment 4: non-ambiguous flipped; 1 ambiguous with inverse frequency (too few to vote) and 1 at
#   MAF 0.48 -> the first complemented by its own frequency, the second unresolved.
# Outside BBIS: 100 non-ambiguous, none flipped -> forward; 1 ambiguous kept.
.bbis_targ <- function(){
  # Non-ambiguous variants on both sides of 0.5, so FREQ is directional (not folded)
  na <- function(n, bp0) data.table(CHR = 1L, BP = bp0 + seq_len(n), A1 = 'A', A2 = 'G',
                                    REF.FREQ = rep(c(0.2, 0.8), length.out = n), FREQ = rep(c(0.21, 0.79), length.out = n))
  am <- function(bp, ref, freq) data.table(CHR = 1L, BP = bp, A1 = 'A', A2 = 'T', REF.FREQ = ref, FREQ = freq)
  d <- rbind(
    na(6, 1000), am(1101:1106, 0.1, 0.9), am(1107, 0.48, 0.52),
    na(6, 2000), am(2101:2106, 0.1, 0.12), am(2107, 0.48, 0.52),
    na(6, 3000), am(3107, 0.48, 0.52),
    na(6, 4000), am(4101, 0.1, 0.9), am(4107, 0.48, 0.52),
    na(100, 10000), am(20000, 0.3, 0.3))
  d$IUPAC <- snp_iupac(d$A1, d$A2)
  d
}
.bbis_sites <- function(){
  bp <- c(1001:1006, 1101:1107, 2001:2006, 2101:2107, 3001:3006, 3107, 4001:4006, 4101, 4107)
  data.table(CHR = 1L, BP = bp, SEG = as.integer(floor(bp / 1000)))
}
.bbis_flipped <- function(d) d$BP %in% c(1001:1006, 2001:2006, 4001:4006)

test_that("resolve_ambig_strand resolves BBIS ambiguous variants by the frequencies of their segment", {
  d <- .bbis_targ()
  res <- resolve_ambig_strand(d, n_flipped = NA, n_nonambig_matched = NA, flipped = .bbis_flipped(d), bbis = .bbis_sites())
  sc <- attr(res, 'strand_check')
  # Genome-wide call ignores BBIS sites, so it stays forward despite 18 flips among 124 non-ambiguous
  expect_equal(c(sc$n_flipped, sc$n_nonambig_matched), c(0, 100))
  expect_equal(sc$call, 'forward')
  a1 <- function(bp) res$A1[match(bp, res$BP)]
  expect_true(all(a1(1101:1107) == 'T'))                              # segment 1: complemented, incl. MAF 0.48
  expect_equal(res$REF.FREQ[res$BP == 1101], 0.9)
  expect_true(all(a1(2101:2107) == 'A'))                              # segment 2: kept despite flipped non-ambiguous
  expect_equal(a1(3107), 'A')                                         # segment 3: kept (no flips, too few to vote)
  expect_equal(a1(c(4101, 4107)), c('T', 'A'))                        # segment 4: own frequency; 4107 unresolved
  expect_equal(res$BP[!res$AMBIG_STRAND_OK], 4107)
  expect_equal(a1(20000), 'A')                                        # outside BBIS: forward
  expect_equal(unlist(sc[c('n_bbis_ambig', 'n_bbis_segments_ambig', 'n_bbis_segments_complemented', 'n_bbis_segments_kept',
                           'n_bbis_ambig_complemented', 'n_bbis_ambig_kept_freq', 'n_bbis_ambig_kept_nonambig',
                           'n_bbis_ambig_freq_complemented', 'n_bbis_ambig_freq_kept', 'n_bbis_ambig_unresolved',
                           'n_bbis_segments_nonambig_flipped', 'n_bbis_segments_nonambig_forward')]),
               c(17, 4, 1, 2, 7, 7, 1, 1, 0, 1, 3, 1), ignore_attr = TRUE)
})

test_that("resolve_ambig_strand without frequency keeps BBIS ambiguous variants only where nothing flipped", {
  d <- .bbis_targ(); d$FREQ <- NULL
  res <- resolve_ambig_strand(d, n_flipped = NA, n_nonambig_matched = NA, flipped = .bbis_flipped(d), bbis = .bbis_sites())
  expect_setequal(res$BP[!res$AMBIG_STRAND_OK], c(1101:1107, 2101:2107, 4101, 4107))
  expect_equal(res$A1[res$BP == 3107], 'A')
  expect_true(all(res$A1[res$IUPAC %in% c('S','W')] == 'A'))          # nothing complemented
})

test_that("resolve_ambig_strand requires the strand-flip flags with BBIS sites", {
  expect_error(resolve_ambig_strand(.bbis_targ(), n_flipped = 0, n_nonambig_matched = 100, bbis = .bbis_sites()), 'flipped')
})

test_that("ref_harmonise reports which rows were strand-flipped, without adding a column", {
  ref_path <- gsub('22.rds', '', system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
  ref <- readRDS(paste0(ref_path, '22.rds'))
  ref <- ref[!(ref$IUPAC %in% c('S','W')) & !duplicated(ref$BP_GRCh37), ]
  targ <- data.table(CHR = 22L, BP = ref$BP_GRCh37, SNP = ref$SNP, A1 = ref$A1, A2 = ref$A2, BETA = 0.1, SE = 0.05, P = 0.05, N = 1000)
  flip <- seq_len(nrow(targ)) %% 10 == 0
  targ$A1[flip] <- snp_allele_comp(targ$A1[flip]); targ$A2[flip] <- snp_allele_comp(targ$A2[flip])
  res <- ref_harmonise(targ, ref_rds = ref_path, population = 'EUR', chr = 22)
  sf <- attr(res, 'strand_flip')
  expect_false('STRAND_FLIP' %in% names(res))
  expect_equal(length(sf$flipped), nrow(res))
  expect_equal(sum(sf$flipped), sf$n_flipped)
  expect_setequal(res$SNP[sf$flipped], targ$SNP[flip])
})

#########
# Sample size (N): calc_mean_freq, resolve_n, check_n
#########

test_that("head_interp recognises effective sample size columns", {
  d <- data.table(SNP = 'rs1', A1 = 'A', A2 = 'G', BETA = 0.1, SE = 0.01, NEFF = 1000, Neff_half = 500)
  res <- head_interp(d)
  expect_equal(res$Interpreted[match(c('NEFF','Neff_half'), res$Original)], c('NEFF','NEFFDIV2'))
  res <- head_interp(data.table(SNP = 'rs1', NEF = 1000)); expect_equal(res$Interpreted[res$Original == 'NEF'], 'NEFF')
  # No alias maps to more than one interpreted column
  expect_false(any(duplicated(unlist(lapply(ss_head_dict, unique)))))
})

test_that("format_header accepts NEFF with only one of N_CAS / N_CON", {
  d <- data.table(SNP = paste0('rs', 1:3), A1 = 'A', A2 = 'G', BETA = 0.1, SE = 0.01, P = 0.5, NEFF = 1000, NCASE = 300)
  expect_silent(format_header(d, log_file = tempfile()))
})

test_that("calc_mean_freq weights by counts, sampling fraction, or averages", {
  d <- data.table(FRQ_A = c(0.2, 0.4), FRQ_U = c(0.1, 0.3))
  expect_equal(calc_mean_freq(d), c(0.15, 0.35))
  expect_equal(calc_mean_freq(d, sampling = 0.25), c(0.125, 0.325))
  d2 <- copy(d)[, `:=`(N_CAS = 100, N_CON = 300)]
  expect_equal(calc_mean_freq(d2, sampling = 0.5), c(0.125, 0.325))
  expect_null(calc_mean_freq(data.table(FREQ = 0.2)))
})

test_that("resolve_n prefers NEFF, then NEFFDIV2, then case/control counts, then N", {
  base <- data.table(SNP = paste0('rs', 1:2), N = c(4000, 4000))
  expect_equal(resolve_n(copy(base)[, NEFF := c(3000, 3000)])$n_source, 'neff_column')
  r <- resolve_n(copy(base)[, NEFFDIV2 := c(1500, 1500)])
  expect_equal(r$n_source, 'neffdiv2_column'); expect_equal(r$sumstats$N, c(3000, 3000))
  r <- resolve_n(copy(base)[, `:=`(N_CAS = 1000, N_CON = 3000)])
  expect_equal(r$n_source, 'neff_from_counts'); expect_equal(r$sumstats$N, rep(4/(1/1000 + 1/3000), 2))
  r <- resolve_n(base)
  expect_equal(r$n_source, 'n_column'); expect_equal(r$sumstats$N, c(4000, 4000))
  r <- resolve_n(data.table(SNP = 'rs1'), n = 5000)
  expect_equal(r$n_source, 'user_n'); expect_equal(r$sumstats$N, 5000)
  expect_error(resolve_n(data.table(SNP = 'rs1')), 'must be provided')
})

test_that("resolve_n converts total N of a binary trait to effective N", {
  base <- data.table(SNP = paste0('rs', 1:2), N = c(4000, 4000))
  r <- resolve_n(base, sampling = 0.25, binary = TRUE, n_type = 'total')
  expect_equal(r$n_source, 'neff_from_total_and_fraction')
  expect_equal(r$sumstats$N, rep(4000 * 4 * 0.25 * 0.75, 2))
  # Effective N or continuous traits are left as supplied
  expect_equal(resolve_n(base, sampling = 0.25, binary = TRUE, n_type = 'effective')$sumstats$N, c(4000, 4000))
  expect_equal(resolve_n(base, sampling = 0.25, binary = FALSE, n_type = 'total')$sumstats$N, c(4000, 4000))
  # User-supplied total N is converted too
  r <- resolve_n(data.table(SNP = 'rs1'), n = 4000, sampling = 0.5, binary = TRUE, n_type = 'total')
  expect_equal(r$n_source, 'neff_from_total_and_fraction'); expect_equal(r$sumstats$N, 4000)
  # Total N without the case fraction cannot be converted
  expect_error(resolve_n(base, binary = TRUE, n_type = 'total'), 'proportion of cases')
})

test_that("resolve_n derives the missing case or control count from the total N", {
  r <- resolve_n(data.table(SNP = paste0('rs', 1:3), N = c(4000, 4000, 1000), N_CAS = c(1000, NA, 1000)))
  expect_equal(r$n_source, 'neff_from_counts')
  expect_equal(r$sumstats$N, c(4/(1/1000 + 1/3000), NA, NA))
  r <- resolve_n(data.table(SNP = 'rs1', N = 4000, N_CON = 3000))
  expect_equal(r$n_source, 'neff_from_counts'); expect_equal(r$sumstats$N, 4/(1/1000 + 1/3000))
  # A count without N is not enough
  expect_equal(resolve_n(data.table(SNP = 'rs1', N_CAS = 1000), n = 4000)$n_source, 'user_n')
})

test_that("resolve_n uses only the first source, leaving its missing values missing", {
  d <- data.table(SNP = paste0('rs', 1:3), NEFF = c(3000, NA, 3000), N = c(4000, 4000, 4000))
  r <- resolve_n(d)
  expect_equal(r$n_source, 'neff_column'); expect_equal(r$sumstats$N, c(3000, NA, 3000))
  # A typed N is not used when the file has an N column
  r <- resolve_n(data.table(SNP = 'rs1', N = NA_real_), n = 5000)
  expect_equal(r$n_source, 'n_column'); expect_true(is.na(r$sumstats$N))
  # Total N is not converted when a better source is present
  r <- resolve_n(data.table(SNP = 'rs1', N_CAS = 1000, N_CON = 3000, N = 4000), sampling = 0.25, binary = TRUE, n_type = 'total')
  expect_equal(r$n_source, 'neff_from_counts'); expect_equal(r$sumstats$N, 3000)
})

# Simulated cleaned sumstats whose SEs correspond to an effective sample size of neff
# (binary, log-odds scale: SE^2 = 4 / (2pq NEFF)) or to N with phenotypic SD sd_y (continuous).
.n_sim <- function(n_supplied, neff = 20000, binary = TRUE, sd_y = 1, m = 5000){
  set.seed(1)
  p <- runif(m, 0.05, 0.95)
  se <- if(binary) sqrt(4 / (2 * p * (1 - p) * neff)) else sd_y / sqrt(2 * p * (1 - p) * neff)
  data.table(SNP = paste0('rs', seq_len(m)), REF.FREQ = p, SE = se, BETA = rnorm(m, 0, se), P = runif(m, 1e-4, 1), N = n_supplied)
}

test_that("check_n passes when N is the effective sample size", {
  res <- check_n(.n_sim(20000), binary = TRUE)
  expect_equal(res$status, 'ok')
  expect_equal(res$ratio, 1, tolerance = 1e-6)
  expect_equal(res$implied_neff, 20000, tolerance = 1e-6)
})

test_that("check_n fails for half the effective sample size and for total N of an unbalanced study", {
  res <- check_n(.n_sim(10000), binary = TRUE)
  expect_equal(res$status, 'fail'); expect_equal(res$ratio, 0.5, tolerance = 1e-6)
  expect_match(res$message, 'NEFFDIV2')
  # 5% cases: total N = NEFF / (4 x 0.05 x 0.95), ratio 5.3
  res <- check_n(.n_sim(20000 / (4 * 0.05 * 0.95)), binary = TRUE)
  expect_equal(res$status, 'fail'); expect_match(res$message, 'total sample size')
  # linear-scale effects of a binary trait (SE ~10x smaller than log OR)
  res <- check_n(.n_sim(20000, neff = 20000 * 16), binary = TRUE)
  expect_equal(res$status, 'fail'); expect_match(res$message, 'linear')
})

test_that("check_n warns for moderate inconsistency (e.g. related individuals, 1.8x)", {
  res <- check_n(.n_sim(36000), binary = TRUE)
  expect_equal(res$status, 'warn'); expect_equal(res$ratio, 1.8, tolerance = 1e-6)
  expect_equal(check_n(.n_sim(36000), binary = TRUE, warn_upper = 2)$status, 'ok')
  expect_match(res$message, 'total number of cases and controls')
})

test_that("check_n accepts a ratio of 0.78 (e.g. a meta-analysis) and warns at 0.65", {
  expect_equal(check_n(.n_sim(15600), binary = TRUE)$status, 'ok')
  res <- check_n(.n_sim(13000), binary = TRUE)
  expect_equal(res$status, 'warn'); expect_match(res$message, 'not a fraction of it')
})

test_that("check_n uses FREQ over REF.FREQ and corrects for INFO", {
  x <- .n_sim(20000)
  x$FREQ <- x$REF.FREQ; x$REF.FREQ <- 0.5
  expect_equal(check_n(x, binary = TRUE)$ratio, 1, tolerance = 1e-6)
  # imputed dosages: var(G) = 2pq x INFO, so SE^2 is inflated by 1/INFO
  x$INFO <- 0.8; x$SE <- x$SE / sqrt(0.8)
  expect_equal(check_n(x, binary = TRUE)$ratio, 1, tolerance = 1e-6)
})

test_that("filter_low_n removes variants with low reported N", {
  x <- .n_sim(20000); low <- 1:500
  x$N[low] <- 10000
  out <- filter_low_n(x)
  expect_equal(nrow(out), nrow(x) - length(low))
  expect_false(any(out$SNP %in% x$SNP[low]))
  # constant N: nothing removed, even if SE varies
  x2 <- .n_sim(20000); x2$SE[low] <- x2$SE[low] * 2
  expect_equal(nrow(filter_low_n(x2)), nrow(x2))
})

test_that("filter_low_n with flag = TRUE keeps variants and marks low N in N_OK", {
  x <- .n_sim(20000); low <- 1:500
  x$N[low] <- 10000
  out <- filter_low_n(x, flag = TRUE)
  expect_equal(nrow(out), nrow(x))
  expect_equal(which(!out$N_OK), low)
  expect_true(all(filter_low_n(.n_sim(20000), flag = TRUE)$N_OK))
})

test_that("use_implied_neff replaces N with bounded per-variant implied NEFF", {
  x <- .n_sim(184305)
  x$SE[1:10] <- x$SE[1:10] / 10            # implausibly large implied NEFF
  out <- use_implied_neff(x)
  expect_equal(median(out$N), 20000, tolerance = 1e-6)
  expect_equal(max(out$N), 1.1 * 20000, tolerance = 1e-6)
})

test_that("check_n only reports for continuous or unknown traits, and is not assessable from Z-only input", {
  res <- check_n(.n_sim(20000, binary = FALSE, sd_y = 2), binary = FALSE)
  expect_equal(res$status, 'reported'); expect_equal(res$implied_sd_y, 2, tolerance = 1e-6)
  expect_equal(check_n(.n_sim(10000), binary = NA)$status, 'reported')
  expect_equal(check_n(.n_sim(10000), binary = TRUE, se_from_n = TRUE)$status, 'not_assessable')
  expect_equal(check_n(.n_sim(10000, m = 500), binary = TRUE)$status, 'not_assessable')
})
