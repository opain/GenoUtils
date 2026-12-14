#' Interpret the header of GWAS summary statistics
#'
#' This function interprets the header of GWAS (Genome-Wide Association Studies) summary statistics. It reads the header, matches column names to a predefined dictionary, and provides a data frame indicating the original and interpreted column names, whether each column is kept or ignored, the reason for ignoring any columns, and a description of each interpreted column.
#'
#' @param sub_ss A data frame or matrix containing GWAS summary statistics, where the column names represent different data fields.
#'
#' @return A data frame with columns 'Original' (original column names from `sub_ss`), 'Interpreted' (standardized column names based on a predefined dictionary), 'Keep' (logical indicating whether the column is kept), 'Reason' (reason for ignoring a column, if applicable), and 'Description' (description of the interpreted column).
#' @export
#'
#' @import data.table
#'
#' @examples
#' header_info <- head_interp(raw_sumstats_1)
#' print(header_info)
head_interp<-function(sub_ss){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(sub_ss)) {
    sub_ss <- data.table::as.data.table(sub_ss)
  }

  # Read in the header and interpret column names
  sub_header<-names(sub_ss)

  # Remove columns that are all NA
  sub_ss_comp<-sub_ss[,apply(sub_ss, 2, function(x) !(all(is.na(x)))), with=F]
  sub_header_comp<-names(sub_ss_comp)

  int_header <- sub_header_comp
  for(i in names(ss_head_dict)){
    int_header[toupper(int_header) %in% ss_head_dict[[i]]] <- i
  }
  int_header[!(toupper(int_header) %in% unlist(ss_head_dict))]<-NA

  # For columns interpreted as numeric fields, check values are actually numeric
  numeric_fields <- c('CHR','BP','P','OR','BETA','Z','SE','N','N_CAS','N_CON','NEFF','NEFFDIV2','FREQ','FRQ_A','FRQ_U','INFO')
  non_numeric_cols <- character(0)
  for(j in seq_along(int_header)){
    if(!is.na(int_header[j]) && int_header[j] %in% numeric_fields){
      col_vals <- sub_ss_comp[[sub_header_comp[j]]]
      if(int_header[j] == 'CHR'){
        col_vals <- sub('^chr', '', col_vals, ignore.case = TRUE)
      }
      numeric_vals <- suppressWarnings(as.numeric(as.character(col_vals)))
      if(all(is.na(numeric_vals))){
        non_numeric_cols <- c(non_numeric_cols, sub_header_comp[j])
        int_header[j] <- NA
      }
    }
  }

  # Show original and interpreted header
  header_interp <- data.frame(Original = sub_header_comp,
                              Interpreted = int_header)

  # Show columns that are ignored due to be irrelevant, duplicated, or all NA
  # NA entries are unrecognised columns, not duplicates, so exclude them from the
  # duplicate check - otherwise the 2nd+ unrecognised column reports 'Duplicated'
  unrecognised <- !(int_header %in% names(ss_head_dict))
  dup <- duplicated(int_header) & !is.na(int_header)
  header_interp$Keep<-!(unrecognised | dup)

  # Insert reason it was ignored
  header_interp$Reason<-NA
  header_interp$Reason[unrecognised]<-'Not recognised'
  header_interp$Reason[dup]<-'Duplicated'
  header_interp$Reason[header_interp$Original %in% non_numeric_cols] <- 'First 1000 rows non-numeric'

  # Show columns ignored due to missingness
  for(i in sub_header[!(sub_header %in% header_interp$Original)]){
    header_interp<-rbind(header_interp, data.frame(Original = i,
                                                   Interpreted = NA,
                                                   Keep=F,
                                                   Reason = 'First 1000 rows NA'))
  }

  header_interp[is.na(header_interp)]<-'NA'
  header_interp$Keep<-as.character(header_interp$Keep)

  # Insert description of each column after interpretation
  header_labels<-data.frame(Interpreted=c('SNP','CHR','BP','A1','A2','P','OR','BETA','Z','SE','N','N_CAS','N_CON','NEFF','NEFFDIV2','FREQ','FRQ_A','FRQ_U','INFO'),
                            Description=c("RSID for variant",
                                          "Chromosome number",
                                          "Base pair position",
                                          "Allele 1 (effect allele)",
                                          "Allele 2",
                                          "P-value of association",
                                          "Odds ratio effect size",
                                          "BETA effect size",
                                          "Z-score",
                                          "Standard error of log(OR) or BETA",
                                          "Total sample size",
                                          "Number of cases",
                                          "Number of controls",
                                          "Effective sample size",
                                          "Half the effective sample size",
                                          "Allele frequency",
                                          "Allele frequency in cases",
                                          "Allele frequency in controls",
                                          "Imputation quality"))

  header_interp<-merge(header_interp, header_labels, by='Interpreted', all.x=T)
  header_interp$Keep<-factor(header_interp$Keep, levels=c('TRUE','FALSE'))
  header_interp<-header_interp[order(header_interp$Keep),]
  header_interp<-header_interp[,c('Original','Interpreted','Keep','Reason','Description')]

  return(header_interp)
}

#' Check GWAS sumstat header is valid and update based on interpreted meaning
#'
#' This function checks if the header of a GWAS (Genome-Wide Association Studies) summary statistics dataset is valid and updates it based on interpreted meanings. It first interprets the header using `head_interp`, then logs the interpretation, checks for the presence of required columns, logs any errors or warnings, and finally updates the summary statistics dataset with the interpreted header.
#'
#' @param sumstats A data frame containing GWAS summary statistics where the column names are expected to be in the header.
#' @param log_file An optional string specifying the path and name of the log file where messages about the header interpretation and validation will be recorded. If NULL, messages are printed to the console.
#'
#' @return A data frame of GWAS summary statistics with updated and validated column names based on the interpreted header.
#' @export
#'
#' @import data.table
#'
#' @examples
#' formatted_ss_data <- format_header(raw_sumstats_1)
#' print(formatted_ss_data)
format_header<-function(sumstats, log_file = NULL){

  # Convert data.frame to data.table if necessary
  if (is.data.frame(sumstats)) {
    sumstats <- data.table::as.data.table(sumstats)
  }

  header_interpretation<-head_interp(sumstats[1:1000,])
  header_interpretation<-header_interpretation[match(names(sumstats), header_interpretation$Original),]

  log_add(log_file = log_file, message = '---------------')

  if(is.null(log_file)){
    print.data.frame(header_interpretation, row.names=F, quote=F, right=F)
  } else {
    sink(file = log_file, append = T)
    print.data.frame(header_interpretation, row.names=F, quote=F, right=F)
    sink()
  }

  log_add(log_file = log_file, message = '---------------')

  # Throw an error if required columns are not available
  error<-F
  messages <- NULL
  if(!all(c('A1','A2') %in% header_interpretation$Interpreted)){
    messages <- c(messages, "Error: Missing A1 and A2 information.")
    error<-T
  }
  if(!any(c('OR','BETA','Z') %in% header_interpretation$Interpreted)){
    messages <- c(messages, "Error: Effect size (BETA, OR, Z) must be present.")
    error<-T
  }
  if(!('SNP' %in% header_interpretation$Interpreted) & !(all(c('CHR','BP') %in% header_interpretation$Interpreted))){
    messages <- c(messages, "Error: Either SNP, or CHR and BP, must be present.")
    error<-T
  }
  if(any(c('N_CAS','N_CON') %in% header_interpretation$Interpreted) & sum(c('N_CAS','N_CON') %in% header_interpretation$Interpreted) == 1 & !any(c('N','NEFF','NEFFDIV2') %in% header_interpretation$Interpreted)){
    messages <- c(messages, "Error: Either N, NEFF, or both N_CAS and N_CON must be present.")
    error<-T
  }
  if(all(!(c('P','Z') %in% header_interpretation$Interpreted)) & all(!(c('BETA','OR','SE') %in% header_interpretation$Interpreted))){
    messages <- c(messages, "Error: Either P, Z, or both BETA/OR and SE must be present.")
    error<-T
  }
  if(any(c('FRQ_A','FRQ_U') %in% header_interpretation$Interpreted) & sum(c('FRQ_A','FRQ_U') %in% header_interpretation$Interpreted) == 1){
    messages <- c(messages, "Warning: Both FRQ_A and FRQ_U must be present for either to be considered.")
  }

  if(!is.null(messages)){
    log_add(log_file = log_file, message = messages)

    if(error){
      stop(paste(messages, sep='\n'))
    }
  }

  # Remove columns that are not interpreted (in-place to avoid copying)
  drop_cols <- names(sumstats)[!as.logical(header_interpretation$Keep)]
  if(length(drop_cols) > 0){
    sumstats[, (drop_cols) := NULL]
  }

  # Update sumstat header
  setnames(sumstats, names(sumstats), header_interpretation$Interpreted[as.logical(header_interpretation$Keep)])

  # Strip any leading 'chr' prefix from chromosome values (e.g. chr1 -> 1)
  if('CHR' %in% names(sumstats)){
    sumstats[, CHR := sub('^chr', '', as.character(CHR), ignore.case = TRUE)]
  }

  # Check whether SNP contains RSIDs or is CHR:BP:A1:A2
  if('SNP' %in% names(sumstats)){
    if(all(grepl("^\\d+:[0-9]+:.+:.+$", sumstats$SNP))){
      log_add(log_file = log_file, message = 'SNP column contains CHR:BP:A1:A2 information.')
      snp_dat<-data.table(do.call(rbind, strsplit(sumstats$SNP, ':')))
      if(!('CHR' %in% names(sumstats))){
        log_add(log_file = log_file, message = 'CHR information extracted from SNP column.')
        sumstats$CHR<-snp_dat$V1
      }
      if(!('BP' %in% names(sumstats))){
        log_add(log_file = log_file, message = 'BP information extracted from SNP column.')
        sumstats$BP<-snp_dat$V2
      }
      log_add(log_file = log_file, message = 'SNP column has been removed.')
      sumstats$SNP <- NULL
    }
  }

  return(sumstats)
}

#' Calculate average allele frequency across cases and controls
#'
#' This function calculates the average allele frequency across cases and controls in GWAS (Genome-Wide Association Study) summary statistics. It accounts for different scenarios based on the available data, such as when case and control counts are available, or when a sampling fraction is provided. The function also logs the method used for the calculation.
#'
#' @param sumstats A data frame containing GWAS summary statistics, which should include columns for allele frequencies in cases (`FRQ_A`), controls (`FRQ_U`), and optionally the number of cases (`N_CAS`) and controls (`N_CON`).
#' @param sampling Optional; a numeric value representing the sampling fraction of cases in the study population. If not provided or NA, and `N_CAS` and `N_CON` are missing, the function assumes equal case and control numbers.
#' @param log_file Optional; a string specifying the path and name of the log file to record the process of the function. If NULL or not provided, no logging is performed.
#'
#' @return Returns a numeric vector representing the average allele frequency across cases and controls. If allele frequency information is not available in `sumstats`, it returns NULL.
#' @export
#'
#' @examples
#' mean_freq <- calc_mean_freq(clean_sumstats_1, sampling = 0.5)
#' print(mean_freq)
calc_mean_freq<-function(sumstats, sampling = NA, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(sumstats)) {
    sumstats <- data.table::as.data.table(sumstats)
  }

  if(!all(c('FRQ_A','FRQ_U') %in% names(sumstats))){
    return(NULL)
  }

  if(all(c('N_CAS','N_CON') %in% names(sumstats))){
    FREQ <- ((sumstats$FRQ_A*sumstats$N_CAS) + (sumstats$FRQ_U*sumstats$N_CON))/(sumstats$N_CAS + sumstats$N_CON)
    log_add(log_file = log_file, message = 'Average allele frequency calculated weighted by N_CAS and N_CON.')
  } else if(!is.null(sampling) && !is.na(sampling)){
    FREQ <- (sumstats$FRQ_A*sampling) + (sumstats$FRQ_U*(1-sampling))
    log_add(log_file = log_file, message = 'Average allele frequency calculated weighted by sampling fraction.')
  } else {
    FREQ <- (sumstats$FRQ_A + sumstats$FRQ_U) / 2
    log_add(log_file = log_file, message = 'Average allele frequency calculated assuming N_CAS == N_CON.')
  }

  return(FREQ)
}

#' Create IUPAC Codes for pairs of SNP alleles
#'
#' This function takes two vectors representing pairs of alleles for SNP (Single Nucleotide Polymorphism) pairs and converts them into IUPAC (International Union of Pure and Applied Chemistry) codes. It returns an error message if the input vectors are of different lengths.
#'
#' @param x A character vector representing the first nucleotide of the allele pairs. Possible values are 'A', 'T', 'C', 'G'.
#' @param y A character vector of the same length as `x`, representing the second nucleotide of the allele pairs. Possible values are 'A', 'T', 'C', 'G'.
#'
#' @return A character vector of IUPAC codes corresponding to the input SNP allele pairs. If `x` and `y` are different lengths, the function prints an error message and does not return a value.
#' @export
#'
#' @examples
#' iupac_codes <- snp_iupac(clean_sumstats_1$A1, clean_sumstats_1$A2)
snp_iupac<-function(x=NA, y=NA){
  if(length(x) != length(y)){
    print('x and y are different lengths')
  } else {
    iupac<-rep(NA, length(x))
    iupac[x == 'A' & y =='T' | x == 'T' & y =='A']<-'W'
    iupac[x == 'C' & y =='G' | x == 'G' & y =='C']<-'S'
    iupac[x == 'A' & y =='G' | x == 'G' & y =='A']<-'R'
    iupac[x == 'C' & y =='T' | x == 'T' & y =='C']<-'Y'
    iupac[x == 'G' & y =='T' | x == 'T' & y =='G']<-'K'
    iupac[x == 'A' & y =='C' | x == 'C' & y =='A']<-'M'
    return(iupac)
  }
}

#' Detect the Genome Build of Target Using Reference Chromosome and Base Pair Information
#'
#' This function compares target SNP data with reference data to determine the genome build of the target. It checks chromosome and base pair concordance across different builds.
#'
#' @param ref A data frame containing reference SNP data with chromosome, base pair, and other relevant information.
#' @param targ A data frame containing target SNP data to be compared against the reference.
#' @param log_file An optional path to a log file where messages will be recorded.
#'
#' @return Returns the detected genome build as a character string, or NA if the build cannot be determined.
#' @export
#'
#' @examples
#' reference_data_path <- gsub('22.rds', '',
#'   system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
#' ref <- readRDS(paste0(reference_data_path,'22.rds'))
#' targ <- clean_sumstats_1[clean_sumstats_1$CHR == 22,]
#' detected_build <- detect_build(ref, targ)
detect_build<-function(ref, targ, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(ref)) {
    ref <- data.table::as.data.table(ref)
  }
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(!(all(c('CHR','BP') %in% names(targ)))){
    stop('CHR and BP columns must be present in targ.\n')
  }
  if(!(all(c("CHR","A1","A2") %in% names(targ)) & any(grepl('BP_GRCh', names(ref))))){
    stop('CHR, A1, A2 and BP coordinates must be present in ref.\n')
  }

  # Insert IUPAC codes if missing
  if(!('IUPAC' %in% names(targ))){
    targ$IUPAC <- snp_iupac(targ$A1, targ$A2)
  }
  if(!('IUPAC' %in% names(ref))){
    ref$IUPAC <- snp_iupac(ref$A1, ref$A2)
  }

  builds<-as.numeric(gsub('BP_GRCh','',names(ref)[grepl('BP_GRCh', names(ref))]))

  # Check target-ref condordance of BP across builds
  ref$CHR<-as.character(ref$CHR)
  targ$CHR<-as.character(targ$CHR)

  matched<-list()
  build_overlap<-NULL
  target_build<-NA
  for(build_i in builds){
    matched<-merge(targ, ref, by.x=c('CHR','BP','IUPAC'), by.y=c('CHR',paste0('BP_GRCh', build_i),'IUPAC'))
    overlap_target <- nrow(matched) / nrow(targ)  # Proportion of matched SNPs in target
    overlap_ref <- nrow(matched) / nrow(ref)      # Proportion of matched SNPs in reference

    overlap<-nrow(matched)/nrow(targ)
    build_overlap<-rbind(build_overlap, data.frame(build = build_i,
                                                   nsnp = nrow(matched),
                                                   overlap_target = overlap_target,
                                                   overlap_ref = overlap_ref))
    log_add(log_file = log_file, message = paste0('GRCh', build_i, ' match: ', round(overlap_target * 100, 2), '% (Target), ', round(overlap_ref * 100, 2), '% (Ref)'))
  }

  best_build <- build_overlap[which.max(build_overlap$overlap_target), ]

  # Set a threshold where either the target or reference overlap is greater than 10%
  target_build <- paste0('GRCh', best_build$build)

  return(target_build)
}

#' Convert SNP Alleles to Their Complementary Alleles
#'
#' This function converts each allele in a given vector to its complementary allele.
#'
#' @param x A character vector containing alleles ('A', 'T', 'C', 'G').
#'
#' @return A character vector with the complementary alleles.
#' @export
#'
#' @examples
#' complementary_alleles <- snp_allele_comp(c('A', 'C', 'G', 'T'))
snp_allele_comp<-function(x=NA){
  x_new<-x
  x_new[x == 'A']<-'T'
  x_new[x == 'T']<-'A'
  x_new[x == 'G']<-'C'
  x_new[x == 'C']<-'G'
  x_new[!(x %in% c('A','T','G','C'))]<-NA
  return(x_new)
}

#' Calculate Effective Sample Size
#'
#' This function calculates the effective sample size for a study based on the number of cases and controls.
#'
#' @param ncas The number of cases in the study.
#' @param ncon The number of controls in the study.
#'
#' @return Returns the effective sample size as a numeric value.
#' @export
#'
#' @examples
#' effective_size <- neff(1000, 1500)
neff<-function(ncas, ncon){
  return(4/((1/ncas)+(1/ncon)))
}

#' Resolve the sample size (N) column
#'
#' Sets the `N` column used downstream, preferring the effective sample size (NEFF) for
#' case-control GWAS. The first source present is used and the others are ignored: an `NEFF`
#' (effective N) column; an `NEFFDIV2` (half effective N) column, doubled; `N_CAS` and `N_CON`,
#' converted per variant with `neff()` (with an `N` column, one of `N_CAS` or `N_CON` is enough: the
#' other is N minus it); an `N` column, or `n` when no column is present. For a
#' binary trait whose N is the total sample size (`binary = TRUE`, `n_type = 'total'`), N is
#' converted to the effective sample size using the proportion of cases (`sampling`):
#' N x 4 x sampling x (1 - sampling). Variants missing the chosen source are left with a missing N.
#'
#' @param sumstats A data frame of GWAS summary statistics with interpreted column names.
#' @param n Optional; sample size used when the sumstats contain no sample size column.
#' @param sampling Optional; proportion of cases in the GWAS sample.
#' @param binary Optional; TRUE for a binary (case-control) trait, FALSE for continuous, NA if unknown.
#' @param n_type Optional; what the supplied N represents: 'effective', 'total' or 'unknown'.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return A list with `sumstats` (with an `N` column) and `n_source`, one of 'neff_column',
#'   'neffdiv2_column', 'neff_from_counts', 'neff_from_total_and_fraction', 'n_column' or 'user_n'.
#' @export
#'
#' @import data.table
#'
#' @examples
#' res <- resolve_n(data.frame(SNP = 'rs1', N_CAS = 1000, N_CON = 3000))
#' res$sumstats$N
resolve_n<-function(sumstats, n = NA, sampling = NA, binary = NA, n_type = NA, log_file = NULL){
  if (is.data.frame(sumstats)) {
    sumstats <- data.table::as.data.table(sumstats)
  }
  nm <- names(sumstats)
  na_val <- function(x) is.null(x) || length(x) == 0 || is.na(x)

  # Candidate per-variant sample sizes, in order of preference
  cand <- list()
  if('NEFF' %in% nm) cand$neff_column <- as.numeric(sumstats$NEFF)
  if('NEFFDIV2' %in% nm) cand$neffdiv2_column <- 2 * as.numeric(sumstats$NEFFDIV2)
  # Case and control counts; with the total N (N column), a missing count is N minus the other
  n_cas <- if('N_CAS' %in% nm) as.numeric(sumstats$N_CAS) else NULL
  n_con <- if('N_CON' %in% nm) as.numeric(sumstats$N_CON) else NULL
  counts_derived <- NA_character_
  if('N' %in% nm && xor(is.null(n_cas), is.null(n_con))){
    if(is.null(n_con)){ n_con <- as.numeric(sumstats$N) - n_cas; counts_derived <- 'N_CON' }
    else { n_cas <- as.numeric(sumstats$N) - n_con; counts_derived <- 'N_CAS' }
  }
  if(!is.null(n_cas) && !is.null(n_con)){
    ok <- is.finite(n_cas) & is.finite(n_con) & n_cas > 0 & n_con > 0
    cand$neff_from_counts <- ifelse(ok, neff(n_cas, n_con), NA_real_)
  }
  if('N' %in% nm){
    cand$n_column <- as.numeric(sumstats$N)
  } else if(!na_val(n)){
    cand$user_n <- rep(as.numeric(n), nrow(sumstats))
  }

  if(length(cand) == 0){
    stop("N (sample size) information must be provided.\n", call. = FALSE)
  }

  n_source <- names(cand)[1]
  N <- cand[[1]]

  # Total N of a binary trait -> effective N, using the proportion of cases
  if(isTRUE(binary) && identical(n_type, 'total') && n_source %in% c('n_column','user_n')){
    if(na_val(sampling) || !(sampling > 0 && sampling < 1)){
      msg <- 'The sample size is the total N of a binary trait, but the proportion of cases was not provided, so the effective sample size cannot be calculated.'
      log_add(log_file = log_file, message = paste0('ERROR: ', msg))
      stop(msg, call. = FALSE)
    }
    N <- N * 4 * sampling * (1 - sampling)
    n_source <- 'neff_from_total_and_fraction'
  }

  src_desc <- c(neff_column = 'the effective sample size (NEFF) column',
                neffdiv2_column = 'the half effective sample size (NEFFDIV2) column, doubled',
                neff_from_counts = 'the effective sample size calculated from the numbers of cases and controls (4/(1/N_CAS + 1/N_CON))',
                neff_from_total_and_fraction = paste0('the effective sample size approximated from the total sample size and the proportion of cases (N x 4 x ', sampling, ' x (1 - ', sampling, '))'),
                n_column = 'the N column',
                user_n = 'the sample size provided by the user')
  log_add(log_file = log_file, message = paste0('Sample size (N) is ', src_desc[[n_source]], '.'))
  if(n_source == 'neff_from_counts' && !is.na(counts_derived)){
    log_add(log_file = log_file, message = paste0(counts_derived, ' was calculated as the total sample size (N) minus ', setdiff(c('N_CAS','N_CON'), counts_derived), '.'))
  }
  if(length(cand) > 1){
    log_add(log_file = log_file, message = paste0('Other sample size sources ignored: ', paste(names(cand)[-1], collapse = ', '), '.'))
  }

  sumstats$N <- N
  return(list(sumstats = sumstats, n_source = n_source))
}

#' Effective sample size implied by each variant's standard error
#'
#' For a binary trait analysed by logistic regression, SE^2 is approximately
#' 4 / (var(G) x NEFF), so NEFF_j = 4 / (var(G_j) x SE_j^2), with var(G_j) = 2p(1-p) x INFO_j
#' (Prive et al. 2022, Equation 5; the beta^2 term is negligible and omitted). For other traits
#' the same quantity is the sample size scaled by 4 / var(y), so ratios between variants are
#' still meaningful. Uses the reported allele frequency (FREQ) when present, otherwise the
#' reference frequency (REF.FREQ).
#'
#' @param targ A data frame of GWAS summary statistics with `SE` and `FREQ` or `REF.FREQ`.
#'
#' @return A numeric vector (NA where it cannot be computed).
#' @export
#'
#' @examples
#' n_imp <- implied_neff(clean_sumstats_1)
implied_neff<-function(targ){
  freq_col <- if('FREQ' %in% names(targ)) 'FREQ' else if('REF.FREQ' %in% names(targ)) 'REF.FREQ' else NA
  if(is.na(freq_col) || !('SE' %in% names(targ))) return(rep(NA_real_, nrow(targ)))
  p <- as.numeric(targ[[freq_col]])
  info <- if('INFO' %in% names(targ)) pmin(as.numeric(targ$INFO), 1) else 1
  out <- 4 / (2 * p * (1 - p) * info * as.numeric(targ$SE)^2)
  out[!is.finite(out) | out <= 0] <- NA_real_
  return(out)
}

#' Check the sample size is consistent with the standard errors
#'
#' Compares the sample size (N) with the effective sample size implied by the standard errors,
#' allele frequencies and INFO scores (`implied_neff()`), following Prive et al. (2022). The
#' ratio is the 20th percentile, across common variants (MAF >= 0.05), of N / implied NEFF;
#' when N is the same for every variant this is N divided by the 80th percentile of implied
#' NEFF, the global effective sample size estimate of Prive et al. For a binary trait (log odds
#' ratios) the ratio is about 1 when N is the effective sample size. GWAS with a correct N
#' commonly give 0.7-1.5, e.g. meta-analyses (whose reported effective N can be below or
#' above the SE-implied value), related individuals, SAIGE, a single maximum N, or linear
#' mixed models (e.g. BOLT-LMM, slightly below 1). The check fails outside
#' `lower`-`upper` (e.g. about 0.5 for half the effective N, or the total N of a biobank GWAS
#' of a rare disease) and warns outside `warn_lower`-`warn_upper`. For other traits only the
#' implied phenotypic standard deviation is reported.
#'
#' @param targ A data frame of cleaned GWAS summary statistics with `N`, `SE` and `FREQ` or `REF.FREQ`.
#' @param binary TRUE for a binary trait, FALSE for continuous, NA if unknown.
#' @param lower,upper Bounds outside which the check fails (binary traits).
#' @param warn_lower,warn_upper Bounds outside which the check warns (binary traits).
#' @param se_from_n TRUE if SE was derived from N (Z-score input), which makes the check circular.
#' @param min_snps Minimum number of variants needed to perform the check.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return A list with `status` ('ok', 'warn', 'fail', 'reported' or 'not_assessable'),
#'   `n_snps_used`, `median_n`, `min_n`, `max_n`, `ratio`, `implied_neff` (80th percentile),
#'   `implied_sd_y` and `message`.
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' res <- check_n(clean_sumstats_1, binary = FALSE)
check_n<-function(targ, binary = NA, lower = 0.6, upper = 3, warn_lower = 0.7, warn_upper = 1.5,
                  se_from_n = FALSE, min_snps = 1000, log_file = NULL){
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }
  out <- list(status = 'not_assessable', n_snps_used = 0L,
              median_n = NA_real_, min_n = NA_real_, max_n = NA_real_,
              ratio = NA_real_, implied_neff = NA_real_, implied_sd_y = NA_real_,
              message = NA_character_)
  if('N' %in% names(targ)){
    out$median_n <- median(targ$N, na.rm = TRUE)
    out$min_n <- min(targ$N, na.rm = TRUE)
    out$max_n <- max(targ$N, na.rm = TRUE)
  }

  freq_col <- if('FREQ' %in% names(targ)) 'FREQ' else if('REF.FREQ' %in% names(targ)) 'REF.FREQ' else NA
  if(isTRUE(se_from_n)){
    out$message <- 'SE was derived from N (Z-score input), so N cannot be checked against SE.'
  } else if(is.na(freq_col) || !all(c('N','SE') %in% names(targ))){
    out$message <- 'N, SE or allele frequency is unavailable, so N cannot be checked against SE.'
  } else {
    p <- targ[[freq_col]]
    imp <- implied_neff(targ)
    keep <- is.finite(imp) & is.finite(targ$N) & targ$N > 0 & is.finite(p) & p >= 0.05 & p <= 0.95
    out$n_snps_used <- sum(keep)
    if(out$n_snps_used < min_snps){
      out$message <- paste0('Only ', out$n_snps_used, ' variants were suitable (fewer than ', min_snps, '), so N cannot be checked against SE.')
    } else {
      r <- targ$N[keep] / imp[keep]
      if(isTRUE(binary)){
        out$ratio <- unname(quantile(r, 0.2))
        out$implied_neff <- unname(quantile(imp[keep], 0.8))
        ratio_txt <- paste0('The sample size (median N = ', format(round(out$median_n), big.mark = ',', scientific = FALSE),
                            ') is ', signif(out$ratio, 2), ' times the effective sample size implied by the standard errors and allele frequencies (about ',
                            format(round(out$implied_neff), big.mark = ',', scientific = FALSE), '). ')
        hint <- if(out$ratio < 0.15){
          'The effect sizes look like they are on the linear (0/1) scale, e.g. from BOLT-LMM or another linear model of a binary trait, rather than log odds ratios.'
        } else if(out$ratio < 1){
          'N is too small. A ratio near 0.5 usually means half the effective sample size was supplied (e.g. a NEFFDIV2 or Neff_half column): if so, set that column\'s interpretation to NEFFDIV2.'
        } else {
          'N is too large. This usually means the total sample size (cases + controls) was supplied for a GWAS with unequal numbers of cases and controls: give the numbers of cases and controls or an effective sample size (NEFF) column, or set the N type to total and provide the proportion of cases.'
        }
        if(out$ratio < lower || out$ratio > upper){
          out$status <- 'fail'
          out$message <- paste0(ratio_txt, hint, ' If you are confident N is correct, skip the sample size check.')
        } else if(out$ratio < warn_lower || out$ratio > warn_upper){
          out$status <- 'warn'
          out$message <- paste0(ratio_txt, 'This is a warning only: ratios this far from 1 occur with a correct N, but N may be misspecified, and SNP-heritability estimates scale with 1/N. ',
                                if(out$ratio < 1) 'If N is the effective sample size, check it is not a fraction of it (e.g. half).'
                                else 'If N is the total number of cases and controls rather than the effective sample size, give the numbers of cases and controls or an effective sample size (NEFF) column.')
        } else {
          out$status <- 'ok'
          out$message <- paste0('N is consistent with the effective sample size implied by the SEs (ratio ', signif(out$ratio, 3), ').')
        }
      } else {
        out$status <- 'reported'
        out$implied_sd_y <- sqrt(4 * median(r))
        out$message <- paste0('Implied phenotypic SD given N and SE is ', signif(out$implied_sd_y, 3),
                              ' (close to 1 for a standardised continuous trait).')
      }
    }
  }
  log_add(log_file = log_file, message = paste0('Sample size check (', out$status, '): ', out$message))
  return(out)
}

#' Remove variants with a low sample size
#'
#' Removes variants whose reported sample size (N) is below `frac` times its `q` quantile,
#' following Prive et al. (2022): by default, less than 0.67 times the 90th percentile. This
#' removes variants analysed in only a subset of the cohorts of a meta-analysis. Nothing is
#' removed when N is the same for every variant. With `flag = TRUE`, variants are kept and a
#' logical `N_OK` column marks those with sufficient N instead, so that only the analyses that
#' need a consistent sample size across variants can exclude them.
#'
#' @param targ A data frame of GWAS summary statistics with `N`.
#' @param frac,q Variants with N < frac x quantile(N, q) are removed.
#' @param flag Add an `N_OK` column instead of removing variants.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return The filtered data frame (or, with `flag = TRUE`, the data frame with `N_OK`).
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' filtered_data <- filter_low_n(clean_sumstats_1)
filter_low_n<-function(targ, frac = 0.67, q = 0.9, flag = FALSE, log_file = NULL){
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }
  if(!('N' %in% names(targ)) || length(unique(targ$N[!is.na(targ$N)])) < 2){
    log_add(log_file = log_file, message = paste0('N is the same for every variant, so no variants were ', if(flag) 'flagged' else 'removed', ' for low sample size.'))
    if(flag) targ$N_OK <- TRUE
    return(targ)
  }
  thresh <- frac * unname(quantile(targ$N, q, na.rm = TRUE))
  ok <- !is.na(targ$N) & targ$N >= thresh
  if(flag){
    targ$N_OK <- ok
    log_add(log_file = log_file, message = paste0(sum(!ok), ' variants with N < ', frac, ' x its ', 100*q, 'th percentile (', signif(thresh, 4), ') were flagged with N_OK = FALSE rather than removed, so that analyses that need a consistent sample size across variants can exclude them.'))
    return(targ)
  }
  targ <- targ[ok,]
  log_add(log_file = log_file, message = paste0('After removal of variants with N < ', frac, ' x its ', 100*q, 'th percentile (', signif(thresh, 4), '), ', nrow(targ), ' variants remain.'))
  return(targ)
}

#' Replace N with the effective sample size implied by the standard errors
#'
#' For a binary trait (log odds ratios), sets N to each variant's implied effective sample size
#' (`implied_neff()`), bounded to 0.5-1.1 times a global estimate (the 80th percentile over
#' common variants), as in Prive et al. (2022).
#'
#' @param targ A data frame of cleaned GWAS summary statistics with `SE` and allele frequency.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return The data frame with `N` replaced.
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' updated <- use_implied_neff(clean_sumstats_1)
use_implied_neff<-function(targ, log_file = NULL){
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }
  imp <- implied_neff(targ)
  freq_col <- if('FREQ' %in% names(targ)) 'FREQ' else 'REF.FREQ'
  p <- targ[[freq_col]]
  common <- is.finite(imp) & is.finite(p) & p >= 0.05 & p <= 0.95
  if(!any(common)) stop('The effective sample size cannot be estimated from the standard errors.', call. = FALSE)
  global <- unname(quantile(imp[common], 0.8))
  imp[is.na(imp)] <- global
  targ$N <- pmin(pmax(imp, 0.5 * global), 1.1 * global)
  log_add(log_file = log_file, message = paste0('Sample size (N) replaced by the effective sample size implied by the standard errors (global estimate ',
                                                format(round(global), big.mark = ',', scientific = FALSE), '; per-variant values bounded to 0.5-1.1 times this).'))
  return(targ)
}

#' Remove Ambiguous SNPs from Data
#'
#' This function filters out SNPs with ambiguous IUPAC codes (R, Y, K, M) from the given data.
#'
#' @param dat A data frame containing SNP data with IUPAC codes or alleles (A1, A2).
#'
#' @return A data frame with ambiguous SNPs removed.
#' @export
#'
#' @examples
#' cleaned_data <- remove_ambig(clean_sumstats_1)
remove_ambig<-function(dat){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(dat)) {
    dat <- data.table::as.data.table(dat)
  }

  if(!('IUPAC' %in% names(dat))){
    if(!(all(c('A1','A2') %in% names(dat)))){
      stop('Either IUPAC, or A1 and A2 must be present')
    } else {
      iupac_codes <- snp_iupac(dat$A1, dat$A2)
      subset_condition <- iupac_codes %in% c('R', 'Y', 'K', 'M')
    }
  } else {
    subset_condition <- dat$IUPAC %in% c('R', 'Y', 'K', 'M')
  }

  return(dat[subset_condition, ])
}

#' Detect Strand Flips in SNP Data
#'
#' This function identifies SNPs in the target that are on the opposite strand compared to the reference.
#'
#' @param targ A vector of IUPAC codes for the target SNPs.
#' @param ref A vector of IUPAC codes for the reference SNPs.
#'
#' @return A logical vector indicating which SNPs are flipped.
#' @export
#'
#' @examples
#' flipped_snps <- detect_strand_flip(iupac_codes$target, iupac_codes$reference)
detect_strand_flip<-function(targ, ref){
  flipped<-(
      (!is.na(targ) & !is.na(ref)) &
      (
        (targ == 'R' & ref == 'Y') |
        (targ == 'Y' & ref == 'R') |
        (targ == 'K' & ref == 'M') |
        (targ == 'M' & ref == 'K')
      )
    )

  return(flipped)
}

#' Harmonize Target Data with Reference Data
#'
#' This function harmonizes target SNP data with reference SNP data by alleles, and either chromosome and base pair, or SNP ID. It accounts for strand flips between the reference and target.
#'
#' @param targ A data frame of target SNP data to be harmonized.
#' @param ref_rds The path to reference data files in RDS format.
#' @param population The reference population matching the GWAS sample. This option is used to determine ancestry-matched reference allele frequencies.
#' @param log_file An optional path to a log file where messages will be recorded.
#' @param chr An optional numeric vector indicating chromosomes to be processed.
#'
#' @return A harmonized data frame of target SNP data, with attribute 'strand_flip': a list of
#'   n_flipped and n_nonambig_matched (strand-flip counts among matched non-ambiguous variants) and
#'   flipped (a logical per returned row, TRUE where the alleles were complemented to match the
#'   reference), used by \code{resolve_ambig_strand}.
#' @export
#'
#' @import data.table
#'
#' @examples
#' # Get path and prefix to example ref_rds data
#' reference_data_path <- gsub( '22.rds','',
#'   system.file("extdata", "ref.chr22.rds", package = "GenoUtils"))
#' harmonised_data <- ref_harmonise(clean_sumstats_1, reference_data_path, 'EUR')
#' print(head(harmonised_data))
ref_harmonise<-function(targ, ref_rds, population, log_file = NULL, chr = 1:22){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  # Insert IUPAC in targ if not already present
  if(!any(names(targ) == 'IUPAC')){
    targ$IUPAC <- snp_iupac(targ$A1, targ$A2)
  }

  ref_tmp<-readRDS(file = paste0(ref_rds, max(chr), '.rds'))
  if(!(all(c('CHR','A1','A2','IUPAC') %in% names(ref_tmp)) & any(grepl('BP_GRCh', names(ref_tmp))))){
    stop('CHR, A1, A2, IUPAC and BP coordinates must be present in ref_rds files.\n')
  }

  if(!(any(grepl('REF.FRQ', names(ref_tmp))))){
    stop('There are no REF.FRQ.<POP> columns.\n')
  }

  ref_pops <- gsub('REF.FRQ.', '', names(ref_tmp)[grepl('REF.FRQ', names(ref_tmp))])
  if(!(population %in% ref_pops)){
    stop(paste0('Specified reference population must be one of the following: ', paste0(ref_pops, collapse=', '),'\n'))
  }
  rm(ref_tmp); gc()

  # Check whether CHR and BP information are present
  chr_bp_avail<-sum(c('CHR','BP') %in% names(targ)) == 2

  # Check whether RSIDs are available for majority of SNPs in GWAS
  rsid_avail<-(sum(grepl('rs', targ$SNP)) > 0.9*length(targ$SNP))

  # Remove REF.FREQ column from targ if present
  if(any(names(targ) == 'REF.FREQ')){
    targ$REF.FREQ<-NULL
  }

  targ_matched<-NULL
  flip_logical_all<-NULL
  target_build<-NA

  if(chr_bp_avail){
    log_add(log_file = log_file, message = 'Merging sumstats with reference using CHR, BP, A1, and A2')

    ###
    # Determine build
    ###

    ref_tmp<-readRDS(file = paste0(ref_rds, max(targ$CHR), '.rds'))
    target_build <- detect_build( ref = ref_tmp,
                                  targ = targ[targ$CHR == max(targ$CHR),],
                                  log_file = log_file)
    rm(ref_tmp); gc()

    if(!is.na(target_build)){
      # Pre-split target by chromosome so we can free memory as we go
      targ_by_chr<-split(targ, targ$CHR)
      rm(targ); gc()

      missing_chr<-integer(0)
      matched_list<-vector("list", length(chr))

      for(idx in seq_along(chr)){
        i<-chr[idx]

        # Extract and free this chromosome's target data
        targ_i<-targ_by_chr[[as.character(i)]]
        targ_by_chr[[as.character(i)]]<-NULL

        # Skip chromosomes absent from the target GWAS
        if(is.null(targ_i) || nrow(targ_i) == 0L){
          missing_chr<-c(missing_chr, i)
          next
        }

        # Read reference data
        ref_i<-readRDS(file = paste0(ref_rds,i,'.rds'))

        # Rename columns prior to merging with target
        names(ref_i)<-paste0('REF.',names(ref_i))
        names(ref_i)[names(ref_i) == paste0('REF.REF.FRQ.',population)]<-'REF.FREQ'
        ref_i$BP<-ref_i[[paste0('REF.BP_',target_build)]]
        ref_i<-ref_i[, c('REF.CHR','REF.SNP','BP','REF.BP_GRCh37','REF.A1','REF.A2','REF.IUPAC','REF.FREQ'), with=F]

        # Merge target and reference by BP
        ref_target<-merge(targ_i, ref_i, by='BP')
        rm(targ_i, ref_i)

        # Identify targ-ref strand flips, and flip target
        flip_logical<-detect_strand_flip(targ = ref_target$IUPAC, ref = ref_target$REF.IUPAC)
        flip_logical_all<-c(flip_logical_all, flip_logical)

        flipped<-ref_target[flip_logical,]
        flipped$A1<-snp_allele_comp(flipped$A1)
        flipped$A2<-snp_allele_comp(flipped$A2)
        flipped$IUPAC<-snp_iupac(flipped$A1, flipped$A2)

        # Identify SNPs that have matched IUPAC
        matched<-ref_target[ref_target$IUPAC == ref_target$REF.IUPAC,]
        matched$STRAND_FLIP<-rep(FALSE, nrow(matched))
        flipped$STRAND_FLIP<-rep(TRUE, nrow(flipped))
        matched<-rbind(matched, flipped)
        rm(ref_target, flipped)

        # Flip REF.FREQ if alleles are swapped
        matched$REF.FREQ[matched$A1 != matched$REF.A1]<-1-matched$REF.FREQ[matched$A1 != matched$REF.A1]

        # Retain reference SNP, REF.FREQ, and REF.BP_GRCh37 data
        # GD_ROWID is a caller-supplied per-row id (GenoDisc attrition reporting); carry
        # it through so removed variants can be traced back to their original input row.
        matched<-matched[, names(matched) %in% c('CHR','REF.BP_GRCh37','REF.SNP','A1','A2','BETA','SE','OR','Z','FREQ','REF.FREQ','N','INFO','P','IUPAC','GD_ROWID','STRAND_FLIP'), with=F]
        names(matched)[names(matched) == 'REF.SNP']<-'SNP'
        names(matched)[names(matched) == 'REF.BP_GRCh37']<-'BP'

        matched_list[[idx]]<-matched
      }

      rm(targ_by_chr)
      targ_matched<-data.table::rbindlist(matched_list)
      rm(matched_list)

      if(length(missing_chr) > 0){
        log_add(log_file = log_file, message = paste0('The following chromosomes were absent from the target GWAS and skipped: ', paste(missing_chr, collapse = ', '), '.'))
      }
    }

    if(is.na(target_build) & !(rsid_avail)){
      log_add(log_file = log_file, message = 'Error: Target build could not be determined and SNP IDs unavailable.')
      stop('Target build could not be determined and SNP IDs unavailable.\n')
    }
    if(is.na(target_build) & rsid_avail){
      log_add(log_file = log_file, message = 'Target build could not be determined from CHR and BP data.')
    }
  }

  if(is.na(target_build) & rsid_avail){
    log_add(log_file = log_file, message = 'Using SNP, A1 and A2 to merge with the reference.')

    matched_list<-vector("list", length(chr))

    for(idx in seq_along(chr)){
      i<-chr[idx]

      # Read reference data
      ref_i<-readRDS(file = paste0(ref_rds,i,'.rds'))

      # Rename columns prior to merging with target
      names(ref_i)<-paste0('REF.',names(ref_i))
      names(ref_i)[names(ref_i) == paste0('REF.REF.FRQ.',population)]<-'REF.FREQ'
      ref_i<-ref_i[, c('REF.CHR','REF.SNP','REF.BP_GRCh37','REF.A1','REF.A2','REF.IUPAC','REF.FREQ'), with=F]

      # Merge target and reference by SNP ID
      ref_target<-merge(targ, ref_i, by.x='SNP', by.y='REF.SNP')
      rm(ref_i)

      # Identify targ-ref strand flips, and flip target
      flip_logical<-detect_strand_flip(targ = ref_target$IUPAC, ref = ref_target$REF.IUPAC)
      flip_logical_all<-c(flip_logical_all, flip_logical)

      flipped<-ref_target[flip_logical,]
      flipped$A1<-snp_allele_comp(flipped$A1)
      flipped$A2<-snp_allele_comp(flipped$A2)
      flipped$IUPAC<-snp_iupac(flipped$A1, flipped$A2)

      # Identify SNPs that have matched IUPAC
      matched<-ref_target[ref_target$IUPAC == ref_target$REF.IUPAC,]
      matched$STRAND_FLIP<-rep(FALSE, nrow(matched))
      flipped$STRAND_FLIP<-rep(TRUE, nrow(flipped))
      matched<-rbind(matched, flipped)
      rm(ref_target, flipped)

      # Flip REF.FREQ if alleles are swapped
      matched$REF.FREQ[matched$A1 != matched$REF.A1]<-1-matched$REF.FREQ[matched$A1 != matched$REF.A1]

      # Retain reference CHR and BP_GRCh37 data
      # GD_ROWID is a caller-supplied per-row id (GenoDisc attrition reporting); carry it through.
      matched<-matched[, names(matched) %in% c('REF.CHR','REF.BP_GRCh37','SNP','A1','A2','BETA','SE','OR','Z','FREQ','REF.FREQ','N','INFO','P','IUPAC','GD_ROWID','STRAND_FLIP'), with=F]
      names(matched)[names(matched) == 'REF.CHR']<-'CHR'
      names(matched)[names(matched) == 'REF.BP_GRCh37']<-'BP'

      matched_list[[idx]]<-matched
    }

    targ_matched<-data.table::rbindlist(matched_list)

    empty_chr<-chr[vapply(matched_list, function(x) is.null(x) || nrow(x) == 0L, logical(1))]
    if(length(empty_chr) > 0){
      log_add(log_file = log_file, message = paste0('The following chromosomes contributed no variants matched to the reference: ', paste(empty_chr, collapse = ', '), '.'))
    }

    rm(matched_list)
  }

  log_add(log_file = log_file, message = paste0('After matching variants to the reference, ',nrow(targ_matched),' variants remain.'))

  # Report flipping and strand ambiguity
  if(sum(flip_logical_all) > 0){
    log_add(log_file = log_file, message = paste0(sum(flip_logical_all), ' non-ambiguous variants were flipped to match reference.'))
    if(sum(targ_matched$IUPAC %in% c('S','W')) > 0){
      log_add(log_file = log_file, message = paste0('WARNING: ambiguous variants are present, but non-ambiguous variants required some flipping, indicating GWAS and reference data are not consistently on the same strand.'))
    }
  } else {
    log_add(log_file = log_file, message = paste0('No variants were flipped, indicating GWAS and reference are consistently on the same strand.'))
  }

  # Strand-flip counts among matched non-ambiguous variants, and which rows were flipped
  # (aligned with the returned rows), for resolve_ambig_strand(). Attached as an attribute so
  # the returned columns are unchanged.
  strand_flip_row <- targ_matched$STRAND_FLIP
  targ_matched$STRAND_FLIP <- NULL
  attr(targ_matched, 'strand_flip') <- list(
    n_flipped = sum(flip_logical_all),
    n_nonambig_matched = sum(!(targ_matched$IUPAC %in% c('S','W'))),
    flipped = strand_flip_row)

  return(targ_matched)
}

#' Resolve the Strand of Strand-Ambiguous (A/T, C/G) Variants
#'
#' Strand-ambiguous variants match the reference whichever strand they are reported on, so
#' \code{ref_harmonise} keeps them as reported. This function uses the strand of the
#' non-ambiguous variants to decide whether that is safe. If at most \code{flip_max} of matched
#' non-ambiguous variants needed a strand flip, the GWAS is on the reference (forward) strand and
#' ambiguous variants are kept as reported. If at least \code{1 - flip_max} needed a flip, the GWAS
#' is on the reverse strand and ambiguous alleles are complemented. Otherwise the strand is
#' inconsistent: if a directional (unfolded) FREQ column is available, each ambiguous variant with
#' reported and reference MAF <= \code{maf_max} is oriented by whether its reported and reference
#' frequencies fall on the same side of 0.5; the rest cannot be resolved.
#'
#' Sites inverted between GRCh37 and GRCh38 (between-builds inverted sequence, BBIS; Sheng et al.
#' 2023, HGG Advances 4:100159) are handled separately when \code{bbis} and \code{flipped} are given.
#' Summary statistics converted between builds without complementing alleles at these sites have
#' them on the opposite strand to the rest of the genome. Ambiguous and non-ambiguous variants need
#' not agree there: GWAS Catalog harmonised files, for example, complement non-palindromic variants
#' found on the reverse strand of GRCh38 but leave palindromic ones as reported. So within each BBIS
#' segment the ambiguous variants' own reported frequencies decide: among those with reported and
#' reference MAF <= \code{maf_max}, if at least \code{bbis_vote} have reported and reference
#' frequencies on opposite sides of 0.5, all ambiguous BBIS variants in the segment are
#' complemented; if at most \code{1 - bbis_vote}, they are kept as reported. This needs at least
#' \code{bbis_min_n} such variants. Otherwise they are kept as reported if the segment's
#' non-ambiguous BBIS variants show no strand flip (at most \code{1 - bbis_vote} flipped, at least
#' \code{bbis_min_n} of them), and are otherwise oriented one by one by reported frequency where
#' possible and left unresolved where not. The genome-wide strand call uses only variants outside
#' BBIS sites.
#'
#' Call after \code{ref_harmonise} and before \code{discord_maf}, so that \code{discord_maf} compares
#' frequencies of the resolved alleles.
#'
#' @param targ A data.table returned by \code{ref_harmonise} (columns A1, A2, IUPAC, REF.FREQ, optionally FREQ; CHR and BP on GRCh37 when \code{bbis} is given).
#' @param n_flipped Number of matched non-ambiguous variants that required a strand flip (ignored when \code{bbis} is given).
#' @param n_nonambig_matched Number of matched non-ambiguous variants (ignored when \code{bbis} is given).
#' @param flip_max Maximum strand-flip fraction for the strand to be called consistent.
#' @param maf_max Maximum reported and reference MAF for frequency-based resolution.
#' @param fold_tol A FREQ column with at most this fraction of values > 0.5 is treated as folded (MAF).
#' @param log_file An optional path to a log file where messages will be recorded.
#' @param flipped Optional logical per row of \code{targ}, TRUE where \code{ref_harmonise} complemented the alleles (its 'strand_flip' attribute). Required with \code{bbis}.
#' @param bbis Optional data.frame of BBIS sites with columns CHR, BP (GRCh37) and SEG (segment identifier).
#' @param bbis_vote Minimum fraction of a segment's frequency-informative ambiguous BBIS variants on the opposite side of 0.5 to the reference for its ambiguous BBIS variants to be complemented (at most 1 - bbis_vote to keep them); also the non-ambiguous agreement needed to keep them as reported without frequency.
#' @param bbis_min_n Minimum number of voting variants in a segment (frequency-informative ambiguous, or non-ambiguous) for either vote.
#'
#' @return \code{targ} with a logical column AMBIG_STRAND_OK (TRUE for non-ambiguous variants, and for
#'   ambiguous variants whose strand was established) and attribute 'strand_check', a list summarising
#'   the call.
#' @export
#'
#' @import data.table
resolve_ambig_strand<-function(targ, n_flipped, n_nonambig_matched, flip_max = 0.01, maf_max = 0.4, fold_tol = 0.05, log_file = NULL,
                               flipped = NULL, bbis = NULL, bbis_vote = 0.9, bbis_min_n = 5){
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }
  if(!any(names(targ) == 'IUPAC')){
    targ$IUPAC <- snp_iupac(targ$A1, targ$A2)
  }

  ambig <- targ$IUPAC %in% c('S','W')

  # BBIS sites: segment of each row (NA outside BBIS sites).
  use_bbis <- !is.null(bbis)
  seg <- rep(NA_integer_, nrow(targ))
  if(use_bbis){
    if(is.null(flipped) || length(flipped) != nrow(targ)){
      stop('flipped must give, for each row of targ, whether ref_harmonise complemented its alleles.')
    }
    # Numeric CHR:BP keys (text keys for ~10M variants cost ~1 GB)
    pos_key <- function(chr, bp) as.numeric(as.character(chr)) * 1e10 + as.numeric(bp)
    seg <- bbis$SEG[match(pos_key(targ$CHR, targ$BP), pos_key(bbis$CHR, bbis$BP))]
    # Genome-wide call from variants outside BBIS sites only
    n_flipped <- sum(flipped & !ambig & is.na(seg))
    n_nonambig_matched <- sum(!ambig & is.na(seg))
  }
  in_bbis <- !is.na(seg)

  frac <- if(n_nonambig_matched > 0) n_flipped / n_nonambig_matched else NA_real_
  call <- if(is.na(frac)) 'inconsistent' else if(frac <= flip_max) 'forward' else if(frac >= 1 - flip_max) 'reverse' else 'inconsistent'

  ok <- rep(TRUE, nrow(targ))
  comp <- rep(FALSE, nrow(targ))

  # Directional reported frequency, for frequency-based resolution
  has_freq <- any(names(targ) == 'FREQ') && any(!is.na(targ$FREQ))
  folded <- has_freq && mean(targ$FREQ[!is.na(targ$FREQ)] > 0.5 + 1e-4) <= fold_tol
  freq_status <- if(!has_freq) 'no_freq' else if(folded) 'folded' else 'used'

  # Orient the selected ambiguous variants by reported vs reference frequency. Returns which to
  # complement and which remain unresolved.
  freq_resolve <- function(sel){
    if(freq_status != 'used'){
      return(list(comp = rep(FALSE, length(sel)), unresolved = sel, n_kept = 0L, n_flipped = 0L, n_maf_high = 0L, n_no_freq = sum(sel)))
    }
    f <- targ$FREQ
    r <- targ$REF.FREQ
    no_freq <- sel & (is.na(f) | is.na(r))
    low_maf <- !no_freq & pmin(f, 1 - f) <= maf_max & pmin(r, 1 - r) <= maf_max
    low_maf[is.na(low_maf)] <- FALSE
    eligible <- sel & !no_freq & low_maf
    opposite <- eligible & ((f > 0.5) != (r > 0.5))
    opposite[is.na(opposite)] <- FALSE
    list(comp = opposite, unresolved = sel & !eligible, n_kept = sum(eligible & !opposite), n_flipped = sum(opposite),
         n_maf_high = sum(sel & !no_freq & !low_maf), n_no_freq = sum(no_freq))
  }

  # Ambiguous variants outside BBIS sites: genome-wide call
  freq_resolution <- NA_character_
  n_kept <- n_flipped_freq <- n_maf_high <- n_no_freq <- 0L
  gw <- ambig & !in_bbis
  if(call == 'reverse'){
    comp[gw] <- TRUE
  }
  if(call == 'inconsistent'){
    freq_resolution <- freq_status
    fr <- freq_resolve(gw)
    comp[fr$comp] <- TRUE
    ok[fr$unresolved] <- FALSE
    n_kept <- fr$n_kept; n_flipped_freq <- fr$n_flipped; n_maf_high <- fr$n_maf_high; n_no_freq <- fr$n_no_freq
  }

  # Ambiguous variants at BBIS sites, per segment. Their own reported frequencies decide when
  # enough of them can be oriented by frequency: the non-ambiguous variants can be on a different
  # strand (e.g. GWAS Catalog harmonised files complement non-palindromic variants found on the
  # reverse strand of GRCh38 but leave palindromic ones as reported). Without that evidence, they
  # are kept as reported only if the non-ambiguous BBIS variants show no strand flip.
  bbis_sum <- NULL
  if(use_bbis){
    bb <- ambig & in_bbis
    nb <- !ambig & in_bbis
    bbis_idx <- which(in_bbis)
    bbis_key <- as.character(seg[bbis_idx])
    seg_stat <- function(x, sel){
      n <- tapply(rep(1L, sum(sel)), seg[sel], sum)
      m <- tapply(x[sel], seg[sel], mean)
      n_row <- rep(0, length(seg)); mean_row <- rep(NA_real_, length(seg))
      v <- as.numeric(n[bbis_key]); v[is.na(v)] <- 0
      n_row[bbis_idx] <- v; mean_row[bbis_idx] <- as.numeric(m[bbis_key])
      list(n = n, mean = m, n_row = n_row, mean_row = mean_row)
    }
    # Non-ambiguous vote: fraction strand-flipped
    nv <- seg_stat(flipped, nb)
    nonambig_forward <- (nv$n_row >= bbis_min_n & nv$mean_row <= 1 - bbis_vote) %in% TRUE
    # Frequency vote among ambiguous BBIS variants with reported and reference MAF <= maf_max:
    # fraction whose reported and reference frequencies fall on opposite sides of 0.5
    if(freq_status == 'used'){
      f <- targ$FREQ
      r <- targ$REF.FREQ
      elig <- (bb & !is.na(f) & !is.na(r) & pmin(f, 1 - f) <= maf_max & pmin(r, 1 - r) <= maf_max) %in% TRUE
      fv <- seg_stat((f > 0.5) != (r > 0.5), elig)
    } else {
      fv <- list(n = integer(0), mean = numeric(0), n_row = rep(0, nrow(targ)), mean_row = rep(NA_real_, nrow(targ)))
    }
    freq_voted <- bb & fv$n_row >= bbis_min_n
    seg_comp <- (freq_voted & fv$mean_row >= bbis_vote) %in% TRUE
    seg_keep_freq <- (freq_voted & fv$mean_row <= 1 - bbis_vote) %in% TRUE
    seg_keep_nonambig <- bb & !freq_voted & nonambig_forward
    undecided <- bb & !seg_comp & !seg_keep_freq & !seg_keep_nonambig
    comp[seg_comp] <- TRUE
    # Undecided: per-variant frequency rule; without directional frequency they stay unresolved
    fr <- freq_resolve(undecided)
    comp[fr$comp] <- TRUE
    ok[fr$unresolved] <- FALSE
    n_segs <- function(sel) length(unique(seg[sel]))
    nv_seg <- !is.na(nv$mean) & nv$n >= bbis_min_n
    bbis_sum <- list(
      n_bbis_nonambig = sum(nb),
      n_bbis_nonambig_flipped = sum(flipped[nb]),
      n_bbis_segments_nonambig_flipped = sum(nv_seg & nv$mean >= bbis_vote),
      n_bbis_segments_nonambig_forward = sum(nv_seg & nv$mean <= 1 - bbis_vote),
      n_bbis_ambig = sum(bb),
      n_bbis_segments_ambig = n_segs(bb),
      n_bbis_segments_complemented = n_segs(seg_comp),
      n_bbis_segments_kept = n_segs(seg_keep_freq | seg_keep_nonambig),
      n_bbis_ambig_complemented = sum(seg_comp),
      n_bbis_ambig_kept_freq = sum(seg_keep_freq),
      n_bbis_ambig_kept_nonambig = sum(seg_keep_nonambig),
      n_bbis_ambig_freq_kept = fr$n_kept,
      n_bbis_ambig_freq_complemented = fr$n_flipped,
      n_bbis_ambig_unresolved = sum(fr$unresolved))
  }

  # Complementing the alleles of an A/T or C/G variant swaps which allele matches the
  # reference A1, so REF.FREQ (aligned to A1) becomes 1 - REF.FREQ. BETA and FREQ describe the
  # same physical allele and are unchanged.
  if(any(comp)){
    targ$A1[comp] <- snp_allele_comp(targ$A1[comp])
    targ$A2[comp] <- snp_allele_comp(targ$A2[comp])
    targ$REF.FREQ[comp] <- 1 - targ$REF.FREQ[comp]
  }
  targ$AMBIG_STRAND_OK <- ok

  summary <- list(
    n_flipped = n_flipped,
    n_nonambig_matched = n_nonambig_matched,
    frac = frac,
    call = call,
    flip_max = flip_max,
    maf_max = maf_max,
    n_ambig = sum(ambig),
    n_ambig_strand_ok = sum(ambig & ok),
    n_ambig_complemented = sum(comp),
    freq_resolution = freq_resolution,
    n_freq_kept = n_kept,
    n_freq_flipped = n_flipped_freq,
    n_freq_maf_high = n_maf_high,
    n_freq_unavailable = n_no_freq)
  summary <- c(summary, bbis_sum)

  log_add(log_file = log_file, message = sprintf(
    'Strand check: %d of %d matched non-ambiguous variants%s required a strand flip (%s) -> %s.',
    n_flipped, n_nonambig_matched, ifelse(use_bbis, ' outside sites inverted between GRCh37 and GRCh38', ''),
    ifelse(is.na(frac), 'NA', sprintf('%.3f%%', 100 * frac)), call))
  n_gw <- sum(gw)
  if(call == 'forward'){
    log_add(log_file = log_file, message = paste0('GWAS is on the reference strand: ', n_gw, ' ambiguous variants retained as reported.'))
  } else if(call == 'reverse'){
    log_add(log_file = log_file, message = paste0('GWAS is on the reverse strand: alleles of ', n_gw, ' ambiguous variants were complemented.'))
  } else if(freq_resolution == 'used'){
    log_add(log_file = log_file, message = paste0(
      'WARNING: GWAS strand is inconsistent. Ambiguous variants were resolved using reported allele frequency: ',
      n_kept, ' kept as reported, ', n_flipped_freq, ' complemented, ', n_maf_high,
      ' unresolved (MAF > ', maf_max, '), ', n_no_freq, ' unresolved (frequency missing).'))
  } else {
    log_add(log_file = log_file, message = paste0(
      'WARNING: GWAS strand is inconsistent and ', ifelse(freq_resolution == 'folded', 'the reported frequency is folded (MAF)', 'no allele frequency is reported'),
      ', so the strand of ', n_gw, ' ambiguous variants could not be established.'))
  }
  if(use_bbis){
    log_add(log_file = log_file, message = paste0(
      'Sites inverted between GRCh37 and GRCh38 (BBIS): ', bbis_sum$n_bbis_nonambig_flipped, ' of ', bbis_sum$n_bbis_nonambig,
      ' non-ambiguous variants required a strand flip (', bbis_sum$n_bbis_segments_nonambig_flipped, ' segments flipped, ',
      bbis_sum$n_bbis_segments_nonambig_forward, ' on the reference strand). Of ', bbis_sum$n_bbis_ambig, ' ambiguous variants at these sites (',
      bbis_sum$n_bbis_segments_ambig, ' segments): ', bbis_sum$n_bbis_ambig_complemented, ' complemented and ', bbis_sum$n_bbis_ambig_kept_freq,
      ' kept as reported by the reported allele frequencies of their segment; ', bbis_sum$n_bbis_ambig_kept_nonambig,
      ' kept as reported because their segment has no strand flips and too few frequencies to vote; ',
      bbis_sum$n_bbis_ambig_freq_complemented, ' complemented and ', bbis_sum$n_bbis_ambig_freq_kept, ' kept using their own reported allele frequency; ',
      bbis_sum$n_bbis_ambig_unresolved, ' could not be resolved.'))
  }

  attr(targ, 'strand_check') <- summary
  return(targ)
}

#' Filter Variants Based on INFO Score Threshold
#'
#' This function removes variants from the target data that have an INFO score below the specified threshold.
#'
#' @param targ A data frame of SNP data with an INFO column.
#' @param thresh A numeric threshold for the INFO score.
#' @param log_file An optional path to a log file where messages will be recorded.
#'
#' @return A filtered data frame of SNP data.
#' @export
#'
#' @import data.table
#'
#' @examples
#' filtered_data <- filter_info(clean_sumstats_1, 0.8)
filter_info<-function(targ, thresh, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(sum(names(targ) == 'INFO') == 1){
    targ<-targ[targ$INFO >= thresh,]
    log_add(log_file = log_file, message = paste0('After removal of SNPs with INFO < ',thresh,', ',nrow(targ),' variants remain.'))
  } else {
    log_add(log_file = log_file, message = 'INFO column is not present.')
  }
  return(targ)
}

#' Filter Variants Based on Minor Allele Frequency (MAF) Threshold
#'
#' This function removes variants from the target dataset that have a minor allele frequency (MAF) below a specified threshold. It uses either the reported MAF (`FREQ` column) or the reference MAF (`REF.FREQ` column), depending on the `ref` argument.
#'
#' @param targ A data frame containing SNP data.
#' @param thresh A numeric threshold for MAF.
#' @param ref Logical, if TRUE, uses the `REF.FREQ` column for filtering, otherwise uses `FREQ`.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return A filtered data frame with variants meeting the MAF threshold.
#' @export
#'
#' @import data.table
#'
#' @examples
#' filtered_data <- filter_maf(targ = clean_sumstats_1, thresh = 0.05, ref = FALSE)
filter_maf<-function(targ, thresh, ref = F, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(ref == F){
    if(any(names(targ) == 'FREQ')){
      targ<-targ[targ$FREQ >= thresh & targ$FREQ <= (1-thresh),]
      log_add(log_file = log_file, message = paste0('After removal of SNPs with reported MAF < ',thresh,', ',nrow(targ),' variants remain.'))
    } else {
      log_add(log_file = log_file, message = 'FREQ  column is not present.')
    }
  } else {
    if(any(names(targ) == 'REF.FREQ')){
      targ<-targ[targ$REF.FREQ >= thresh & targ$REF.FREQ <= (1-thresh),]
      log_add(log_file = log_file, message = paste0('After removal of SNPs with reference MAF < ',thresh,', ',nrow(targ),' variants remain.'))
    } else {
      log_add(log_file = log_file, message = 'REF.FREQ  column is not present.')
    }
  }

  return(targ)
}

#' Remove Variants with Discrepancy in Reported and Reference Allele Frequencies
#'
#' This function filters out variants from the target dataset where the absolute difference between reported and reference allele frequencies exceeds a specified threshold. Optionally, it can generate a plot of these discrepancies.
#'
#' @param targ A data frame containing SNP data with both reported and reference allele frequencies.
#' @param thresh A numeric threshold for the absolute frequency difference.
#' @param log_file Optional; path to a log file where messages will be recorded.
#' @param plot_file Optional; path to save a plot file visualizing the frequency discrepancies.
#' @param max_drop_frac Optional; the discordance guard. When more than this fraction of variants
#'   are discordant with the reference, the reported frequency is classified (see Details) rather
#'   than silently dropping that many variants. Default 0.25.
#' @param fold_tol Optional; a reported frequency column is treated as a folded minor-allele
#'   frequency when at most this fraction of its values exceed 0.5. A genuine (even allele-flipped)
#'   effect-allele frequency has ~half its values above 0.5; a folded MAF has ~none. Default 0.05.
#' @param eps Optional; tolerance for the ">0.5" test. Default 1e-4.
#'
#' @details Compares the reported frequency against the A1-oriented, unfolded reference frequency
#'   (`REF.FREQ`) and acts on the pattern of discordance:
#'   \itemize{
#'     \item Discordance within the guard -> keep `FREQ` and drop only the individual discordant
#'       variants (the original per-variant QC; retains the effect-allele-assignment check).
#'     \item Discordance over the guard, but the values agree with the reference once both are
#'       folded, and the reported column is itself folded -> the column is minor-allele frequency.
#'       Direction is unusable (the effect-allele-assignment check is forfeit), but the magnitude
#'       check still holds: variants whose folded MAF disagrees with the reference are removed, the
#'       `FREQ` column is dropped, and processing continues using the reference frequency downstream.
#'     \item Discordance over the guard, agreeing when folded, but the reported column is NOT folded
#'       (~half its values exceed 0.5) -> the frequencies are the complement of the reference, i.e.
#'       the effect allele (A1/A2) appears flipped -> error.
#'     \item Discordance over the guard that persists after folding -> a mismatched reference panel
#'       or population, or a strand/build mismatch -> error.
#'   }
#'
#' @return The target with directionally-discordant variants removed and `FREQ` kept (concordant
#'   case), or with folded-discordant variants removed and `FREQ` dropped (folded-MAF case), or an
#'   error is raised (flip / reference-mismatch cases).
#' @export
#'
#' @import data.table
#' @import grDevices
#' @import graphics

#' @examples
#' filtered_data <- discord_maf( targ = clean_sumstats_1,
#'                               thresh = 0.01,
#'                               plot_file = paste0(tempdir(),"/plot.png"),
#'                               max_drop_frac = 0.9)
discord_maf<-function(targ, thresh, log_file = NULL, plot_file = NA, max_drop_frac = 0.25, fold_tol = 0.05, eps = 1e-4){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(!(any(names(targ) %in% 'REF.FREQ'))) {
    stop('REF.FREQ column must be present in targ')
  }

  if(sum(names(targ) == 'FREQ') != 1){
    log_add(log_file = log_file, message = 'Reported MAF column is not present, so discordance with reference cannot be determined.')
    return(targ)
  }

  # Per-variant discordance, directional (unfolded) and magnitude-only (folded).
  diff_unfolded <- abs(targ$FREQ - targ$REF.FREQ)
  maf_targ <- pmin(targ$FREQ, 1 - targ$FREQ)
  maf_ref  <- pmin(targ$REF.FREQ, 1 - targ$REF.FREQ)
  diff_folded <- abs(maf_targ - maf_ref)

  # Diagnostic plot of the directionally-discordant variants (unchanged behaviour).
  if(!is.na(plot_file)){
    png(plot_file, units='px', res=300, width=1200, height=1200)
    plot(targ$REF.FREQ[which(diff_unfolded > thresh)], targ$FREQ[which(diff_unfolded > thresh)], xlim=c(0,1), ylim=c(0,1), xlab='Reference Allele Frequency', ylab='Sumstat Allele Frequency')
    abline(coef = c(0,1))
    dev.off()
  }

  ok <- !is.na(targ$FREQ) & !is.na(targ$REF.FREQ)
  n_eval <- sum(ok)
  if(n_eval == 0){
    log_add(log_file = log_file, message = 'No variants have both reported and reference frequencies, so discordance with reference cannot be determined.')
    return(targ)
  }

  d_unfolded   <- mean(diff_unfolded[ok] >= thresh)
  d_folded     <- mean(diff_folded[ok]   >= thresh)
  frac_gt_half <- mean(targ$FREQ[ok] > 0.5 + eps)
  folded_col   <- frac_gt_half <= fold_tol
  pct_a1_major <- mean(targ$REF.FREQ[ok] > 0.5)

  log_add(log_file = log_file, message = sprintf(
    'FREQ-vs-reference QC: unfolded discordance %.1f%%, folded discordance %.1f%%, reported column folded = %s (%.2f%% of values > 0.5), effect allele (A1) is the major allele for %.1f%% of variants.',
    100*d_unfolded, 100*d_folded, folded_col, 100*frac_gt_half, 100*pct_a1_major))

  # 1) Concordant directional frequency -> original per-variant QC, keep FREQ.
  if(d_unfolded <= max_drop_frac){
    targ$diff <- diff_unfolded
    targ <- targ[is.na(targ$diff) | targ$diff < thresh, ]
    targ$diff <- NULL
    log_add(log_file = log_file, message = paste0('After removal of SNPs with absolute MAF difference of >= ', thresh, ', ', nrow(targ), ' variants remain.'))
    return(targ)
  }

  # 2) Folded minor-allele frequency (agrees once folded, column itself folded).
  #    Direction is unusable, so the allele-assignment check is forfeit, but the
  #    magnitude check still holds: drop variants whose folded MAF disagrees with
  #    the reference, then drop the FREQ column and proceed (downstream uses REF.FREQ).
  if(d_folded <= max_drop_frac && folded_col){
    msg <- paste0(
      'Reported frequency appears to be minor-allele frequency (folded: ', sprintf('%.2f%%', 100*frac_gt_half),
      ' of values > 0.5; the effect allele is the major allele for ', sprintf('%.1f%%', 100*pct_a1_major),
      ' of variants per the reference). It cannot be used to verify effect-allele assignment, so it was ',
      'dropped and the reference-panel frequency is used instead - the same as if no frequency were supplied.')
    log_add(log_file = log_file, message = paste0('WARNING: ', msg))
    targ$diff <- diff_folded
    targ <- targ[is.na(targ$diff) | targ$diff < thresh, ]
    targ$diff <- NULL
    log_add(log_file = log_file, message = paste0('After removal of SNPs with absolute folded-MAF difference of >= ', thresh, ', ', nrow(targ), ' variants remain.'))
    targ$FREQ <- NULL
    return(targ)
  }

  # 3) Directional but complementary to the reference -> alleles flipped -> error.
  if(d_folded <= max_drop_frac && !folded_col){
    msg <- paste0(
      'Reported allele frequencies are the complement of the reference for ', sprintf('%.1f%%', 100*d_unfolded),
      ' of variants but agree once folded, indicating the effect allele (A1/A2) is flipped relative to the ',
      'reference. Check the A1/A2 (effect-allele) assignment. Inspect ',
      ifelse(is.na(plot_file), '<MAF plot disabled>', plot_file), ' and the column-interpretation table in the cleaner log.')
    log_add(log_file = log_file, message = paste0('ERROR: ', msg))
    stop(msg, call. = FALSE)
  }

  # 4) Discordance that persists after folding -> reference panel / population / strand / build mismatch -> error.
  msg <- paste0(
    'Reported allele frequencies disagree with the reference for ', sprintf('%.1f%%', 100*d_unfolded),
    ' of variants, and the disagreement persists after folding (', sprintf('%.1f%%', 100*d_folded),
    '). This indicates a mismatched reference panel or population, or a strand/build mismatch. Inspect ',
    ifelse(is.na(plot_file), '<MAF plot disabled>', plot_file), ' and the column-interpretation table in the cleaner log.')
  log_add(log_file = log_file, message = paste0('ERROR: ', msg))
  stop(msg, call. = FALSE)
}

#' Filter Variants Based on Sample Size Deviation
#'
#' This function removes variants from the target dataset where the sample size (`N`) is more than a specified number of standard deviations away from the median sample size.
#'
#' @param targ A data frame containing SNP data with a sample size column (`N`).
#' @param n_sd The number of standard deviations from the median to use as the threshold.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return A filtered data frame with variants within the specified sample size range.
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' filtered_data <- filter_n(targ = clean_sumstats_1, n_sd = 3)
filter_n <- function(targ, n_sd = 3, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(length(unique(targ$N)) > 1){
    thresh <- n_sd*sd(targ$N)
    targ <- targ[targ$N < median(targ$N) + thresh & targ$N > median(targ$N) - thresh,]

    log_add(log_file = log_file, message = paste0('After removal of SNPs with N > ',median(targ$N)+thresh,' or < ',median(targ$N)-thresh,', ',nrow(targ),' variants remain.'))
  } else {
    log_add(log_file = log_file, message = 'N column is not present or invariant.')
  }
  return(targ)
}

#' Convert Odds Ratios or Z-scores to Beta Coefficients
#'
#' This function calculates Beta coefficients for SNP data, using either available odds ratios (OR) or Z-scores and allele frequencies, if Beta coefficients are not already present.
#'
#' @param targ A data frame containing SNP data with OR or Z-scores.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return The input data frame with added `BETA` column.
#' @export
#'
#' @import data.table
#'
#' @examples
#' updated_data <- insert_beta(targ = clean_sumstats_1)
insert_beta <- function(targ, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  # If OR is present but BETA is not, convert OR to logOR and name it BETA
  if('OR' %in% names(targ) & !('BETA' %in% names(targ))){
    targ$BETA<-log(targ$OR)
    log_add(log_file = log_file, message = 'BETA column inserted based on log(OR).')
  }

  # If Z is present but BETA is not, calculate it based on sample size, allele frequency and Z score
  if('Z' %in% names(targ) & !('BETA' %in% names(targ))){
    if('FREQ' %in% names(targ)){
      frq_tmp<-targ$FREQ
      log_add(log_file = log_file, message = 'BETA and SE column inserted based on Z, FREQ, and N.')
    } else {
      frq_tmp<-targ$REF.FREQ
      log_add(log_file = log_file, message = 'BETA and SE column inserted based on Z, REF.FREQ, and N')
    }

    targ$SE <- 1/sqrt((2*frq_tmp)*(1-(frq_tmp))*(targ$N + (targ$Z^2)))
    targ$BETA <- targ$Z * targ$SE
  }
  return(targ)
}

#' Compute Standard Error from Beta and P-value
#'
#' This function calculates the standard error (SE) for each SNP's Beta coefficient, based on its P-value, if SE is not already present.
#'
#' @param targ A data frame containing SNP data with Beta coefficients and P-values.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return The input data frame with added `SE` column.
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' updated_data <- insert_se(targ = clean_sumstats_1)
insert_se <- function(targ, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(sum(names(targ) == 'SE') == 0){
    if(any(!(c('BETA','P') %in% names(targ)))){
      stop('BETA and P columns must be present to compute SE.\n')
    }

    z_tmp<-abs(qnorm(targ$P/2))
    targ$SE<-abs(targ$BETA/z_tmp)

    log_add(log_file = log_file, message = 'SE column inserted based on BETA and P.')
  }
  return(targ)
}

#' Adjust P-values to Avoid Genomic Control Artifacts
#'
#' This function checks for and adjusts P-values that may have been affected by genomic control. It recalculates P-values using available standard errors and Beta coefficients.
#'
#' @param targ A data frame containing SNP data with Beta coefficients, standard errors, and P-values.
#' @param log_file Optional; path to a log file where messages will be recorded.
#'
#' @return The input data frame with adjusted P-values.
#' @export
#'
#' @import data.table
#' @import stats
#'
#' @examples
#' # Read in example clean sumstats
#' adjusted_data <- avoid_gc(targ = clean_sumstats_1)
avoid_gc<-function(targ, log_file = NULL){
  # Convert data.frame to data.table if necessary
  if (is.data.frame(targ)) {
    targ <- data.table::as.data.table(targ)
  }

  if(sum(names(targ) == 'SE') == 1){
    targ$Z<-targ$BETA/targ$SE

    if (median(abs(targ$Z), na.rm = TRUE) > 50) {
      log_add(log_file = log_file, message = "Implausibly large Z-scores detected. Check the BETA/OR and SE columns.")
      stop("ERROR: Implausibly large Z-scores detected. Check the BETA/OR and SE columns.")
    }

    targ$P_check<-2*pnorm(-abs(targ$Z))
    targ$Z<-NULL

    if(abs(mean(targ$P[!is.na(targ$P_check)]) - mean(targ$P_check[!is.na(targ$P_check)])) > 0.01){
      targ$P<-targ$P_check
      targ$P_check<-NULL
      log_add(log_file = log_file, message = 'Genomic control detected. P-value recomputed using BETA and SE.')
    } else {
      log_add(log_file = log_file, message = 'Genomic control was not detected.')
      targ$P_check<-NULL
    }
  } else {
    log_add(log_file = log_file, message = 'SE column is not present, genomic control cannot be detected.')
  }
  return(targ)
}
