#'#***************************************************************************
#'@author : Amael DUPAIX
#'@update : 2026-12-22
#'#***************************************************************************
#'@description: corrections applied to the user answers coded on sysrev for
#'  the PAMS systematic map. Each correction is an independent sub-function,
#'  switched on/off by the corresponding parameter of pams_data_correction().
#'  Corrections are identified by project / article / user / case study ids
#'  (never by line numbers). The value coded at flagging time is kept in the
#'  old_* columns for documentation only: corrections are applied whatever the
#'  current coded value. A warning is raised and the correction is skipped if
#'  the case study is not found.
#'  Flagging functions are in scripts/flagging_coding_errors.R
#'#***************************************************************************


#' Apply the corrections to the PAMS user answers
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @param land_sea_harmonization logical, apply correction 1 (harmonize
#'   ecosystem_main and the land/sea study_site_location codes)
#' @param remove_upload_duplicates logical, apply correction 2 (remove the
#'   articles uploaded twice in the sysrev projects)
#' @param match_unmatched_articles logical, apply correction 3 (manually match
#'   the sysrev articles not matched, or matched to several items, in the
#'   Zotero export)
#' @param case_study_linkage logical, apply correction 4 (correct the links
#'   between participant entries and case studies)
#' @param public_authorities_managers logical, apply correction 5 (add the
#'   variable public_authorities_and_managers, specifying "Public
#'   authorities, decision makers and managers" of participant_type)
#' @param zotero_data Zotero export formatted with
#'   SLRtools::zotero_format_data() (data/articles_data.rds), required by
#'   match_unmatched_articles to fill the Zotero metadata
#' @param data_dir directory containing the proj_* sysrev export folders,
#'   required by case_study_linkage to rebuild the participants dropped by
#'   SLRtools
#' @return the corrected data frame
pams_data_correction <- function(user_answers,
                                 land_sea_harmonization = TRUE,
                                 remove_upload_duplicates = TRUE,
                                 match_unmatched_articles = TRUE,
                                 case_study_linkage = TRUE,
                                 public_authorities_managers = TRUE,
                                 zotero_data = NULL,
                                 data_dir = NULL) {

  if (land_sea_harmonization) {
    user_answers <- fix_land_sea_harmonization(user_answers)
  }

  if (remove_upload_duplicates) {
    user_answers <- fix_upload_duplicates(user_answers)
  }

  if (match_unmatched_articles) {
    if (is.null(zotero_data)) {
      stop('match_unmatched_articles = TRUE requires zotero_data',
           call. = FALSE)
    }
    user_answers <- fix_unmatched_articles(user_answers, zotero_data)
  }

  if (case_study_linkage) {
    if (is.null(data_dir)) {
      stop('case_study_linkage = TRUE requires data_dir', call. = FALSE)
    }
    user_answers <- fix_case_study_linkage(user_answers, data_dir)
  }

  if (public_authorities_managers) {
    user_answers <- fix_public_authorities_managers(user_answers)
  }

  user_answers
}


# Helpers ------------------------------------------------------------------

#' Compare a coded value to the expected (flagged) value, NA-safe
same_value <- function(x, expected) {
  (is.na(x) & is.na(expected)) | (!is.na(x) & !is.na(expected) & x == expected)
}

#' Apply case-study level value corrections
#'
#' @param corrections data frame with columns project_id, article_id, user_id,
#'   case_study_index, and for each corrected variable `var` a pair of
#'   columns old_`var` (value currently coded) and new_`var` (corrected value).
#'   new_`var` = NA leaves the variable unchanged.
#' @param correction_name name used in the warnings
apply_case_study_corrections <- function(user_answers, corrections,
                                         correction_name) {
  vars <- sub('^new_', '', grep('^new_', names(corrections), value = TRUE))

  for (i in seq_len(nrow(corrections))) {
    corr <- corrections[i, ]
    id <- paste(corr$project_id, corr$article_id, corr$user_id,
                'case', corr$case_study_index)
    rows <- which(user_answers$project_id == corr$project_id &
                    user_answers$article_id == corr$article_id &
                    user_answers$user_id == corr$user_id &
                    user_answers$case_study_index %in% corr$case_study_index)

    if (length(rows) == 0) {
      warning(correction_name, ': case study not found, skipped (', id, ')',
              call. = FALSE)
      next #skip to the next correction if the case study is not found
    }

    for (v in vars) {
      new <- corr[[paste0('new_', v)]]
      if (is.na(new)) next # skip if no new value is provided
      old <- corr[[paste0('old_', v)]]
      user_answers[[v]][rows] <- new
    }
  }

  user_answers
}

#' Read the raw "Case study" and "Participant type" group answers
#'
#' Reads the sysrev export (data_dir/proj_*/ parquet files) and returns the
#' case study and participant entries, in long format, of the article / coder
#' pairs kept in user_answers (after conflict resolution). For each pair the
#' latest answer is used. The participant entries keep their raw
#' case_study_id (1-indexed link to case_study_index + 1), which is dropped by
#' SLRtools::sysrev_format_data().
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @param data_dir directory containing the proj_* sysrev export folders
#' @return list with `case_studies` (project_id, article_id, user_id,
#'   case_study_index) and `participants` (project_id, article_id, user_id,
#'   participant_index, case_study_id and the participant variables)
read_raw_group_answers <- function(user_answers, data_dir) {

  kept <- dplyr::distinct(user_answers, project_id, article_id, user_id)

  read_project <- function(project_id) {
    l <- SLRtools:::sysrev_read_parquet(project_id, data_dir)
    if (is.null(l$user_answers)) return(NULL)
    lab <- l$label
    groups <- l$user_answers |>
      dplyr::inner_join(dplyr::select(lab, label_id, short_label),
                        by = 'label_id') |>
      dplyr::filter(short_label %in% c('Case study', 'Participant type')) |>
      dplyr::mutate(project_id = project_id) |>
      dplyr::semi_join(kept, by = c('project_id', 'article_id', 'user_id')) |>
      dplyr::group_by(article_id, user_id, short_label) |>
      dplyr::slice_max(created_at, n = 1, with_ties = FALSE) |>
      dplyr::ungroup()
    # label ids -> short labels inside the json (longest ids first)
    lab <- lab[order(-nchar(lab$label_id)), ]
    for (i in seq_len(nrow(lab))) {
      groups$answer <- gsub(lab$label_id[i], lab$short_label[i],
                            groups$answer, fixed = TRUE)
    }
    groups |>
      dplyr::mutate(parsed = purrr::map(answer, SLRtools::parse_group_json)) |>
      dplyr::select(project_id, article_id, user_id, short_label, parsed)
  }

  groups <- dplyr::bind_rows(lapply(unique(kept$project_id), read_project))

  case_studies <- groups |>
    dplyr::filter(short_label == 'Case study') |>
    dplyr::select(-short_label) |>
    tidyr::unnest(parsed) |>
    dplyr::transmute(project_id, article_id, user_id,
                     case_study_index = as.integer(group_index))

  participants <- groups |>
    dplyr::filter(short_label == 'Participant type') |>
    dplyr::select(-short_label) |>
    tidyr::unnest(parsed) |>
    dplyr::rename(participant_index = group_index) |>
    dplyr::mutate(participant_index = as.integer(participant_index))

  list(case_studies = case_studies, participants = participants)
}

# 1. Land/sea harmonization ------------------------------------------------

#' Harmonize ecosystem_main and study_site_location (land codes < 200, marine
#' codes >= 200) and fix location code typos.
#' Flagged with flag_land_sea_mismatch() (scripts/flagging_coding_errors.R)
#' and validated case by case (2026-11-24, 2026-11-25, 2026-12-21).
fix_land_sea_harmonization <- function(user_answers) {

  name <- 'land_sea_harmonization'

  land <- 'Land (coastal)'
  land_coastal <- 'Land (coastal); Coastal ocean'

  corrections <- tibble::tribble(
    ~project_id,   ~article_id,     ~user_id,      ~case_study_index,
    ~old_ecosystem_main,        ~new_ecosystem_main,
    ~old_study_site_location,   ~new_study_site_location,
    # A. land codes coded for an ocean-only ecosystem
    'proj_316741', 'art_106591147', 'user_208324', 0,
    'Coastal ocean',             NA,             '002',     '201;202',
    'proj_316775', 'art_108147586', 'user_197698', 0,
    'Coastal ocean',             land_coastal,   '80',      '81;280',
    'proj_316778', 'art_108147615', 'user_35899',  0,
    'Coastal ocean; Open-ocean', NA,             '007',     '204',
    'proj_316782', 'art_106604109', 'user_7648',   0,
    'Coastal ocean',             NA,             '010',     '204',
    'proj_316782', 'art_108147665', 'user_203407', 0,
    'Coastal ocean',             land_coastal,   '90;290',  NA,
    'proj_316787', 'art_106604261', 'user_222217', 0,
    'Coastal ocean',             NA,             '002;003;201', '201;202',
    'proj_316787', 'art_106604263', 'user_222217', 0,
    'Open-ocean',                NA,
    '001;002;003;004;005;007;201;202;203;204',   '200',
    'proj_316787', 'art_106604267', 'user_222217', 0,
    'Coastal ocean',             NA,             '070;80;130', '270;280;330',
    'proj_316789', 'art_106604312', 'user_209743', 0,
    'Coastal ocean',             NA,             '003;004', '201;202',
    'proj_316790', 'art_106604341', 'user_204463', 0,
    'Coastal ocean',             NA,             '003',     '201;202',
    'proj_316790', 'art_106604344', 'user_204463', 0,
    'Coastal ocean',             land_coastal,   '73',      '73;270',
    'proj_316790', 'art_106604350', 'user_204463', 0,
    'Coastal ocean',             NA,             '81',      '81;280',
    'proj_316790', 'art_106604356', 'user_204463', 0,
    'Coastal ocean',             NA,             '84',      '280',
    'proj_316790', 'art_108147733', 'user_204463', 0,
    'Coastal ocean; Open-ocean', NA,             '000',     '200',
    'proj_316790', 'art_108147738', 'user_204463', 0,
    'Coastal ocean',             NA,             '030;050', '230;250',
    'proj_316792', 'art_106604392', 'user_209611', 0,
    'Coastal ocean',             land,           '203;005', '005',
    'proj_316793', 'art_106604416', 'user_209644', 0,
    'Coastal ocean',             NA,             '81;280',  '280',
    'proj_316793', 'art_106604416', 'user_209644', 1,
    'Coastal ocean',             NA,             '81;280',  '280',
    # (validated 2026-11-25)
    'proj_316776', 'art_106591238', 'user_196345', 0,
    'Coastal ocean',             land_coastal,   '005;203', NA,
    'proj_316786', 'art_106604229', 'user_2706',   0,
    'Open-ocean',                NA,             '003',     '003;350',
    # (validated 2026-12-21) missing location of an "Unclear" ecosystem
    'proj_316543', 'art_106591130', 'user_133645', 0,
    'Unclear',                   NA,             '',        '340',
    # B. marine codes coded for a land-only ecosystem
    'proj_316543', 'art_106591113', 'user_133645', 0,
    land,                        NA,             '280;81',  '81',
    'proj_316775', 'art_106591218', 'user_197698', 0,
    land,                        'Coastal ocean', '003;201', '201',
    'proj_316780', 'art_106603027', 'user_12431',  0,
    land,                        NA,             '350',     '160',
    'proj_316780', 'art_106603033', 'user_12431',  0,
    land,                        NA,             '204',     '006;010',
    'proj_316786', 'art_106604239', 'user_2706',   5,
    land,                        land_coastal,   '202;004;005', '202;203;005',
    'proj_316792', 'art_106604383', 'user_209611', 0,
    land,                        land_coastal,   '005;202;203', '202;203;005',
    'proj_316793', 'art_108147766', 'user_209644', 0,
    land,                        NA,             '006;204', '006',
    # C. mixed ecosystem with only land or only marine codes
    # (art_106591247 / user_209182 removed 2026-12-21: article recoded as
    # excluded by user_196345)
    'proj_316782', 'art_106604119', 'user_203407', 0,
    NA,                          NA,             '216',     '216;160',
    'proj_316782', 'art_106604133', 'user_7648',   0,
    NA,                          NA,             '204',     '204;007',
    'proj_316783', 'art_106604144', 'user_7648',   0,
    NA,                          NA,             '201;202;203;204', '200;150',
    'proj_316785', 'art_106604216', 'user_206938', 0,
    'Coastal ocean; Land (coastal)', 'Coastal ocean', NA,   NA,
    'proj_316790', 'art_106604329', 'user_204463', 0,
    NA,                          NA,             '204',     '216',
    # (validated 2026-12-21)
    'proj_316785', 'art_106604211', 'user_206938', 0,
    'Land (coastal); Coastal ocean; Open-ocean', NA, '230', '30;230',
    'proj_316785', 'art_106604212', 'user_206938', 0,
    'Land (coastal); Coastal ocean', 'Coastal ocean', '204', NA,
    'proj_316785', 'art_108147686', 'user_206938', 0,
    'Land (coastal); Coastal ocean', 'Coastal ocean', '204', NA,
    # D. typos in the location codes
    'proj_316790', 'art_106604343', 'user_204463', 0,
    NA,                          NA,             '202;2023', '202;203'
  )

  apply_case_study_corrections(user_answers, corrections, name)
}

# 2. Remove duplicates coming from upload errors ---------------------------

#' Remove the articles uploaded twice in the sysrev projects. All the rows of
#' the duplicated article are removed (whatever the coder), only if the kept
#' (coded) version is present in the data; otherwise a warning is raised and
#' the duplicate is kept, so that the article is never lost.
#' Flagged with flag_duplicate_articles() (scripts/flagging_coding_errors.R)
#' and validated on 2026-12-21. The total number of coded articles (included +
#' excluded) should be 804 once the coding is finished.
fix_upload_duplicates <- function(user_answers) {

  name <- 'remove_upload_duplicates'

  duplicates <- tibble::tribble(
    ~project_id,   ~article_id,     ~kept_project_id, ~kept_article_id,
    'proj_317500', 'art_106605455', 'proj_316775',    'art_106591201',
    'proj_317500', 'art_106605423', 'proj_317500',    'art_108147771',
    'proj_317500', 'art_106605424', 'proj_317500',    'art_108147772',
    'proj_317500', 'art_106605436', 'proj_317500',    'art_108147774',
    'proj_317500', 'art_106605427', 'proj_317500',    'art_108147773',
    'proj_317500', 'art_106605438', 'proj_316777',    'art_108147600'
  )

  for (i in seq_len(nrow(duplicates))) {
    dup <- duplicates[i, ]
    is_dup <- user_answers$project_id == dup$project_id &
      user_answers$article_id == dup$article_id
    kept_present <- any(user_answers$project_id == dup$kept_project_id &
                          user_answers$article_id == dup$kept_article_id)

    if (!any(is_dup)) next # duplicate already absent (e.g. deleted on sysrev)
    if (!kept_present) {
      warning(name, ': kept version ', dup$kept_project_id, ' ',
              dup$kept_article_id, ' not found, duplicate ', dup$project_id,
              ' ', dup$article_id, ' not removed', call. = FALSE)
      next
    }
    user_answers <- user_answers[!is_dup, ]
  }

  user_answers
}

# 3. Manually match unmatched articles -------------------------------------

#' Match to their Zotero item the sysrev articles that the automatic title
#' matching (SLRtools::sysrev_format_data) leaves unmatched, or matches to
#' several Zotero items (rows duplicated, one per key).
#' For each validated article / zotero_key pair:
#'  - if rows of the article already carry the validated key, the rows of the
#'    article carrying another key are removed (multiple matches);
#'  - otherwise zotero_key and the Zotero metadata columns of all the rows of
#'    the article are set from zotero_data.
#' A warning is raised and the pair skipped if the article or the key is not
#' found.
#' Flagged with flag_unmatched_articles() (scripts/flagging_coding_errors.R),
#' against the Zotero export of 2026-12-22 (261013-Coding_database.csv), and
#' validated on 2026-12-22.
#'
#' @param zotero_data Zotero export formatted with
#'   SLRtools::zotero_format_data()
fix_unmatched_articles <- function(user_answers, zotero_data) {

  name <- 'match_unmatched_articles'

  matches <- tibble::tribble(
    ~project_id,   ~article_id,     ~zotero_key,
    # titles differing slightly from the Zotero title
    'proj_316774', 'art_108147579', '5SVT4ZSA', # <i> tags, matched on DOI
    'proj_316793', 'art_106604411', '6L6PCSTV', # bilingual title, DOI
    'proj_316776', 'art_106591249', 'VFN9XJKJ', # bilingual title, DOI
    'proj_316775', 'art_106591227', 'WETB4CQF', # <i> tags
    'proj_316793', 'art_106604420', '7ENSUBYL', # "&" instead of "and"
    # same title for the journal article and its preprint in Zotero
    'proj_316783', 'art_106604140', '82JAQTUC', # journal article (2025)
    'proj_317500', 'art_108147779', 'T5W3L9RE'  # preprint (2024)
  )

  meta_cols <- intersect(names(zotero_data), names(user_answers))

  for (i in seq_len(nrow(matches))) {
    m <- matches[i, ]
    id <- paste(m$project_id, m$article_id, '->', m$zotero_key)
    is_art <- user_answers$project_id == m$project_id &
      user_answers$article_id == m$article_id

    if (!any(is_art)) {
      warning(name, ': article not found, skipped (', id, ')', call. = FALSE)
      next
    }

    has_key <- is_art & user_answers$zotero_key %in% m$zotero_key
    if (any(has_key)) {
      # multiple matches: keep only the rows of the validated key
      user_answers <- user_answers[!(is_art & !has_key), ]
      next
    }

    zot <- zotero_data[zotero_data$zotero_key %in% m$zotero_key, ]
    if (nrow(zot) != 1) {
      warning(name, ': zotero_key not found in zotero_data, skipped (', id,
              ')', call. = FALSE)
      next
    }

    # several keys for an article not carrying the validated one: keep the
    # rows of a single key before overwriting
    keys <- unique(user_answers$zotero_key[is_art])
    if (length(keys) > 1) {
      user_answers <- user_answers[!(is_art &
                                       !user_answers$zotero_key %in% keys[1]), ]
      is_art <- user_answers$project_id == m$project_id &
        user_answers$article_id == m$article_id
    }
    for (v in meta_cols) {
      user_answers[[v]][is_art] <- zot[[v]]
    }
  }

  user_answers
}

# 4. Correct case study linkage --------------------------------------------

#' Case study linkage corrections validated on 2026-12-22 (flagged with
#' flag_case_study_linkage(), scripts/flagging_coding_errors.R).
#'  - relink: participant entries to link to the case study new_case_study_id
#'    (1-indexed, as coded on sysrev: case_study_index = new_case_study_id - 1)
#'  - remove_case_studies: empty case studies (all case study variables NA)
#'    to remove
#'  - pending: flagged articles left uncorrected, to be recoded on sysrev
#'    (not used by the correction, documents the review)
case_study_linkage_corrections <- function() {
  list(
    relink = tibble::tribble(
      ~project_id,   ~article_id,     ~user_id,      ~participant_index,
      ~old_case_study_id, ~new_case_study_id,
      # one case study, participants coded with case_study_id 1, 2 and 3
      'proj_316785', 'art_106604212', 'user_206938', 1, '2', 1,
      'proj_316785', 'art_106604212', 'user_206938', 2, '3', 1
    ),
    remove_case_studies = tibble::tribble(
      ~project_id,   ~article_id,     ~user_id,      ~case_study_index,
      'proj_316741', 'art_106591163', 'user_208324', 1
    ),
    pending = tibble::tribble(
      ~project_id,   ~article_id,     ~user_id,      ~status,
      'proj_316776', 'art_106591254', 'user_209182',
      'to be recoded on sysrev',
      'proj_316741', 'art_106591152', 'user_208324',
      'to be recoded on sysrev',
      'proj_316782', 'art_108147664', 'user_203407',
      'coding of user_196345 (no error) to be kept by SLRtools'
    )
  )
}

#' Correct the links between participant entries and case studies.
#' Participant entries whose case_study_id matches no case study are dropped
#' by SLRtools::sysrev_format_data(), so the relinked participants are rebuilt
#' from the raw sysrev answers (data_dir/proj_*): the case study variables are
#' copied from the target case study, the participant variables from the raw
#' answer. A participant already present in the data is moved to the target
#' case study. Empty case studies listed in remove_case_studies are removed
#' only while all their case study variables are still NA.
#' A warning is raised and the correction skipped if the article, case study
#' or participant is not found.
#'
#' @param data_dir directory containing the proj_* sysrev export folders
fix_case_study_linkage <- function(user_answers, data_dir) {

  name <- 'case_study_linkage'
  corr <- case_study_linkage_corrections()
  ids <- c('project_id', 'article_id', 'user_id')
  case_vars <- c('ecosystem_main', 'vulnerable_habitat', 'total_site_nb',
                 'french_site_nb', 'study_site_location', 'program_name',
                 'drivers_of_change', 'activities_and_uses',
                 'other_activities', 'participant_nb_total')

  cast_like <- function(x, template) {
    if (is.logical(template)) return(as.logical(x))
    if (is.integer(template)) return(as.integer(x))
    if (is.numeric(template)) return(as.numeric(x))
    as.character(x)
  }

  # relink participants
  if (nrow(corr$relink) > 0) {
    raw <- read_raw_group_answers(
      dplyr::semi_join(user_answers, corr$relink, by = ids), data_dir
    )$participants
    part_vars <- setdiff(intersect(names(raw), names(user_answers)),
                         c(ids, 'participant_index'))

    for (i in seq_len(nrow(corr$relink))) {
      r <- corr$relink[i, ]
      id <- paste(r$project_id, r$article_id, r$user_id,
                  'participant', r$participant_index)
      is_art <- user_answers$project_id == r$project_id &
        user_answers$article_id == r$article_id &
        user_answers$user_id == r$user_id
      target <- is_art &
        user_answers$case_study_index %in% (r$new_case_study_id - 1)
      if (!any(target)) {
        warning(name, ': target case study not found, skipped (', id, ')',
                call. = FALSE)
        next
      }
      template <- user_answers[which(target)[1], ]
      is_part <- is_art &
        user_answers$participant_index %in% r$participant_index

      if (any(is_part)) {
        # participant present: move it to the target case study
        rows <- which(is_part)
        user_answers$case_study_index[rows] <- template$case_study_index
        for (v in intersect(case_vars, names(user_answers))) {
          user_answers[[v]][rows] <- template[[v]]
        }
        if ('case_study_id' %in% names(user_answers)) {
          user_answers$case_study_id[rows] <- cast_like(
            r$new_case_study_id, user_answers$case_study_id)
        }
        next
      }

      p <- raw[raw$project_id == r$project_id &
                 raw$article_id == r$article_id &
                 raw$user_id == r$user_id &
                 raw$participant_index == r$participant_index, ]
      if (nrow(p) != 1) {
        warning(name, ': participant not found in the sysrev export, ',
                'skipped (', id, ')', call. = FALSE)
        next
      }
      new_row <- template
      new_row$participant_index <- cast_like(r$participant_index,
                                             template$participant_index)
      for (v in part_vars) new_row[[v]] <- cast_like(p[[v]], template[[v]])
      # raw case_study_id is the erroneous link: set the corrected one
      if ('case_study_id' %in% names(new_row)) {
        new_row$case_study_id <- cast_like(r$new_case_study_id,
                                           template$case_study_id)
      }

      # placeholder row of a case study without participant is replaced
      placeholder <- target & is.na(user_answers$participant_index)
      user_answers <- rbind(user_answers[!placeholder, ], new_row)
    }
  }

  # remove empty case studies
  for (i in seq_len(nrow(corr$remove_case_studies))) {
    r <- corr$remove_case_studies[i, ]
    id <- paste(r$project_id, r$article_id, r$user_id,
                'case', r$case_study_index)
    rows <- user_answers$project_id == r$project_id &
      user_answers$article_id == r$article_id &
      user_answers$user_id == r$user_id &
      user_answers$case_study_index %in% r$case_study_index
    if (!any(rows)) {
      warning(name, ': case study not found, skipped (', id, ')',
              call. = FALSE)
      next
    }
    vals <- unlist(user_answers[rows, intersect(case_vars,
                                                names(user_answers))])
    if (!all(is.na(vals) | vals == '')) {
      warning(name, ': case study no longer empty, not removed (', id, ')',
              call. = FALSE)
      next
    }
    user_answers <- user_answers[!rows, ]
  }

  user_answers |>
    dplyr::arrange(project_id, article_id, user_id, case_study_index,
                   participant_index)
}

# 5. Separate public authorities from managers -----------------------------

#' Create the participant-level variable public_authorities_and_managers,
#' which specifies the participant_type value "Public authorities, decision
#' makers and managers" (participant_type itself is left unchanged). Only the
#' participant rows whose participant_type contains this value are
#' considered: rows coded "Others" with public authorities / managers in
#' other_participant_type are classified with the other_participant_type
#' categories, not here:
#'  - "Public authorities", "Managers", or "Both" (public authorities and
#'    managers), as reviewed manually per participant row (project / article /
#'    user / case study / participant ids);
#'  - "Unclear" when the generic value is coded and the coder could not tell
#'    which of the two applies (reviewed as such, or not reviewed);
#'  - NA when participant_type does not contain the generic value.
#' Flagged with flag_public_authorities_managers()
#' (scripts/flagging_coding_errors.R); values filled manually in the new_value
#' column of outputs/section3_public_authorities_managers_review.csv (updated
#' 2026-12-22).
fix_public_authorities_managers <- function(user_answers) {

  name <- 'public_authorities_managers'
  generic <- 'Public authorities, decision makers and managers'

  pa <- 'Public authorities'
  man <- 'Managers'
  both <- 'Both'
  unclear <- 'Unclear'

  corrections <- tibble::tribble(
    ~project_id,   ~article_id,     ~user_id,     ~case_study_index,
    ~participant_index, ~new_value,
    'proj_316741', 'art_106591144', 'user_208324',  0,  0, unclear,
    'proj_316778', 'art_106602076', 'user_196345',  0,  0, unclear,
    'proj_316774', 'art_106591188', 'user_209050',  0,  0, man,
    'proj_316774', 'art_106591188', 'user_209050',  0,  1, pa,
    'proj_316774', 'art_106591188', 'user_209050',  0,  2, both,
    'proj_316775', 'art_106591220', 'user_197698',  0,  0, both,
    'proj_316776', 'art_106591240', 'user_209182',  0,  0, pa,
    'proj_316777', 'art_108147602', 'user_202747',  0,  0, pa,
    'proj_316778', 'art_106602061', 'user_196345',  0,  0, both,
    'proj_316778', 'art_106602077', 'user_35899',   0,  0, man,
    'proj_316778', 'art_108147614', 'user_35899',   0,  0, man,
    'proj_316779', 'art_106602218', 'user_196345',  0,  0, man,
    'proj_316779', 'art_106602218', 'user_196345',  0,  1, man,
    'proj_316779', 'art_108147621', 'user_196345',  0,  0, man,
    'proj_316779', 'art_108147621', 'user_196345',  1,  1, man,
    'proj_316782', 'art_106604115', 'user_196345',  0,  0, pa,
    'proj_316786', 'art_106604239', 'user_2706',    3,  3, man,
    'proj_316786', 'art_106604242', 'user_2706',    0,  2, both,
    'proj_316786', 'art_106604242', 'user_2706',    1,  3, both,
    'proj_316790', 'art_106604330', 'user_204463',  0,  0, pa,
    'proj_316790', 'art_106604344', 'user_204463',  0,  0, man,
    'proj_316791', 'art_106604357', 'user_196345',  0,  0, man,
    'proj_316792', 'art_106604392', 'user_209611',  0,  0, pa,
    'proj_316792', 'art_106604392', 'user_209611',  0,  1, man,
    'proj_316792', 'art_106604392', 'user_209611',  0,  2, man,
    'proj_316792', 'art_106604392', 'user_209611',  0,  3, pa,
    'proj_316793', 'art_106604413', 'user_209644',  0,  2, man,
    'proj_316543', 'art_106591119', 'user_133645',  0,  0, both,
    'proj_316543', 'art_106591123', 'user_133645',  0,  0, pa,
    'proj_316543', 'art_106591126', 'user_133645',  0,  0, man,
    'proj_316543', 'art_106591126', 'user_133645',  0,  2, man,
    'proj_316543', 'art_106591130', 'user_133645',  0,  0, man,
    'proj_316543', 'art_106591130', 'user_133645',  1,  1, man,
    'proj_316543', 'art_106591133', 'user_133645',  0,  5, pa,
    'proj_316543', 'art_106591133', 'user_133645',  1,  6, pa,
    'proj_316543', 'art_106591133', 'user_133645',  2,  7, pa,
    'proj_316543', 'art_106591133', 'user_133645',  3,  0, both,
    'proj_316543', 'art_106591133', 'user_133645',  3,  1, both,
    'proj_316543', 'art_108147558', 'user_133645',  0,  0, both,
    'proj_316741', 'art_106591139', 'user_208324',  0,  1, man,
    'proj_316741', 'art_106591141', 'user_196345',  2,  2, pa,
    'proj_316741', 'art_106591142', 'user_208324',  0,  0, man,
    'proj_316741', 'art_106591145', 'user_208324',  0,  0, pa,
    'proj_316741', 'art_106591146', 'user_208324',  0,  0, man,
    'proj_316741', 'art_106591149', 'user_208324',  0,  1, man,
    'proj_316741', 'art_106591150', 'user_208324',  0,  1, pa,
    'proj_316741', 'art_106591153', 'user_196345',  0,  1, pa,
    'proj_316741', 'art_106591156', 'user_196345',  0,  0, man,
    'proj_316741', 'art_106591156', 'user_196345',  1,  1, man,
    'proj_316741', 'art_106591157', 'user_208324',  0,  1, man,
    'proj_316741', 'art_106591161', 'user_208324',  0,  2, both,
    'proj_316741', 'art_106591164', 'user_208324',  0,  1, pa,
    'proj_316741', 'art_108147565', 'user_208324',  0,  2, both,
    'proj_316774', 'art_106591193', 'user_209050',  0,  0, man,
    'proj_316774', 'art_106591197', 'user_209050',  0,  0, man,
    'proj_316774', 'art_106591198', 'user_209050',  0,  1, both,
    'proj_316775', 'art_106591209', 'user_197698',  1,  1, pa,
    'proj_316775', 'art_106591211', 'user_197698',  0,  2, man,
    'proj_316775', 'art_106591213', 'user_197698',  0,  2, pa,
    'proj_316775', 'art_108147586', 'user_197698',  0,  0, man,
    'proj_316777', 'art_106591271', 'user_202747',  0,  0, man,
    'proj_316777', 'art_106591293', 'user_202747',  0,  0, man,
    'proj_316777', 'art_106591293', 'user_202747',  1,  1, pa,
    'proj_316777', 'art_106591293', 'user_202747',  2,  2, pa,
    'proj_316777', 'art_108147601', 'user_202747',  0,  0, pa,
    'proj_316777', 'art_108147608', 'user_202747',  0,  0, man,
    'proj_316778', 'art_106602060', 'user_35899',   0,  0, pa,
    'proj_316778', 'art_106602061', 'user_196345',  1,  1, both,
    'proj_316786', 'art_106604239', 'user_2706',    0,  1, man,
    'proj_316786', 'art_106604239', 'user_2706',    1,  2, pa,
    'proj_316786', 'art_106604239', 'user_2706',    2,  5, pa,
    'proj_316786', 'art_106604239', 'user_2706',    4,  4, pa,
    'proj_316786', 'art_106604239', 'user_2706',    5,  0, pa,
    # (validated 2026-12-22)
    'proj_316780', 'art_106603020', 'user_12431',  0,  1, unclear,
    'proj_316741', 'art_108147566', 'user_196345', 0,  0, both,
    'proj_316741', 'art_108147566', 'user_196345', 0,  1, both,
    'proj_316741', 'art_108147566', 'user_196345', 0,  2, both,
    'proj_316774', 'art_106591190', 'user_196345', 0,  0, man,
    'proj_316774', 'art_106591190', 'user_196345', 0,  1, man,
    'proj_316775', 'art_106591201', 'user_196345', 0,  0, man,
    'proj_316776', 'art_108147598', 'user_196345', 0,  2, man,
    'proj_316776', 'art_108147598', 'user_196345', 0,  3, man,
    'proj_316776', 'art_108147598', 'user_196345', 0, 10, both,
    'proj_316778', 'art_108147614', 'user_35899',  0,  1, both,
    'proj_316779', 'art_108147624', 'user_196345', 0,  0, man,
    'proj_316779', 'art_108147624', 'user_196345', 0,  2, man,
    'proj_316779', 'art_108147624', 'user_196345', 0,  6, man,
    'proj_316779', 'art_108147624', 'user_196345', 0,  7, man,
    'proj_316779', 'art_108147626', 'user_196345', 0,  0, pa,
    'proj_316780', 'art_106603027', 'user_12431',  0,  0, man,
    'proj_316780', 'art_106603027', 'user_12431',  0,  1, man,
    'proj_316782', 'art_108147664', 'user_196345', 0,  0, man,
    'proj_316782', 'art_108147664', 'user_196345', 0,  1, man,
    'proj_316784', 'art_106604165', 'user_196345', 0,  1, man,
    'proj_316784', 'art_106604169', 'user_196345', 0,  0, pa,
    'proj_316789', 'art_106604323', 'user_196345', 0,  0, man,
    'proj_316789', 'art_106604325', 'user_196345', 0,  0, pa,
    'proj_316789', 'art_106604325', 'user_196345', 0,  1, man,
    'proj_316789', 'art_106604325', 'user_196345', 0,  2, pa,
    'proj_316792', 'art_106604379', 'user_196345', 0,  1, man,
    'proj_316792', 'art_106604379', 'user_196345', 0,  3, man,
    'proj_316792', 'art_106604380', 'user_196345', 0,  0, pa,
    'proj_316792', 'art_106604380', 'user_196345', 0,  1, pa,
    'proj_316792', 'art_106604380', 'user_196345', 0,  2, man,
    'proj_316792', 'art_106604380', 'user_196345', 0,  6, man,
    'proj_316792', 'art_106604386', 'user_196345', 0,  0, pa,
    'proj_316792', 'art_106604386', 'user_196345', 0,  1, pa,
    'proj_316792', 'art_106604388', 'user_196345', 0,  0, pa,
    'proj_316792', 'art_108147745', 'user_196345', 0,  2, pa,
    'proj_316792', 'art_108147745', 'user_196345', 0,  3, man,
    'proj_316792', 'art_108147747', 'user_196345', 0,  2, both
  )

  has_generic <- grepl(generic, user_answers$participant_type, fixed = TRUE)
  user_answers$public_authorities_and_managers <-
    ifelse(has_generic, unclear, NA_character_)

  for (i in seq_len(nrow(corrections))) {
    corr <- corrections[i, ]
    id <- paste(corr$project_id, corr$article_id, corr$user_id,
                'case', corr$case_study_index,
                'participant', corr$participant_index)
    rows <- which(user_answers$project_id == corr$project_id &
                    user_answers$article_id == corr$article_id &
                    user_answers$user_id == corr$user_id &
                    user_answers$case_study_index %in% corr$case_study_index &
                    user_answers$participant_index %in% corr$participant_index)

    if (length(rows) == 0) {
      warning(name, ': participant not found, skipped (', id, ')',
              call. = FALSE)
      next
    }
    if (!all(has_generic[rows])) {
      warning(name, ': "', generic, '" no longer coded, left NA (', id, ')',
              call. = FALSE)
      rows <- rows[has_generic[rows]]
    }

    user_answers$public_authorities_and_managers[rows] <- corr$new_value
  }

  dplyr::relocate(user_answers, public_authorities_and_managers,
                  .after = other_participant_type)
}
