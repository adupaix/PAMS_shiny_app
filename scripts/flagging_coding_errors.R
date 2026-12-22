#'#***************************************************************************
#'@author : Amael DUPAIX
#'@update : 2026-12-22
#'#***************************************************************************
#'@description: functions used to flag coding errors in the user answers
#'  exported from sysrev (PAMS systematic map). Each flagging function takes the
#'  user answers data frame (as read from the *-user_answers.csv) and returns
#'  one row per flagged case study, with the sysrev link to the article.
#'  These functions only flag: the corrections themselves are applied in
#'  R/pams_data_correction.R
#'#***************************************************************************


#' Build the sysrev link to an article
#'
#' @param project_id project ids, with or without the "proj_" prefix
#' @param article_id article ids, with or without the "art_" prefix
sysrev_article_link <- function(project_id, article_id) {
  paste0('https://www.sysrev.com/u/196345/p/',
         gsub('[^0-9]', '', project_id),
         '/article/',
         gsub('[^0-9]', '', article_id))
}


#' Keep one row per coded case study (included articles only)
case_study_level <- function(user_answers) {
  user_answers |>
    dplyr::filter(as.logical(include_code) %in% TRUE) |>
    dplyr::distinct(project_id, article_id, user_id, case_study_index,
                    .keep_all = TRUE) |>
    dplyr::select(project_id, article_id, user_id, case_study_index,
                  ecosystem_main, study_site_location, title)
}


#' 1. Flag land/sea mismatches between ecosystem_main and study_site_location
#'
#' Codes < 200 are terrestrial, codes >= 200 are marine
#' (Annexe 1 - Codes pour study_site_location).
#' Flag types:
#'  - "typo": a code that is not in the reference table (location_code.csv),
#'    has more than 3 digits, or is not numeric (e.g. "2023")
#'  - "land_code_in_ocean_only": ecosystem_main contains only Coastal ocean
#'    and/or Open-ocean but terrestrial codes (< 200) are coded
#'  - "marine_code_in_land_only": ecosystem_main is Land (coastal) only but
#'    marine codes (>= 200) are coded
#'  - "mixed_missing_marine" / "mixed_missing_land": ecosystem_main contains
#'    both Land (coastal) and an ocean category, but only terrestrial / only
#'    marine codes are coded
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @param location_codes vector of valid location codes (numeric)
#' @param exceptions case studies validated as correct despite the mismatch
#'   (not flagged as long as ecosystem_main and study_site_location are
#'   unchanged), see land_sea_validated_exceptions()
#' @return one row per flagged case study x flag type, with the sysrev link
flag_land_sea_mismatch <- function(user_answers, location_codes,
                                   exceptions = land_sea_validated_exceptions()) {

  cs <- case_study_level(user_answers)

  codes_long <- cs |>
    dplyr::filter(!is.na(study_site_location)) |>
    tidyr::separate_longer_delim(study_site_location, delim = ';') |>
    dplyr::mutate(
      code_raw = stringr::str_trim(study_site_location),
      code = dplyr::if_else(grepl('^[0-9]{1,3}$', code_raw),
                            suppressWarnings(as.numeric(code_raw)),
                            NA_real_),
      is_typo = is.na(code) | !code %in% location_codes
    )

  per_cs <- codes_long |>
    dplyr::group_by(project_id, article_id, user_id, case_study_index) |>
    dplyr::summarise(
      typo_codes = paste(code_raw[is_typo], collapse = ';'),
      n_land = sum(!is_typo & code < 200),
      n_marine = sum(!is_typo & code >= 200),
      .groups = 'drop'
    )

  cs |>
    dplyr::left_join(per_cs,
                     by = c('project_id', 'article_id', 'user_id',
                            'case_study_index')) |>
    dplyr::mutate(
      eco_land = grepl('Land', ecosystem_main),
      eco_ocean = grepl('Coastal ocean|Open-ocean', ecosystem_main),
      flag_typo = !is.na(typo_codes) & typo_codes != '',
      flag_land_code_in_ocean_only = eco_ocean & !eco_land & n_land > 0,
      flag_marine_code_in_land_only = eco_land & !eco_ocean & n_marine > 0,
      flag_mixed_missing_marine = eco_land & eco_ocean &
        n_land > 0 & n_marine == 0,
      flag_mixed_missing_land = eco_land & eco_ocean &
        n_marine > 0 & n_land == 0
    ) |>
    tidyr::pivot_longer(dplyr::starts_with('flag_'),
                        names_to = 'flag', names_prefix = 'flag_',
                        values_to = 'flagged') |>
    dplyr::filter(flagged %in% TRUE) |>
    dplyr::anti_join(exceptions,
                     by = c('project_id', 'article_id', 'user_id',
                            'case_study_index', 'ecosystem_main',
                            'study_site_location')) |>
    dplyr::mutate(link = sysrev_article_link(project_id, article_id)) |>
    dplyr::select(flag, project_id, article_id, user_id, case_study_index,
                  ecosystem_main, study_site_location, typo_codes, link,
                  title) |>
    dplyr::arrange(flag, project_id, article_id, user_id, case_study_index)
}


#' Case studies validated (2026-12-21) as correct despite a land/sea mismatch,
#' with the values as they are after pams_data_correction(). Mostly marine
#' socio-ecosystems for which on-land activities/institutions are also studied.
land_sea_validated_exceptions <- function() {
  tibble::tribble(
    ~project_id,   ~article_id,     ~user_id,      ~case_study_index,
    ~ecosystem_main,                  ~study_site_location,
    'proj_316779', 'art_106602200', 'user_196345', 0,
    'Coastal ocean',                  '003;202',
    'proj_316779', 'art_108147626', 'user_196345', 0,
    'Coastal ocean',                  '71;270',
    'proj_316786', 'art_106604242', 'user_2706',   0,
    'Coastal ocean',                  '201;002',
    'proj_316786', 'art_106604242', 'user_2706',   1,
    'Coastal ocean',                  '201;003',
    'proj_316790', 'art_106604350', 'user_204463', 0,
    'Coastal ocean',                  '81;280',
    'proj_316786', 'art_106604239', 'user_2706',   0,
    'Land (coastal)',                 '212',
    'proj_316786', 'art_106604239', 'user_2706',   3,
    'Land (coastal)',                 '216',
    'proj_316786', 'art_106604239', 'user_2706',   4,
    'Land (coastal)',                 '216',
    'proj_316790', 'art_106604329', 'user_204463', 0,
    'Land (coastal); Coastal ocean',  '216',
    # validated 2026-12-21: online annotation platform, participants in
    # Bretagne, deep-sea imagery outside French waters
    'proj_316786', 'art_106604229', 'user_2706',   0,
    'Open-ocean',                     '003;350',
    # validated 2026-12-21: same pattern as art_106602200 (PERICLES)
    'proj_316792', 'art_106604386', 'user_196345', 1,
    'Coastal ocean',                  '003;201',
    # validated 2026-12-22: participants at the Museum-Aquarium of Nancy
    # (land), data on marine species worldwide (FishBase)
    'proj_316788', 'art_108147717', 'user_196345', 0,
    'Coastal ocean; Open-ocean',      '000;350'
  ) |>
    dplyr::mutate(case_study_index = as.integer(case_study_index))
}


#' 2. Flag articles uploaded several times in the sysrev projects
#'
#' Groups the coded articles (included and excluded) that share the same
#' Zotero key, DOI or normalized title (lower case, punctuation removed), and
#' returns one row per article of each group, with its coding status and the
#' sysrev link, to decide which version is kept and which one is removed.
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @return one row per article x coder belonging to a group of duplicates;
#'   dup_group identifies the group, matched_on gives the shared field(s)
flag_duplicate_articles <- function(user_answers) {

  articles <- user_answers |>
    dplyr::distinct(project_id, article_id, user_id, include_code,
                    exclude_note, zotero_key, DOI, title) |>
    dplyr::mutate(
      title_norm = stringr::str_squish(
        gsub('[[:punct:]]', ' ', tolower(title))
      ),
      DOI = tolower(trimws(DOI))
    )

  # pairs of articles sharing a key
  pairs_on <- function(key) {
    a <- articles |>
      dplyr::filter(!is.na(.data[[key]]), .data[[key]] != '') |>
      dplyr::distinct(project_id, article_id, k = .data[[key]])
    dplyr::inner_join(a, a, by = 'k', suffix = c('', '_dup'),
                      relationship = 'many-to-many') |>
      dplyr::filter(article_id != article_id_dup) |>
      dplyr::mutate(matched_on = key) |>
      dplyr::select(project_id, article_id, article_id_dup, matched_on)
  }

  pairs <- dplyr::bind_rows(pairs_on('zotero_key'), pairs_on('DOI'),
                            pairs_on('title_norm'))
  if (nrow(pairs) == 0) return(pairs)

  # connected groups of duplicated articles (transitive closure)
  ids <- sort(unique(c(pairs$article_id, pairs$article_id_dup)))
  group <- stats::setNames(seq_along(ids), ids)
  repeat {
    new_group <- group
    for (i in seq_len(nrow(pairs))) {
      g <- min(new_group[pairs$article_id[i]],
               new_group[pairs$article_id_dup[i]])
      new_group[c(pairs$article_id[i], pairs$article_id_dup[i])] <- g
    }
    if (identical(new_group, group)) break
    group <- new_group
  }

  matched <- pairs |>
    dplyr::group_by(article_id) |>
    dplyr::summarise(matched_on = paste(sort(unique(matched_on)),
                                        collapse = ';'),
                     .groups = 'drop')

  articles |>
    dplyr::filter(article_id %in% ids) |>
    dplyr::mutate(dup_group = unname(group[article_id])) |>
    dplyr::left_join(matched, by = 'article_id') |>
    dplyr::mutate(dup_group = dplyr::dense_rank(dup_group),
                  link = sysrev_article_link(project_id, article_id)) |>
    dplyr::select(dup_group, project_id, article_id, user_id, include_code,
                  exclude_note, matched_on, link, title) |>
    dplyr::arrange(dup_group, project_id, article_id)
}


#' 3. Flag participants to split between "Public authorities" and "Managers"
#'
#' Flags the participant rows for which participant_type contains
#' "Public authorities, decision makers and managers", or for which
#' other_participant_type mentions public authorities or managers. The free
#' text is searched for keywords indicating either category, and a suggested
#' value is given ("Public authorities", "Managers", both, or NA when the free
#' text gives no indication).
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @return one row per flagged participant row, with the keyword-based
#'   suggestion and the sysrev link
flag_public_authorities_managers <- function(user_answers) {

  pa_value <- 'Public authorities, decision makers and managers'
  # keywords indicating public authorities (central or local)
  # (perl regex, case-insensitive; "non-governmental" and "Regional Committee"
  # of professionals are excluded)
  pa_regex <- paste(c('authorit', 'elected', 'minist', 'municipal',
                      'pr[ée]fecture', 'state representative',
                      '(?<!non-)government', 'administration',
                      'officials?\\b', '(?<!seaboard )council', 'agenc',
                      '\\bcommunes?\\b', '\\bcit(y|ies)\\b',
                      'r[ée]gional council', 'd[ée]partement',
                      'decision.maker', 'state and public'),
                    collapse = '|')
  # keywords indicating managers (territorial or natural area managers)
  man_regex <- paste(c('manag', 'gestionnaire', 'national park',
                       'land planning', 'urban planning', 'protected area',
                       '(?-i)\\bMPA\\b'),
                     collapse = '|')

  user_answers |>
    dplyr::filter(as.logical(include_code) %in% TRUE) |>
    dplyr::mutate(
      other = dplyr::coalesce(other_participant_type, ''),
      has_pa_value = grepl(pa_value, participant_type, fixed = TRUE),
      other_pa = grepl(paste0('(?i)', pa_regex), other, perl = TRUE),
      other_manager = grepl(paste0('(?i)', man_regex), other, perl = TRUE)
    ) |>
    dplyr::filter(has_pa_value | other_pa | other_manager) |>
    dplyr::mutate(
      suggestion = dplyr::case_when(
        other_pa & other_manager ~ 'Public authorities; Managers',
        other_pa ~ 'Public authorities',
        other_manager ~ 'Managers',
        TRUE ~ NA_character_
      ),
      link = sysrev_article_link(project_id, article_id)
    ) |>
    dplyr::select(project_id, article_id, user_id, case_study_index,
                  participant_index, has_pa_value, participant_type,
                  other_participant_type, suggestion, link, title) |>
    dplyr::distinct() |>
    dplyr::arrange(is.na(suggestion), project_id, article_id, user_id,
                   case_study_index, participant_index)
}


#' 3. Update the manually filled review table with the current flags
#'
#' Keeps the values filled manually (new_value, comment) of the rows still
#' flagged, refreshes the coded values, suggestion, link and title from the
#' current flags, drops the rows that are no longer flagged (e.g. coding
#' modified or article excluded on sysrev) and appends the newly flagged rows
#' with an empty new_value.
#'
#' @param review data frame read from
#'   outputs/section3_public_authorities_managers_review.csv
#' @param flagged output of flag_public_authorities_managers()
#' @param flag_date date written in flagged_on for the new rows
#' @return list with the updated review table (`review`) and the rows of the
#'   old table that are no longer flagged (`dropped`)
update_review_table <- function(review, flagged, flag_date = Sys.Date()) {

  key <- c('project_id', 'article_id', 'user_id', 'case_study_index',
           'participant_index')
  if (!'flagged_on' %in% names(review)) review$flagged_on <- NA_character_

  manual <- review |>
    dplyr::select(dplyr::all_of(key), new_value, comment, flagged_on)

  updated <- flagged |>
    dplyr::left_join(manual, by = key) |>
    dplyr::mutate(
      is_new = is.na(flagged_on),
      flagged_on = dplyr::coalesce(flagged_on, as.character(flag_date))
    ) |>
    # rows already reviewed first (in their original order), then new rows
    dplyr::left_join(review |>
                       dplyr::select(dplyr::all_of(key)) |>
                       dplyr::mutate(old_order = dplyr::row_number()),
                     by = key) |>
    dplyr::arrange(is_new, old_order) |>
    dplyr::select(dplyr::all_of(key), participant_type, other_participant_type,
                  suggestion, new_value, comment, flagged_on, link, title)

  list(review = updated,
       dropped = dplyr::anti_join(review, flagged, by = key))
}


#' 3-4. List the individual values of an "other_*" free-text variable
#'
#' Splits the free-text variable on ";" and returns one row per individual
#' value x coded row (participant level), with the sysrev link. Used to review
#' other_participant_type (section 3) and other_involvement_method (section 4)
#' and to suggest new categories for the corresponding select-multiple variable.
#'
#' @param user_answers data frame read from the *-user_answers.csv
#' @param var name of the select-multiple variable (e.g. "participant_type")
#' @param other_var name of the free-text variable
#'   (e.g. "other_participant_type")
#' @return data frame with the ids, the coded `var`, the full `other_var`, the
#'   individual `value`, `has_others` (TRUE if "Others" is selected in `var`,
#'   FALSE if the free text is only a precision of another category, NA if the
#'   free text is empty while "Others" is selected) and the sysrev link
list_other_values <- function(user_answers, var, other_var) {

  user_answers |>
    dplyr::filter(as.logical(include_code) %in% TRUE) |>
    dplyr::mutate(selected = .data[[var]],
                  other_text = .data[[other_var]],
                  has_others = grepl('\\bOthers\\b', selected)) |>
    dplyr::filter(has_others |
                    (!is.na(other_text) & trimws(other_text) != '')) |>
    dplyr::select(project_id, article_id, user_id, case_study_index,
                  participant_index, selected, other_text, has_others) |>
    dplyr::distinct() |>
    dplyr::mutate(value = other_text) |>
    tidyr::separate_longer_delim(value, delim = ';') |>
    dplyr::mutate(
      value = stringr::str_squish(value),
      value = dplyr::na_if(value, ''),
      # free text filled although "Others" is selected: keep has_others TRUE;
      # "Others" selected but no free text: has_others NA
      has_others = dplyr::if_else(has_others & is.na(value), NA, has_others),
      link = sysrev_article_link(project_id, article_id)
    ) |>
    dplyr::distinct() |>
    dplyr::arrange(value, project_id, article_id, user_id, case_study_index,
                   participant_index)
}
