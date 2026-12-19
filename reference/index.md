# Package index

## Add Variables and Classifications

Functions that append derived economic classifications and metadata
columns.

- [`add_ce_classifications()`](https://ready4-dev.github.io/compendium/reference/add_ce_classifications.md)
  : Classify Cost-Effectiveness Evaluation Rows Using Multi-Section
  Decision Rules
- [`add_ee_type_cols()`](https://ready4-dev.github.io/compendium/reference/add_ee_type_cols.md)
  : Tag row-level EE types and mutually-exclusive keep flags per
  comparison
- [`add_effectiveness_to_menu_tb()`](https://ready4-dev.github.io/compendium/reference/add_effectiveness_to_menu_tb.md)
  : Integrate Clinical Effectiveness Evidence Into the
  Cost-Effectiveness Menu
- [`add_intervention_descriptions_tb()`](https://ready4-dev.github.io/compendium/reference/add_intervention_descriptions_tb.md)
  : Attach Cleaned Intervention Descriptions From Source Tables
- [`add_nominations_to_menu_tb()`](https://ready4-dev.github.io/compendium/reference/add_nominations_to_menu_tb.md)
  : Integrate Stakeholder Nominations Into the Integrated Menu Table
- [`add_prefix_text()`](https://ready4-dev.github.io/compendium/reference/add_prefix_text.md)
  : Prepend a Prefix String Unless Already Present
- [`add_study_classifications()`](https://ready4-dev.github.io/compendium/reference/add_study_classifications.md)
  : Attach Study Classification Metadata Using Intervention Token
  Similarity

## Retrieve and Parse Components

Low-level parsers and lookup getters for costs, outcomes, CIs, and
currencies.

- [`get_active_tokens_chr()`](https://ready4-dev.github.io/compendium/reference/get_active_tokens_chr.md)
  : Extract Sorted Unique Non-Placeholder Tokens From a Character Vector
- [`get_base_menu_codes_chr()`](https://ready4-dev.github.io/compendium/reference/get_base_menu_codes_chr.md)
  : Extract Deduplicated Base Menu Codes With Optional Compound-Token
  Splitting
- [`get_canonical_currency_chr()`](https://ready4-dev.github.io/compendium/reference/get_canonical_currency_chr.md)
  : Strip Bare-Dollar Disambiguation Suffix From Currency Codes
- [`get_ce_bounds_from_extended_tb()`](https://ready4-dev.github.io/compendium/reference/get_ce_bounds_from_extended_tb.md)
  : Extract Cost-Effectiveness Point Estimates and Uncertainty Bounds
  From Extended Text
- [`get_ce_results_from_extended_tb()`](https://ready4-dev.github.io/compendium/reference/get_ce_results_from_extended_tb.md)
  : Extract Line-Level Cost-Effectiveness Results With Context From
  Extended Text
- [`get_chr_or_na()`](https://ready4-dev.github.io/compendium/reference/get_chr_or_na.md)
  : Extract a Character Column or Return Typed Missing Values
- [`get_ci_crosses_zero()`](https://ready4-dev.github.io/compendium/reference/get_ci_crosses_zero.md)
  : Test Whether Confidence Intervals Span Zero
- [`get_ci_excludes_zero()`](https://ready4-dev.github.io/compendium/reference/get_ci_excludes_zero.md)
  : Test Whether Confidence Intervals Strictly Exclude Zero
- [`get_clean_cost_text()`](https://ready4-dev.github.io/compendium/reference/get_clean_cost_text.md)
  : Truncate Cost Text Before Trailing Terminator Patterns
- [`get_clean_outcome_text()`](https://ready4-dev.github.io/compendium/reference/get_clean_outcome_text.md)
  : Truncate Outcome Text Before Trailing Terminator Patterns
- [`get_clean_temporal_segment()`](https://ready4-dev.github.io/compendium/reference/get_clean_temporal_segment.md)
  : Clean Trailing Semicolons and Whitespace From Temporal Result
  Segments
- [`get_col_or_na()`](https://ready4-dev.github.io/compendium/reference/get_col_or_na.md)
  : Extract a Typed Column or Return Typed Missing Defaults
- [`get_comparison_components()`](https://ready4-dev.github.io/compendium/reference/get_comparison_components.md)
  : Split a Comparison Label Into Intervention and Comparator Components
- [`get_confidence_interval()`](https://ready4-dev.github.io/compendium/reference/get_confidence_interval.md)
  : Extract Lower and Upper Bounds From a Parenthetical 95% CI/UI Clause
- [`get_cost_blocks()`](https://ready4-dev.github.io/compendium/reference/get_cost_blocks.md)
  : Segment Result Text Into Typed Cost Sub-Blocks
- [`get_cost_details()`](https://ready4-dev.github.io/compendium/reference/get_cost_details.md)
  : Parse Scaled Point Estimate, Sign, and Confidence Bounds From Cost
  Text
- [`get_cost_direction()`](https://ready4-dev.github.io/compendium/reference/get_cost_direction.md)
  : Infer Cost Sign Direction From Textual Cues
- [`get_cost_outcome_results_from_extended_tb()`](https://ready4-dev.github.io/compendium/reference/get_cost_outcome_results_from_extended_tb.md)
  : Extract Incremental Cost and Incremental Outcome Estimates From
  Extended Text
- [`get_currency_code()`](https://ready4-dev.github.io/compendium/reference/get_currency_code.md)
  : Detect Currency Codes From Economic Text and Study Country
- [`get_detected_dimensions()`](https://ready4-dev.github.io/compendium/reference/get_detected_dimensions.md)
  : Detect Result Dimensions Present in a Text String
- [`get_dimension_text()`](https://ready4-dev.github.io/compendium/reference/get_dimension_text.md)
  : Extract Clause Text for a Specific Dimension From Multi-Dimension
  Results
- [`get_first_col_chr()`](https://ready4-dev.github.io/compendium/reference/get_first_col_chr.md)
  : Return the First Matching Column Name Present in a Table
- [`get_high_quality_lgl()`](https://ready4-dev.github.io/compendium/reference/get_high_quality_lgl.md)
  : Identify High-Quality Study Ratings
- [`get_int_or_na()`](https://ready4-dev.github.io/compendium/reference/get_int_or_na.md)
  : Extract an Integer Column or Return Typed Missing Values
- [`get_inter_tokens()`](https://ready4-dev.github.io/compendium/reference/get_inter_tokens.md)
  : Tokenize Normalized Intervention Text Into Informative Word Sets
- [`get_intervention_category_components()`](https://ready4-dev.github.io/compendium/reference/get_intervention_category_components.md)
  : Split an Intervention Category Label Into Category and Parenthetical
  Subcategory
- [`get_menu_tokens_chr()`](https://ready4-dev.github.io/compendium/reference/get_menu_tokens_chr.md)
  : Extract Sorted Unique Menu Tokens With Mixed Prefixes Stripped
- [`get_metric_uncertainty_bounds()`](https://ready4-dev.github.io/compendium/reference/get_metric_uncertainty_bounds.md)
  : Extract Cost or Outcome Uncertainty Bounds From Multi-Clause Result
  Text
- [`get_multidimension_outcome_text()`](https://ready4-dev.github.io/compendium/reference/get_multidimension_outcome_text.md)
  : Isolate One Outcome Dimension Segment From Multi-Dimension Outcome
  Text
- [`get_normalized_horizon()`](https://ready4-dev.github.io/compendium/reference/get_normalized_horizon.md)
  : Map a Raw Time Horizon Label to Its Canonical Form
- [`get_numeric_result()`](https://ready4-dev.github.io/compendium/reference/get_numeric_result.md)
  : Parse Status, Unscaled Numeric Value, and Scale Unit From Result
  Text
- [`get_ontology_outcome_chr()`](https://ready4-dev.github.io/compendium/reference/get_ontology_outcome_chr.md)
  : Detect Canonical Outcome Measure Label Using Extraction Ontology
- [`get_ontology_perspective_chr()`](https://ready4-dev.github.io/compendium/reference/get_ontology_perspective_chr.md)
  : Detect Canonical Study Perspective Label Using Extraction Ontology
- [`get_optional_vec()`](https://ready4-dev.github.io/compendium/reference/get_optional_vec.md)
  : Extract the First Matching Candidate Column With Typed Missing
  Fallback
- [`get_outcome_blocks()`](https://ready4-dev.github.io/compendium/reference/get_outcome_blocks.md)
  : Extract Primary Outcome Type and Cleaned Outcome Text Block
- [`get_outcome_details()`](https://ready4-dev.github.io/compendium/reference/get_outcome_details.md)
  : Extract Parsed Outcome Value Tibble for a Specific Outcome Dimension
- [`get_outcome_value()`](https://ready4-dev.github.io/compendium/reference/get_outcome_value.md)
  : Extract Numeric Outcome Value for a Given Outcome Dimension
- [`get_perspective_blocks()`](https://ready4-dev.github.io/compendium/reference/get_perspective_blocks.md)
  : Segment Result Text Into Perspective-Tagged Blocks
- [`get_point_estimate()`](https://ready4-dev.github.io/compendium/reference/get_point_estimate.md)
  : Strip Trailing Parenthetical Confidence Interval or Dominance
  Clauses
- [`get_prefix_text()`](https://ready4-dev.github.io/compendium/reference/get_prefix_text.md)
  : Extract Leading Colon-Delimited Prefix Label From Text
- [`get_raw_ce_inputs_ls()`](https://ready4-dev.github.io/compendium/reference/get_raw_ce_inputs_ls.md)
  : Load Raw Cost-Effectiveness Summary and Extended Input Tables
- [`get_result_intervention_label()`](https://ready4-dev.github.io/compendium/reference/get_result_intervention_label.md)
  : Extract Leading Intervention Label Before the First Colon
- [`get_result_status()`](https://ready4-dev.github.io/compendium/reference/get_result_status.md)
  : Classify Qualitative or Numeric Status of a Result String
- [`get_statistic_blocks()`](https://ready4-dev.github.io/compendium/reference/get_statistic_blocks.md)
  : Segment Result Text Into Typed Statistic Blocks
- [`get_study_perspective_blocks()`](https://ready4-dev.github.io/compendium/reference/get_study_perspective_blocks.md)
  : Expand and Normalize Delimited Study Perspective Strings
- [`get_summary_ce_result_cols()`](https://ready4-dev.github.io/compendium/reference/get_summary_ce_result_cols.md)
  : Identify Cost-Effectiveness Result Columns in a Summary Table
- [`get_temporal_results()`](https://ready4-dev.github.io/compendium/reference/get_temporal_results.md)
  : Split Multi-Horizon Result Text Into Time-Horizon-Specific Segments
- [`get_uncertainty_bounds_from_text()`](https://ready4-dev.github.io/compendium/reference/get_uncertainty_bounds_from_text.md)
  : Parse Lower and Upper Uncertainty Interval Bounds and Statuses From
  Text
- [`get_varying_features()`](https://ready4-dev.github.io/compendium/reference/get_varying_features.md)
  : Identify Study Features Associated With Heterogeneous Effectiveness
  Outcomes
- [`get_vec_or_na()`](https://ready4-dev.github.io/compendium/reference/get_vec_or_na.md)
  : Extract a Character or Numeric Column With Typed Missing Fallback
- [`get_vec_typed()`](https://ready4-dev.github.io/compendium/reference/get_vec_typed.md)
  : Extract and Coerce a Column From a Data Frame With Typed Missing
  Fallback
- [`get_without_horizon_prefix()`](https://ready4-dev.github.io/compendium/reference/get_without_horizon_prefix.md)
  : Remove a Leading Time Horizon Prefix From a Result Segment
- [`get_without_horizon_suffix()`](https://ready4-dev.github.io/compendium/reference/get_without_horizon_suffix.md)
  : Remove a Trailing Parenthetical Time Horizon Suffix From a Result
  Segment

## Make Pipeline Objects and Tables

Constructors for configs, ontologies, stage outputs, audit tables, and
DT widgets.

- [`make_active_menu_codebook_tb()`](https://ready4-dev.github.io/compendium/reference/make_active_menu_codebook_tb.md)
  : Build Active Intervention Menu Codebook Table
- [`make_algo_reviewer_diff_tb()`](https://ready4-dev.github.io/compendium/reference/make_algo_reviewer_diff_tb.md)
  : Flag active algorithm vs. reviewer contradictions (Report 2)
- [`make_all_pf_summaries_ls()`](https://ready4-dev.github.io/compendium/reference/make_all_pf_summaries_ls.md)
  : Build All Prevention First Summary Tables
- [`make_alpha_footnote_labels_chr()`](https://ready4-dev.github.io/compendium/reference/make_alpha_footnote_labels_chr.md)
  : Generate Alphabetic Footnote Markers
- [`make_ce_classification_summary_tb()`](https://ready4-dev.github.io/compendium/reference/make_ce_classification_summary_tb.md)
  : Summarise Cost-Effectiveness Classifications
- [`make_ce_ready_input_tb()`](https://ready4-dev.github.io/compendium/reference/make_ce_ready_input_tb.md)
  : Prepare Harmonised Data for Cost-Effectiveness Classification
- [`make_ce_source_comparison_tb()`](https://ready4-dev.github.io/compendium/reference/make_ce_source_comparison_tb.md)
  : Compare Summary and Extended Cost-Effectiveness Results
- [`make_ce_summary_tb()`](https://ready4-dev.github.io/compendium/reference/make_ce_summary_tb.md)
  : Build High-Level Cost-Effectiveness Summary Table
- [`make_clean_class_meta_tb()`](https://ready4-dev.github.io/compendium/reference/make_clean_class_meta_tb.md)
  : Clean Study Classification Metadata Table
- [`make_clean_inter_txt()`](https://ready4-dev.github.io/compendium/reference/make_clean_inter_txt.md)
  : Clean Intervention Description Strings
- [`make_cohort_ce_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_ce_results_ls.md)
  : Build Cohort Cost-Effectiveness Results Bundle
- [`make_data_qa_flags_tb()`](https://ready4-dev.github.io/compendium/reference/make_data_qa_flags_tb.md)
  : Run objective data & extraction QA checks for Report 2
- [`make_eag_menu_bundle_ls()`](https://ready4-dev.github.io/compendium/reference/make_eag_menu_bundle_ls.md)
  : Build Evidence Advisory Group Menu Bundle
- [`make_eag_pipeline_paths_ls()`](https://ready4-dev.github.io/compendium/reference/make_eag_pipeline_paths_ls.md)
  : Build EAG Pipeline File Paths Configuration
- [`make_ee_type_filter_ls()`](https://ready4-dev.github.io/compendium/reference/make_ee_type_filter_ls.md)
  : Split a classified cohort tibble using per-comparison EE-type
  exclusivity
- [`make_effectiveness_dist_tb()`](https://ready4-dev.github.io/compendium/reference/make_effectiveness_dist_tb.md)
  : Build Effectiveness Distribution Summary Table
- [`make_export_catalogue_tb()`](https://ready4-dev.github.io/compendium/reference/make_export_catalogue_tb.md)
  : Build Export Catalogue Table
- [`make_extracted_vs_source_tb()`](https://ready4-dev.github.io/compendium/reference/make_extracted_vs_source_tb.md)
  : Build Extracted Versus Source Comparison Table
- [`make_extraction_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_extraction_results_ls.md)
  : Run Stage 2 Cost and Outcome Extraction Pipeline
- [`make_formatted_n_pct()`](https://ready4-dev.github.io/compendium/reference/make_formatted_n_pct.md)
  : Format Count and Percentage Strings
- [`make_grain_conflict_audit()`](https://ready4-dev.github.io/compendium/reference/make_grain_conflict_audit.md)
  : Audit Primary Grain Duplicate Conflicts
- [`make_grouped_ce_summary_tb()`](https://ready4-dev.github.io/compendium/reference/make_grouped_ce_summary_tb.md)
  : Build Grouped Cost-Effectiveness Summary Table
- [`make_he_extraction_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_extraction_ontology_ls.md)
  : Build Stage 2 Extraction and QA Ontology
- [`make_he_input_contract_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_input_contract_ls.md)
  : Build Input Sheet Schema Contract
- [`make_he_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_config_ls.md)
  : Build Health-Economic Pipeline Configuration
- [`make_he_pipeline_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_results_ls.md)
  : Run End-to-End Health-Economic Harmonisation Pipeline
- [`make_he_qa_audit_tb()`](https://ready4-dev.github.io/compendium/reference/make_he_qa_audit_tb.md)
  : Audit Stage 2 Extracted Bounds and Consistency
- [`make_hq_divergence_pf_tb()`](https://ready4-dev.github.io/compendium/reference/make_hq_divergence_pf_tb.md)
  : Build Australian vs. International Divergence Table
- [`make_inflation_audit_ls()`](https://ready4-dev.github.io/compendium/reference/make_inflation_audit_ls.md)
  : Audit Prior Inflation and Currency Adjustments
- [`make_input_lineage_diff_tb()`](https://ready4-dev.github.io/compendium/reference/make_input_lineage_diff_tb.md)
  : Diff two workbook snapshots for Report 1 (Input Lineage)
- [`make_intervention_menu_tb()`](https://ready4-dev.github.io/compendium/reference/make_intervention_menu_tb.md)
  : Build Standardised Intervention Menu Table
- [`make_intl_qa_audit_ls()`](https://ready4-dev.github.io/compendium/reference/make_intl_qa_audit_ls.md)
  : Run International Cohort QA Audit
- [`make_joined_catalogue_tb()`](https://ready4-dev.github.io/compendium/reference/make_joined_catalogue_tb.md)
  : Build Joined Master and Study Metadata Catalogue
- [`make_landscape_ref_docx()`](https://ready4-dev.github.io/compendium/reference/make_landscape_ref_docx.md)
  : Generate Landscape Word Reference Document
- [`make_macro_index_tb()`](https://ready4-dev.github.io/compendium/reference/make_macro_index_tb.md)
  : Build Country-Year Macroeconomic Price and PPP Index Table
- [`make_match_to_ext_bounds()`](https://ready4-dev.github.io/compendium/reference/make_match_to_ext_bounds.md)
  : Match Master Evaluations to Extended Cost or Outcome Bounds
- [`make_new_data_diagnostics_ls()`](https://ready4-dev.github.io/compendium/reference/make_new_data_diagnostics_ls.md)
  : Build New Data Cut Diagnostic Bundle
- [`make_nominations_dist_tb()`](https://ready4-dev.github.io/compendium/reference/make_nominations_dist_tb.md)
  : Build Nominations Distribution Summary Table
- [`make_non_aus_intl_tb()`](https://ready4-dev.github.io/compendium/reference/make_non_aus_intl_tb.md)
  : Filter Non-Australian International Comparisons
- [`make_override_audit_tb()`](https://ready4-dev.github.io/compendium/reference/make_override_audit_tb.md)
  : Audit qa_overrides_37_tb against visual_compare_tb for silent misses
  (Report 1)
- [`make_paper_conversion_tb()`](https://ready4-dev.github.io/compendium/reference/make_paper_conversion_tb.md)
  : Compute Paper-Level PPP and CPI Conversion Factors
- [`make_paper_metadata_tb()`](https://ready4-dev.github.io/compendium/reference/make_paper_metadata_tb.md)
  : Build Deduplicated Paper-Level Metadata Table
- [`make_pf_summary_level_tb()`](https://ready4-dev.github.io/compendium/reference/make_pf_summary_level_tb.md)
  : Build Prevention First Summary Table at Specified Grouping Level
- [`make_policy_grid_ls()`](https://ready4-dev.github.io/compendium/reference/make_policy_grid_ls.md)
  : Build Report 3 Policy Sensitivity Envelope from cached cohorts
- [`make_pooled_ce_analysis_ls()`](https://ready4-dev.github.io/compendium/reference/make_pooled_ce_analysis_ls.md)
  : Run Pooled Cost-Effectiveness Synthesis Pipeline
- [`make_ppp_cpi_harmonised_ls()`](https://ready4-dev.github.io/compendium/reference/make_ppp_cpi_harmonised_ls.md)
  : Harmonise Costs and Cost-Effectiveness Estimates via PPP and CPI
- [`make_reporting_master_tb()`](https://ready4-dev.github.io/compendium/reference/make_reporting_master_tb.md)
  : Assemble Clean Stage 1 Reporting Master Table
- [`make_result_classification()`](https://ready4-dev.github.io/compendium/reference/make_result_classification.md)
  : Classify Raw Cost-Effectiveness Result Labels
- [`make_reviewer_guide_html()`](https://ready4-dev.github.io/compendium/reference/make_reviewer_guide_html.md)
  : Build Interactive HTML Reviewer Guide Header
- [`make_row_footnote_labels_chr()`](https://ready4-dev.github.io/compendium/reference/make_row_footnote_labels_chr.md)
  : Build Row-Level Footnote Marker Strings
- [`make_scaled_numeric_values()`](https://ready4-dev.github.io/compendium/reference/make_scaled_numeric_values.md)
  : Apply Unit Scale Multipliers to Numeric Values
- [`make_sec_a_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_a_ce_chr.md)
  : Apply Section A Dominant and Dominated Classification Rules
- [`make_sec_b_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_b_ce_chr.md)
  : Apply Section B Threshold-Free Classification Rules
- [`make_sec_c_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_c_ce_chr.md)
  : Apply Section C Non-Inferiority and Cost-Minimisation Rules
- [`make_sec_d_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_d_ce_chr.md)
  : Apply Section D Willingness-to-Pay Threshold Classification Rules
- [`make_side_by_side_pf_tb()`](https://ready4-dev.github.io/compendium/reference/make_side_by_side_pf_tb.md)
  : Build Side-by-Side Cohort Comparison Table
- [`make_stage1_master_ls()`](https://ready4-dev.github.io/compendium/reference/make_stage1_master_ls.md)
  : Assemble Stage 1 Master Evaluation Bundle
- [`make_stage1_ontology_ls()`](https://ready4-dev.github.io/compendium/reference/make_stage1_ontology_ls.md)
  : Build Stage 1 Parsing and Normalisation Ontology
- [`make_stage1_triage_ls()`](https://ready4-dev.github.io/compendium/reference/make_stage1_triage_ls.md)
  : Build Stage 1 Diagnostic Triage Bundle
- [`make_stage_attrition_tb()`](https://ready4-dev.github.io/compendium/reference/make_stage_attrition_tb.md)
  : Track row attrition from visual_compare_tb to classified_tb (Report
  1)
- [`make_study_meta_tb()`](https://ready4-dev.github.io/compendium/reference/make_study_meta_tb.md)
  : Resolve Study-Level Currency and Price Year Metadata
- [`make_styled_9col_tb()`](https://ready4-dev.github.io/compendium/reference/make_styled_9col_tb.md)
  : Build Styled 9-Column Summary Table
- [`make_styled_html_tb()`](https://ready4-dev.github.io/compendium/reference/make_styled_html_tb.md)
  : Build Styled HTML Catalogue Table
- [`make_summary_dt()`](https://ready4-dev.github.io/compendium/reference/make_summary_dt.md)
  : Build Interactive Summary DataTable Widget
- [`make_summary_of_extra_col()`](https://ready4-dev.github.io/compendium/reference/make_summary_of_extra_col.md)
  : Summarise Unique Values in an Auxiliary Vector
- [`make_unmatched_ext_audit_tb()`](https://ready4-dev.github.io/compendium/reference/make_unmatched_ext_audit_tb.md)
  : Audit Unmatched Extended Cost and Outcome Candidates
- [`make_vc_pipeline_config_ls()`](https://ready4-dev.github.io/compendium/reference/make_vc_pipeline_config_ls.md)
  : Build Visual-Comparison Pipeline Configuration
- [`make_visual_compare_dt()`](https://ready4-dev.github.io/compendium/reference/make_visual_compare_dt.md)
  : Build Interactive Visual-Comparison DataTable Widget
- [`make_visual_compare_tb()`](https://ready4-dev.github.io/compendium/reference/make_visual_compare_tb.md)
  : Build Row-Level Visual Comparison Table
- [`make_warning_flagged_candidates_tb()`](https://ready4-dev.github.io/compendium/reference/make_warning_flagged_candidates_tb.md)
  : Extract Warning-Flagged Candidate Rows

## Inspect and Print Records

Console inspection helpers for paper-level audit triage.

- [`print_ee_type_audit()`](https://ready4-dev.github.io/compendium/reference/print_ee_type_audit.md)
  : Print an EE-type deduplication audit summary to console
- [`print_paper()`](https://ready4-dev.github.io/compendium/reference/print_paper.md)
  : Print Full Diagnostic Audit Trace for a Single Paper

## Read Raw Inputs

Functions for ingesting source workbooks and override files.

- [`read_eag_inputs_ls()`](https://ready4-dev.github.io/compendium/reference/read_eag_inputs_ls.md)
  : Read Raw EAG Workbooks, Classifications, Effectiveness Reviews, and
  Overrides

## Transform and Normalise Data

Text expansion, taxonomy harmonisation, unit deduplication, and override
application.

- [`transform_aus_inter_descriptions()`](https://ready4-dev.github.io/compendium/reference/transform_aus_inter_descriptions.md)
  : Classify Australian Intervention Descriptions Into Standardized
  Categories

- [`transform_cost_outcome_uncertainty_bounds()`](https://ready4-dev.github.io/compendium/reference/transform_cost_outcome_uncertainty_bounds.md)
  : Parse Incremental Cost and Outcome Uncertainty Bounds From Text

- [`transform_horizon_key_chr()`](https://ready4-dev.github.io/compendium/reference/transform_horizon_key_chr.md)
  : Normalise time-horizon strings for comparison-key matching

- [`transform_master_uncertainty_bounds()`](https://ready4-dev.github.io/compendium/reference/transform_master_uncertainty_bounds.md)
  :

  Parse Cost-Effectiveness Uncertainty Bounds From `Final_Result_Text`

- [`transform_master_with_ext_cost_outcome_ci()`](https://ready4-dev.github.io/compendium/reference/transform_master_with_ext_cost_outcome_ci.md)
  : Enrich Master Evaluations With Extended Cost, Outcome, and CE Bounds

- [`transform_reviewer_ce()`](https://ready4-dev.github.io/compendium/reference/transform_reviewer_ce.md)
  : Normalize Multi-Line or Numbered Reviewer Cost-Effectiveness Labels

- [`transform_single_reviewer_ce_chr()`](https://ready4-dev.github.io/compendium/reference/transform_single_reviewer_ce_chr.md)
  : Normalize a Single Reviewer Cost-Effectiveness Judgment String

- [`transform_strip_word_numpr()`](https://ready4-dev.github.io/compendium/reference/transform_strip_word_numpr.md)
  :

  Strip Automatic Heading Numbering XML Nodes From an Unpacked `.docx`
  Directory

- [`transform_to_attached_costs()`](https://ready4-dev.github.io/compendium/reference/transform_to_attached_costs.md)
  : Attach Sequence-Linked and Guarded Paper-Level Costs to Evaluation
  Units

- [`transform_to_attached_outcomes()`](https://ready4-dev.github.io/compendium/reference/transform_to_attached_outcomes.md)
  : Attach Unambiguous Incremental Outcomes to Evaluation Units

- [`transform_to_chosen_ce_source()`](https://ready4-dev.github.io/compendium/reference/transform_to_chosen_ce_source.md)
  : Select Summary vs. Extended Cost-Effectiveness Values Per Evaluation
  Slice

- [`transform_to_clean_code_str()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_code_str.md)
  : Clean and Standardize Domain Classification Code Strings

- [`transform_to_clean_menu_tb()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_menu_tb.md)
  : Clean Classification Columns on a Menu or Evidence Table

- [`transform_to_clean_pipe_tokens_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_pipe_tokens_chr.md)
  : Deduplicate and Normalize Pipe-Delimited Token Strings

- [`transform_to_clean_single_desc()`](https://ready4-dev.github.io/compendium/reference/transform_to_clean_single_desc.md)
  : Strip Leading Arm Numbers and Category Prefixes From Intervention
  Descriptions

- [`transform_to_deduplicated_units()`](https://ready4-dev.github.io/compendium/reference/transform_to_deduplicated_units.md)
  : Deduplicate Evaluation Rows to Unique Analytical Grain Units

- [`transform_to_expand_categorical_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_categorical_results.md)
  : Expand Parenthetical Categorical Results Into Separate Rows

- [`transform_to_expand_ce_statistics()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_ce_statistics.md)
  : Expand Multi-Statistic Cost-Effectiveness Text Blocks Into Long Rows

- [`transform_to_expand_numbered_items()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_numbered_items.md)
  :

  Expand Parenthetically Numbered Items `(1)`, `(2)`, ... Into Separate
  Rows

- [`transform_to_expand_perspectives()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_perspectives.md)
  : Expand Multi-Perspective Result Blocks Into Separate Rows

- [`transform_to_expand_pf_tokens()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_pf_tokens.md)
  : Expand Planning Framework tokens dataset

- [`transform_to_expand_result_dimensions()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_result_dimensions.md)
  : Expand Semicolon-Delimited Outcome Dimensions Into Separate Rows

- [`transform_to_expand_temporal_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_temporal_results.md)
  : Expand Multi-Horizon Temporal Result Segments Into Separate Rows

- [`transform_to_expand_unnumbered_perspectives()`](https://ready4-dev.github.io/compendium/reference/transform_to_expand_unnumbered_perspectives.md)
  : Expand Unnumbered Rows Containing Inline Perspective Labels

- [`transform_to_extract_categorical_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_categorical_results.md)
  : Extract Parenthetical Categorical Results Into a List-Column

- [`transform_to_extract_ce_perspective()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_ce_perspective.md)
  : Extract Single Study Perspective Label and Strip Matched Prefix From
  Text

- [`transform_to_extract_ci_text()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_ci_text.md)
  : Extract Lower and Upper Confidence Interval Text Spans

- [`transform_to_extract_ci_values()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_ci_values.md)
  : Parse Numeric Values, Statuses, and Scale Multipliers From CI Bound
  Strings

- [`transform_to_extract_costs()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_costs.md)
  : Extract Incremental Cost Blocks and Numeric Values From Free Text

- [`transform_to_extract_dimension_text()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_dimension_text.md)
  : Extract Outcome-Dimension-Specific Substrings From Multi-Dimension
  Text

- [`transform_to_extract_point_estimate_text()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_point_estimate_text.md)
  : Extract Point-Estimate Substring Preceding Confidence Intervals

- [`transform_to_extract_result_dimensions()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_result_dimensions.md)
  : Detect Outcome Dimensions Across Multiple Text Columns

- [`transform_to_extract_result_status()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_result_status.md)
  : Classify Result Text Into Qualitative or Numeric Status Categories

- [`transform_to_extract_result_value()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_result_value.md)
  : Extract Numeric Point Estimate Value and Unit Scale From Result Text

- [`transform_to_extract_temporal_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_temporal_results.md)
  : Extract Time-Horizon-Specific Result Substrings Into a List-Column

- [`transform_to_extract_trailing_text()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_trailing_text.md)
  : Split Trailing Secondary Statistic Blocks Off Primary Result Text

- [`transform_to_fill_statistic_type()`](https://ready4-dev.github.io/compendium/reference/transform_to_fill_statistic_type.md)
  :

  Backfill Missing `Statistic_Type` From Pre-Item Header Text

- [`transform_to_flag_complex_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_flag_complex_results.md)
  : Flag Rows Requiring Multi-Dimension, Horizon, or Subgroup Expansion

- [`transform_to_harmonize_pf_taxonomy()`](https://ready4-dev.github.io/compendium/reference/transform_to_harmonize_pf_taxonomy.md)
  : Harmonize Planning Framework Categories and SPT Codes on
  Classification Tables

- [`transform_to_harmonized_ce_menu_tb()`](https://ready4-dev.github.io/compendium/reference/transform_to_harmonized_ce_menu_tb.md)
  : Re-Aggregate Harmonized Cost-Effectiveness Menu Counts Across
  Canonical PF Labels

- [`transform_to_norm_intv_type_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_norm_intv_type_chr.md)
  : Normalize Intervention Subtype / SPT Token Strings

- [`transform_to_norm_pf_cat_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_norm_pf_cat_chr.md)
  : Normalize Planning Framework Category Labels Against Target Taxonomy

- [`transform_to_normalize_metric_boundary()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalize_metric_boundary.md)
  : Normalize Cost or Outcome Confidence Interval Boundary Status
  Strings

- [`transform_to_normalize_time_horizons()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalize_time_horizons.md)
  : Standardize Time Horizon Labels on a Data Frame

- [`transform_to_normalized_inter_desc_code()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalized_inter_desc_code.md)
  : Canonicalize Intervention Description Category Codes

- [`transform_to_normalized_pf_token()`](https://ready4-dev.github.io/compendium/reference/transform_to_normalized_pf_token.md)
  : Canonicalize a Single Planning Framework Taxonomy Token

- [`transform_to_parse_codebook()`](https://ready4-dev.github.io/compendium/reference/transform_to_parse_codebook.md)
  : Parse a Two-Column Excel Codebook Sheet Into Domain-Normalized
  Lookup Rows

- [`transform_to_resolved_perspectives()`](https://ready4-dev.github.io/compendium/reference/transform_to_resolved_perspectives.md)
  :

  Resolve `Final_Perspective` From Result-Level and Study-Level
  Perspectives

- [`transform_to_scaled_final_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_scaled_final_results.md)
  : Coalesce and Unit-Scale Final Point Estimates, Confidence Bounds,
  and Text

- [`transform_to_sentence_cap()`](https://ready4-dev.github.io/compendium/reference/transform_to_sentence_cap.md)
  : Capitalize the First Character of Non-Empty Strings

- [`transform_to_split_pf_categories_chr()`](https://ready4-dev.github.io/compendium/reference/transform_to_split_pf_categories_chr.md)
  : Split Multi-Category Slash-Delimited PF Strings Into Pipe-Delimited
  Tokens

- [`transform_to_strip_category_prefix()`](https://ready4-dev.github.io/compendium/reference/transform_to_strip_category_prefix.md)
  : Strip Known Category Header Prefixes Before Colon Delimiters

- [`transform_to_strip_leading_arm_num()`](https://ready4-dev.github.io/compendium/reference/transform_to_strip_leading_arm_num.md)
  :

  Strip Leading Arm Index Numbers `(1)`, `1)`, or `1.` From Descriptions

- [`transform_to_strip_trailing_plus()`](https://ready4-dev.github.io/compendium/reference/transform_to_strip_trailing_plus.md)
  :

  Strip Trailing `"+"` Suffix From Intervention or Disorder Codes

- [`transform_with_he_qa_overrides()`](https://ready4-dev.github.io/compendium/reference/transform_with_he_qa_overrides.md)
  : Apply Manual Field-Level Quality Assurance Overrides to the Master
  Table

- [`transform_word_toc()`](https://ready4-dev.github.io/compendium/reference/transform_word_toc.md)
  :

  Insert a Formatted Table of Contents Into a Rendered Word `.docx` File

## Update Pipeline Tables

Functions that enrich, filter, and harmonise input and catalogue tables.

- [`update_input_data_ls()`](https://ready4-dev.github.io/compendium/reference/update_input_data_ls.md)
  : Apply Schema Aliases and Row Identifiers to Raw Input Sheets
- [`update_intl_raw_ls()`](https://ready4-dev.github.io/compendium/reference/update_intl_raw_ls.md)
  : Prepare International Summary and Extended Tables for Stage 1
  Extraction
- [`update_master_with_passthrough_meta()`](https://ready4-dev.github.io/compendium/reference/update_master_with_passthrough_meta.md)
  : Attach Unambiguous Passthrough Metadata Columns to the Master Table
- [`update_to_clean_filtered_catalogue_tb()`](https://ready4-dev.github.io/compendium/reference/update_to_clean_filtered_catalogue_tb.md)
  : Filter and Prepare Value Catalogue Rows by Perspective,
  Completeness, and QA
- [`update_to_filter_intl()`](https://ready4-dev.github.io/compendium/reference/update_to_filter_intl.md)
  : Normalize and Deduplicate International Cost-Effectiveness Results
- [`update_to_normalized_list()`](https://ready4-dev.github.io/compendium/reference/update_to_normalized_list.md)
  : Deduplicate and Sort Pattern Vectors Longest-First Within a Named
  List

## Validate Inputs and Outputs

Schema checks, cross-sheet parity audits, CI/direction checks, and
regression tests.

- [`validate_cost_direction_signs()`](https://ready4-dev.github.io/compendium/reference/validate_cost_direction_signs.md)
  : Flag Rows Where Cost Text Indicates Savings but Numeric Cost Is
  Positive
- [`validate_cross_sheet_alignment()`](https://ready4-dev.github.io/compendium/reference/validate_cross_sheet_alignment.md)
  : Validate Cross-Sheet Row Alignment Between Summary and Extended
  Workbooks
- [`validate_extended_column_boundary()`](https://ready4-dev.github.io/compendium/reference/validate_extended_column_boundary.md)
  : Check Column-Level Token Overlap Across Paired Summary and Extended
  Fields
- [`validate_input_schema()`](https://ready4-dev.github.io/compendium/reference/validate_input_schema.md)
  : Validate Raw Input Sheets Against the Pipeline Schema Contract
- [`validate_is_cost_ratio()`](https://ready4-dev.github.io/compendium/reference/validate_is_cost_ratio.md)
  : Detect Cost-Per-Outcome Ratio Phrases in Cost Text
- [`validate_is_outcome_ratio()`](https://ready4-dev.github.io/compendium/reference/validate_is_outcome_ratio.md)
  : Detect Ratio Phrases in Outcome Text
- [`validate_logical_flags()`](https://ready4-dev.github.io/compendium/reference/validate_logical_flags.md)
  : Assert That a Logical Flag Vector Contains No Missing Values
- [`validate_master_table()`](https://ready4-dev.github.io/compendium/reference/validate_master_table.md)
  : Run Structural Error and Plausibility Warning Checks on the Master
  Table
- [`validate_missing_core_fields()`](https://ready4-dev.github.io/compendium/reference/validate_missing_core_fields.md)
  : Summarize Missingness Counts and Percentages Across Core Master
  Fields
- [`validate_multi_arm_and_pipe_rows()`](https://ready4-dev.github.io/compendium/reference/validate_multi_arm_and_pipe_rows.md)
  : Extract Multi-Arm, Pipe-Delimited, or Ambiguous-Tie Rows for Manual
  Review
- [`validate_non_target_currency()`](https://ready4-dev.github.io/compendium/reference/validate_non_target_currency.md)
  : Check Whether Currency Codes Differ From the Target Currency
- [`validate_pipeline_regression()`](https://ready4-dev.github.io/compendium/reference/validate_pipeline_regression.md)
  : Run Regression Assertions on Normalized Pipeline Output
- [`validate_scaled_ci_bounds()`](https://ready4-dev.github.io/compendium/reference/validate_scaled_ci_bounds.md)
  : Validate Scaled Confidence Interval Bounds

## Write Reports and Bundles

Exporters for CSV/RDS bundles, interactive DT HTML reports, and EAG
menus.

- [`write_ce_9col_html_report()`](https://ready4-dev.github.io/compendium/reference/write_ce_9col_html_report.md)
  : Write a 9-Column Classified Value Catalogue Interactive HTML Report
- [`write_ce_classified_out()`](https://ready4-dev.github.io/compendium/reference/write_ce_classified_out.md)
  : Write Classified Value Catalogue CSV, RDS, and Summary CSV Files
- [`write_eag_intervention_menu()`](https://ready4-dev.github.io/compendium/reference/write_eag_intervention_menu.md)
  : Render EAG Intervention Menu Reports in PDF, Word, and HTML Formats
- [`write_hq_inter_divergence_html()`](https://ready4-dev.github.io/compendium/reference/write_hq_inter_divergence_html.md)
  : Write High-Quality Intervention Divergence HTML Report
- [`write_named_csv_ls()`](https://ready4-dev.github.io/compendium/reference/write_named_csv_ls.md)
  : Write a Named List of Data Frames to Individual CSV Files
- [`write_pf_summaries_outputs()`](https://ready4-dev.github.io/compendium/reference/write_pf_summaries_outputs.md)
  : Export Planning Framework Summary CSVs, RDS, and Tabbed Interactive
  HTML
- [`write_rds_bundle()`](https://ready4-dev.github.io/compendium/reference/write_rds_bundle.md)
  : Save an R Object Bundle to RDS Creating Parent Directories
  Automatically
- [`write_validation_workbook()`](https://ready4-dev.github.io/compendium/reference/write_validation_workbook.md)
  : Export Reports 1-3 as a reviewer-ready Excel action log
- [`write_vc_pipeline_outputs()`](https://ready4-dev.github.io/compendium/reference/write_vc_pipeline_outputs.md)
  : Export Full Value Catalogue Pipeline CSV, RDS, HTML, and PF Summary
  Deliverables
- [`write_visual_compare_html()`](https://ready4-dev.github.io/compendium/reference/write_visual_compare_html.md)
  : Write Standalone Interactive Visual QA Comparison HTML Report
