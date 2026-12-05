Reproduction files for:
Singleton AL, et al. "Network structure and rapid HIV transmission among people who
inject drugs: A simulation-based analysis." Epidemics 2021;34:100426.

These are the files for the final (revised) set of 2,000 TITAN runs, from which the
1,000 published runs were selected. Shared for course use only; please do not
redistribute without permission.

------------------------------------------------------------------------------------
01_model_config/
  TITAN_parameters_final_run.yml    TITAN (Python) parameter file used for all 2,000
                                     runs. The exact TITAN commit was not recorded.
  run_ids_and_population_ids.json    One line per run: run_id and pop_id.

02_analysis_dataset/
  analysis_dataset_all_2000_runs.csv One row per run, ALL 2,000 runs before filtering:
                                     seeds, network measures, initial-infection
                                     measures, outcome, ART months, and filter flags.
  published_1000_run_ids.txt         The 1,000 runs used in the paper, in the order
                                     they were selected.

03_raw_model_outputs/
  monthly_report_by_run_and_stratum.txt
        TITAN basicReport: one row per run x month (t = 0-60) x sex type x drug type.
        Columns include rseed/pseed (the seeds for each run), HIV, Dx, ART, Incid.
  HIV_positive_count_at_month60_per_run.csv
        The outcome used in the paper ("cumulative incident infections"): the sum of
        the HIV column at t = 60, i.e. HIV-positive agents at month 60, INCLUDING the
        initial infection.
  network_metrics_per_run_unfiltered.txt
        Raw output of script 1 (no header; column names are in script 3 and in the
        analysis dataset).
  degree_distributions/              Realized degree counts per run (all ties; sex-only,
                                     injection-only and sex+injection ties in the
                                     main component). Used for Fig. 2 and Figs. S4-S6.
  network_edgelists_t0/              Network at t = 0 for each run (2,000 files).
        Each row is one tie: agent1 fields | agent2 fields | tie type.
        Agent fields: id, age, sex type, drug type, race, HIV status, then a second
        flag that is True for exactly one HIV-positive agent per run (the initial
        infection). Tie type is the text after the last "|": Sex, Inj or SexInj.

04_analysis_scripts/  (run in this order; file paths inside are hard-coded to the
                       original machine and need to be edited)
  1_compute_network_metrics_from_edgelist.py   Network measures per edgelist (networkx;
                                               Python 2.7). Run on each edgelist file.
  2_compute_HIV_count_at_month60.py            Outcome per run from the monthly report.
  3_filter_runs_and_make_figures_2_3.R         Run selection (see below) and Figs 2-3.
  4_table2_and_figure1_percentiles.R           Table 2 and Figure 1.
  5_degree_distribution_figures.R              Degree-distribution figures.
  6_ART_coverage_share_46.7_vs_2.9.R           The 46.7% / 2.9% ART result.

05_observed_network_summary/
  observed_network_metrics_Table2_values.txt   Network measures of the observed Scott
                                               County network (aggregate values only,
                                               as reported in Table 2).

------------------------------------------------------------------------------------
How the published 1,000 runs were selected (script 3):
  1. Keep runs with 821-1,003 ties in the WHOLE network (unique agent pairs, all tie
     types, all components) and 379-461 agents with at least one tie.
  2. Of the 1,111 runs that pass, keep the first 1,000 in the row order of the network
     metrics file (file-system order, not seed order).
  The column in_published_1000 marks these runs. They reproduce the paper's numbers:
  nodes 385-435 (mean 421), ties 821-1,003 (mean 950), outcome 1-273 (median 156,
  SD 87.4), 23.1% of runs under 20.

Notes:
  - A leading "-" in a run ID became "_" in the edgelist filenames. The R scripts
    therefore match runs on characters 2-8 of the ID. The analysis dataset uses the
    true run IDs.
  - 46.7% / 2.9%: for each run-month (t = 0-60), ART / HIV was computed over all
    strata. The result is the share of run-months where this was >= 0.5, pooled over
    runs with < 20 vs >= 20 at month 60.
  - Script 3 also contains a line that drops runs with an outcome <= 20; the paper's
    headline statistics use all 1,000 runs.
