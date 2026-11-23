# print.sim_design output is stable

    Code
      print(design)
    Output
      sim_design object
        Number of conditions: 12
        Models              : model-a, model-b
        Items               : 3
        System Prompts      : 1
        Factors:
          example: 2 levels: none, anchor

# print.sim_result output is stable

    Code
      print(res)
    Output
      sim_result object
        Number of conditions : 12
        Rows                 : 24
        Columns              : 18
        Models               : model-a, model-b
        Items                : 3
        Factors:
          example: 2 levels: none, anchor
        Iterations           : 2
        Total failed calls   : 1 of 24 (4.2%); see failure_reason, failure_response
        Duration             : <time>

# summary.sim_result output is stable

    Code
      summary(res)
    Output
      Summary of simulation
      ---------------------
        Package   : llmsim <version>
        R         : <R version>
        Run       : <time>
        Duration  : <time>
        Items     : 3
        Iterations: 2
        Models    : model-a, model-b
        Factors:
          example: 2 levels: none, anchor
      
      Missingness report:
         model example n n_na n_out_of_range na_rate flagged
       model-a    none 6    1              0   0.167    TRUE
       model-a  anchor 6    0              0   0.000   FALSE
       model-b    none 6    0              0   0.000   FALSE
       model-b  anchor 6    0              0   0.000   FALSE
      
      Summary statistics (across all items):
        column      mean  med   sd   se       95% CI 
        rating      3.04 3.00 1.43 0.30 [2.46, 3.63] 
      
      Per-factor breakdowns:
      
        Factor: model (2 levels)
          column      level    mean  med   sd   se       95% CI 
          rating      model-a  2.82 3.00 1.40 0.42 [1.99, 3.65] 
          rating      model-b  3.25 3.50 1.48 0.43 [2.41, 4.09] 
      
      
        Factor: example (2 levels)
          column      level   mean  med   sd   se       95% CI 
          rating      none    2.91 3.00 1.45 0.44 [2.05, 3.76] 
          rating      anchor  3.17 3.00 1.47 0.42 [2.34, 4.00] 
      
      
      Slimmed factors (text that was abbreviated to shorter labels):
        example              2 levels
      

# print.cost_summary output is stable

    Code
      print(llmsim::cost_summary(res))
    Output
      Cost summary
        group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
      -----------------------------------------------------------------------------------------------------------------------------
        model-a                    12           11        220          44     $0.0110    $0.0010            NA       1.1s      0.1s
        model-b                    12           12        240          48     $0.0120    $0.0010            NA       1.2s      0.1s
        Total                      24           23        460          92     $0.0230    $0.0010            NA       2.3s      0.1s
      -----------------------------------------------------------------------------------------------------------------------------
      
      Extrapolated costs (Total x factor)
        factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
      -----------------------------------------------------------------------------------------------------------------------------
        2x                         48           46        920         184     $0.0480    $0.0010            NA       4.6s      0.1s
        5x                        120          115      2,300         460     $0.1200    $0.0010            NA      11.5s      0.1s
        10x                       240          230      4,600         920     $0.2400    $0.0010            NA      23.0s      0.1s
      -----------------------------------------------------------------------------------------------------------------------------
      
      Wall-clock time: <time>

# print of a combined result is stable

    Code
      print(combined)
    Output
      sim_result object
        Number of conditions : 24
        Rows                 : 48
        Columns              : 19
        Models               : model-a, model-b
        Simulations          : 2
          sim 1: 3 items, 2 iterations, 24 rows
          sim 2: 3 items, 2 iterations, 24 rows
        Factors:
          example: 2 levels: none, anchor
        Total failed calls   : 2 of 48 (4.2%); see failure_reason, failure_response
        Durations            : <time>

