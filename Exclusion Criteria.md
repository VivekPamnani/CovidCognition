# Exclusion Criteria

1. First filter: 9 checks, any participant who fails 2 or more of these checks is excluded.
   1. n = 3. For nback_time, stroop_time, mst_time, we filter based on z-score >= 2.
   2. n = 5. For task scores, we filter based on IQR (box-plot).
   3. n = 1. Bogus question
2. Second filter: Checks if participant claimed to have tested positive for COVID-19 but also suspected never to have had COVID.
3. Third filter: If participant provided a spurious year of vaccination, even after checking from the CoWin website, we exclude them.
4. Fourth filter: If participant provided vaccination month preceding the infection month, but later claims to have experienced COVID-19 symptoms before the vaccination, we exclude them.
5. Fifth filter:
   1. People who claimed to have mild severity of COVID-19 but report either medication severity as 3, 4, 5, 7, or 8 (these are ventilator/ICU/hospitalization related treatments).
   2. People who claimed to have moderate severity of COVID-19 but report either medication severity of 7 (ventilator).

## Numbers
Starting with 256 participants.

1. 7 failed the first filter.
2. 16 failed the second filter.
3. 7 failed the third filter.
4. 2 failed the fourth filter.
5. 7 failed the fifth filter.

Ended with 217 participants.

# Additional Notes
1. For vaccine analysis, we can also check the protective effect of vaccines on the participants by looking at the reported COVID infection severity.
