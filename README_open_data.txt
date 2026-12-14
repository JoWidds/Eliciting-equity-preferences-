Equity preferences among One Health professionals: open choice data
=====================================================================

File: equity_choices_open_data.csv
One row per answered choice question: 109 respondents, 2,266 choices (21 questions each; 23 left unanswered).

To protect respondents' anonymity, this file contains no recruitment route or site, no dates and no
demographic information (age, gender, years of experience, own health), and respondent numbers are
random. Demographic variables, which are needed only for the covariate model (Table 3) and Figure 1,
are available from the authors on reasonable request, subject to ethical approval.

The file reproduces all other results: the CES and Kolm estimates (main text and S2 Appendix,
Tables S2.2 and S2.3), the choice patterns and Figure 2, and the comparison of stated and revealed
preferences. To run the S2 Appendix code on it, change the file name in its read.csv() line.

Variables
---------
id                Respondent number (random; 1-109)
survey_version    early = the two earliest survey versions (pilot and World One Health Congress, 31 respondents),
                  which asked stated preference as a three-option question, did not ask q2, and showed QALY values
                  one-tenth as large; later = all other versions (78 respondents)
scenario          X, Y or Z: increasingly large disparity in baseline QALYs between the two groups
question          1-7 (the same seven questions in each scenario)
q                 Programme chosen: 0 = Programme A, 1 = Programme B
a1, v1            QALYs gained by the standard (a) and vulnerable (v) group under Programme A (always 10 and 10)
a2, v2            QALYs gained by the standard and vulnerable group under Programme B
a1t, v1t          Final health (baseline + gain) of the standard and vulnerable group under Programme A
a2t, v2t          Final health (baseline + gain) of the standard and vulnerable group under Programme B
                  Baselines: standard group 59; vulnerable group 48 (X), 33 (Y), 23 (Z). Values are on the scale of
                  the early versions; later versions showed all values ten times larger.
chose_more_equal  1 if the option with the more equal final distribution was chosen (in every question this was
                  also the option with the smaller total health gain)
q1_agree          Agreement with "I prefer a health programme that minimises inequities ... I am willing to accept
                  a reduction in total health gains (efficiency) in order to prioritise this":
                  5 = strongly agree, 4 = somewhat agree, 3 = neither, 2 = somewhat disagree, 1 = strongly disagree
                  (later versions only; blank in early versions)
q1_three_option   Preferred statement in the early versions: Maximise efficiency; Trade some efficiency for
                  equality; Maximise equality (blank in later versions)
q2_not_aware      Agreement with "Before participating in this survey, I was not aware of the concept of equity in
                  a One Health context": 5 = strongly agree ... 1 = strongly disagree (later versions only)

