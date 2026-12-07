"""Rebuild lab10/lab10_instr.xlsx (sheets: Lab 10 Key, Data, By Hand (Lecture)).

Run from the repo root:   python3 scripts/build_lab10_xlsx.py
Needs: xlsxwriter, and Rscript on the PATH. Statistics come from R (matching lab10_instr.qmd and the
lec12 by-hand example) and are written as cached values next to live Excel formulas.

Excel has no studentized-range (Tukey) function, so the Tukey critical q and the adjusted p-values are
constants copied from R (clearly labelled); the differences, intervals, and decisions are live formulas.
Data layout on the Data sheet: column A = method, column B = score; Video rows 2-16, Textbook 17-31,
Flashcards 32-46 (same order as the R data frame).
"""
import subprocess, xlsxwriter

R_CODE = """
set.seed(seed = 123)
d <- data.frame(
  method = rep(x = c("Video", "Textbook", "Flashcards"), each = 15),
  score = c(rnorm(n = 15, mean = 7.5, sd = 1), rnorm(n = 15, mean = 6.5, sd = 1.2), rnorm(n = 15, mean = 8.0, sd = 0.8)))
fit <- aov(formula = score ~ method, data = d)
tk <- TukeyHSD(x = fit, which = "method")$method
ss <- summary(fit)[[1]][["Sum Sq"]]
cat("SCORES=", paste(sprintf("%.16g", d$score), collapse = ","), "\\n", sep = "")
for (g in c("Video", "Textbook", "Flashcards")) {
  x <- d$score[d$method == g]
  cat(sprintf("%s_mean=%.16g\\n%s_sd=%.16g\\n", g, mean(x), g, sd(x)))
}
cat(sprintf("qcrit=%.16g\\n", qtukey(p = 0.95, nmeans = 3, df = 42)))
for (rn in rownames(tk)) cat(sprintf("TK|%s|%.16g|%.16g|%.16g|%.16g\\n", rn, tk[rn, 1], tk[rn, 2], tk[rn, 3], tk[rn, 4]))
cat(sprintf("ssb=%.16g\\nsse=%.16g\\n", ss[1], ss[2]))
"""

def r_values():
    out = subprocess.run(["Rscript", "-e", R_CODE], capture_output=True, text=True, check=True).stdout
    V = {"TK": {}}
    for line in out.splitlines():
        if line.startswith("SCORES="):
            V["scores"] = [float(z) for z in line[7:].split(",")]
        elif line.startswith("TK|"):
            _, rn, a, b, c, p = line.split("|")
            V["TK"][rn] = dict(diff=float(a), lwr=float(b), upr=float(c), p=float(p))
        elif "=" in line:
            k, v = line.split("=", 1); V[k] = float(v)
    return V

V = r_values()
scores = V["scores"]
GROUPS = ["Video", "Textbook", "Flashcards"]
rows = {"Video": (2, 16), "Textbook": (17, 31), "Flashcards": (32, 46)}
# cached values computed in Python from the same data (R values cross-check these)
import statistics as st
gm = {g: st.mean(scores[rows[g][0] - 2:rows[g][1] - 1]) for g in GROUPS}
gs = {g: st.stdev(scores[rows[g][0] - 2:rows[g][1] - 1]) for g in GROUPS}
for g in GROUPS:
    assert abs(gm[g] - V[g + "_mean"]) < 1e-9 and abs(gs[g] - V[g + "_sd"]) < 1e-9, g
N, k = 45, 3
grand = st.mean(scores)
ssb = sum(15 * (gm[g] - grand) ** 2 for g in GROUPS)
sse = sum(sum((x - gm[g]) ** 2 for x in scores[rows[g][0] - 2:rows[g][1] - 1]) for g in GROUPS)
sst = sum((x - grand) ** 2 for x in scores)
assert abs(ssb - V["ssb"]) < 1e-9 and abs(sse - V["sse"]) < 1e-9
dfb, dfe = k - 1, N - k
msb, mse = ssb / dfb, sse / dfe
F = msb / mse
# p and critical F from R (cached only; the cells hold live F.DIST.RT / F.INV.RT)
cache = subprocess.run(["Rscript", "-e",
    f"cat(pf(q={F!r}, df1=2, df2=42, lower.tail=FALSE), qf(p=0.95, df1=2, df2=42), sep='\\n')"],
    capture_output=True, text=True, check=True).stdout.split()
pval, fcrit = float(cache[0]), float(cache[1])
eta = ssb / sst

wb = xlsxwriter.Workbook("lab10/lab10_instr.xlsx", {"use_future_functions": True})
title = wb.add_format({"bold": True, "font_size": 14}); note = wb.add_format({"italic": True, "font_color": "#555555"})
sec = wb.add_format({"bold": True, "bg_color": "#5C715E", "font_color": "white"})
hdr = wb.add_format({"bold": True, "bg_color": "#E4EAE4", "border": 1})
inp = wb.add_format({"bg_color": "#FFF2CC", "border": 1}); wrap = wb.add_format({"text_wrap": True, "valign": "top", "border": 1})
num = wb.add_format({"num_format": "0.0000", "valign": "top", "border": 1})
int_ = wb.add_format({"num_format": "0", "valign": "top", "border": 1})
txt = wb.add_format({"valign": "top", "border": 1, "bold": True, "text_wrap": True})

# ------------------------------------------------------------------ Data sheet
dw = wb.add_worksheet("Data")
dw.set_column("A:A", 14); dw.set_column("B:B", 12)
for c, h in zip("AB", ["method", "score"]): dw.write(f"{c}1", h, hdr)
i = 0
for g in GROUPS:
    for _ in range(15):
        dw.write(i + 1, 0, g); dw.write(i + 1, 1, scores[i]); i += 1
dw.write("D1", "R: set.seed(seed = 123); data.frame(method = rep(x = c(\"Video\", \"Textbook\", \"Flashcards\"), each = 15), "
         "score = c(rnorm(n = 15, mean = 7.5, sd = 1), rnorm(n = 15, mean = 6.5, sd = 1.2), rnorm(n = 15, mean = 8.0, sd = 0.8)))", note)

# ------------------------------------------------------------------ Key sheet
ws = wb.add_worksheet("Lab 10 Key")
ws.set_column("A:A", 46); ws.set_column("B:B", 18); ws.set_column("C:C", 62); ws.set_column("D:D", 70)
ws.write("A1", "Lab 10: Instructions and Walkthrough (Excel version)", title)
ws.write("A2", "Yellow cells are inputs; change them and every answer updates. Raw data are on the Data sheet.", note)
ws.merge_range("A4:D4", "Inputs: quiz scores for 3 study methods, 15 students each, one-way between-subjects ANOVA", sec)
for c, h in zip("ABCD", ["Quantity", "Value", "Note", "R object"]): ws.write(f"{c}5", h, hdr)
ws.write("A6", "Alpha", wrap); ws.write("B6", 0.05, inp); ws.write("C6", "Significance level", wrap); ws.write("D6", "alpha <- 0.05", wrap)
ws.write("A7", "Tukey critical q (3 groups, df = 42)", wrap); ws.write("B7", V["qcrit"], inp)
ws.write("C7", "Excel has no studentized-range function, so this value comes from R", wrap)
ws.write("D7", "qtukey(p = 0.95, nmeans = 3, df = 42)", wrap)
AL, QC = "$B$6", "$B$7"
rng = {g: f"Data!$B${rows[g][0]}:$B${rows[g][1]}" for g in GROUPS}
ALL = "Data!$B$2:$B$46"

def block(top, text, heads=("Step", "Result", "Explanation", "Equivalent in R (all arguments named)")):
    ws.merge_range(f"A{top}:D{top}", text, sec)
    for c, h in zip("ABCD", heads): ws.write(f"{c}{top+1}", h, hdr)
    return top + 2
def line(r, step, formula, val, expl, rcode, fmt=num):
    ws.write(f"A{r}", step, wrap); ws.write_formula(f"B{r}", formula, fmt, val); ws.write(f"C{r}", expl, wrap); ws.write(f"D{r}", rcode, wrap)
def decision(r, step, formula, val, expl, rcode):
    ws.write(f"A{r}", step, wrap); ws.write_formula(f"B{r}", formula, txt, val); ws.write(f"C{r}", expl, wrap); ws.write(f"D{r}", rcode, wrap)

# 1. group summaries (mini table: Group | Mean | SD | n)
r = block(9, "1. Group summaries", ("Group", "Mean", "SD", "n"))
g0 = r
for j, g in enumerate(GROUPS):
    rr = g0 + j
    ws.write(f"A{rr}", g, wrap)
    ws.write_formula(f"B{rr}", f"=AVERAGE({rng[g]})", num, gm[g])
    ws.write_formula(f"C{rr}", f"=STDEV.S({rng[g]})", num, gs[g])
    ws.write_formula(f"D{rr}", f"=COUNT({rng[g]})", int_, 15)
g1 = g0 + 2
r = g1 + 1
line(r, "Largest SD / smallest SD", f"=MAX(C{g0}:C{g1})/MIN(C{g0}:C{g1})", max(gs.values()) / min(gs.values()),
     "Homogeneity check: be cautious if this is more than about 2", "max(group_summary$sd) / min(group_summary$sd)")
r += 2

# 2. ANOVA by hand
r = block(r, "2. ANOVA by hand: SS, df, MS, F, p")
a = r
line(r, "Number of groups (k)", f"=COUNTA(A{g0}:A{g1})", 3, "Three study methods", "k <- 3", int_); kr = r; r += 1
line(r, "Total sample size (N)", f"=COUNT({ALL})", 45, "All 45 students", "N <- k * n_j", int_); nr = r; r += 1
line(r, "Grand mean", f"=AVERAGE({ALL})", grand, "Mean of all 45 scores", "grand_mean <- mean(x = study_data$score)"); gmr = r; r += 1
line(r, "SS between", f"=SUMPRODUCT(D{g0}:D{g1},(B{g0}:B{g1}-B{gmr})^2)", ssb,
     "SS_B = sum of n_j (group mean - grand mean)^2: each group mean's distance from the grand mean, squared, times its size",
     "ss_between <- sum(n_j * (group_summary$mean - grand_mean)^2)"); sbr = r; r += 1
line(r, "SS error (within)", f"=DEVSQ({rng['Video']})+DEVSQ({rng['Textbook']})+DEVSQ({rng['Flashcards']})", sse,
     "SS_E = every score's squared distance from its own group mean, added up (DEVSQ does that per group)",
     "ss_error <- sum((study_data$score - ave(x = study_data$score, study_data$method))^2)"); ser = r; r += 1
line(r, "SS total", f"=DEVSQ({ALL})", sst, "Every score's squared distance from the grand mean. SS_B + SS_E = SS_Total.",
     "sum((study_data$score - grand_mean)^2)"); str_ = r; r += 1
line(r, "df between", f"=B{kr}-1", dfb, "df_B = k - 1 = 3 - 1", "df_between <- k - 1", int_); dbr = r; r += 1
line(r, "df error", f"=B{nr}-B{kr}", dfe, "df_E = N - k = 45 - 3", "df_error <- N - k", int_); der = r; r += 1
line(r, "MS between", f"=B{sbr}/B{dbr}", msb, "MS_B = SS_B / df_B", "ms_between <- ss_between / df_between"); mbr = r; r += 1
line(r, "MS error", f"=B{ser}/B{der}", mse, "MS_E = SS_E / df_E", "ms_error <- ss_error / df_error"); mer = r; r += 1
line(r, "F = MS_B / MS_E", f"=B{mbr}/B{mer}", F, "Between-group variance over within-group variance", "f_value <- ms_between / ms_error"); fr = r; r += 1
line(r, "p-value", f"=F.DIST.RT(B{fr},B{dbr},B{der})", pval, "Area to the right of F in the F distribution",
     "pf(q = f_value, df1 = df_between, df2 = df_error, lower.tail = FALSE)"); pr = r; r += 1
line(r, "Critical F at alpha", f"=F.INV.RT({AL},B{dbr},B{der})", fcrit, "Reject H0 if F is larger than this",
     "qf(p = 0.95, df1 = df_between, df2 = df_error)"); fcr = r; r += 1
decision(r, "Decision", f'=IF(B{fr}>B{fcr},"Reject H0","Fail to reject H0")', "Reject H0",
         "F is far above the critical value and p < .05: the three means are not all equal",
         "summary(object = aov(formula = score ~ method, data = study_data))"); r += 1
line(r, "Eta squared = SS_B / SS_Total", f"=B{sbr}/B{str_}", eta, "Proportion of variability explained by study method (.14+ is large)",
     "eta_sq <- ss_between / (ss_between + ss_error)"); etr = r; r += 2

# 3. Tukey HSD
r = block(r, "3. Post hoc: Tukey's HSD (diff = first-named mean minus second-named)")
line(r, "Tukey standard error", f"=SQRT(B{mer}/2*(1/D{g0}+1/D{g0+1}))", (mse / 2 * (2 / 15)) ** 0.5,
     "sqrt(MS_E / 2 x (1/n1 + 1/n2)); the groups are equal in size, so it is the same for every pair", "sqrt(x = ms_error / 15)"); ter = r; r += 1
line(r, "Margin (q critical x SE)", f"={QC}*B{ter}", V["qcrit"] * (mse / 2 * (2 / 15)) ** 0.5,
     "Any difference larger than this is significant", "(see TukeyHSD() below)"); mgr = r; r += 1
margin = V["qcrit"] * (mse / 2 * (2 / 15)) ** 0.5
pairs = [("Textbook-Flashcards", g0 + 1, g0 + 2), ("Video-Flashcards", g0, g0 + 2), ("Video-Textbook", g0, g0 + 1)]
for name, a_, b_ in pairs:
    t = V["TK"][name]
    line(r, f"{name}: diff", f"=B{a_}-B{b_}", t["diff"], "First-named mean minus second-named mean",
         'TukeyHSD(x = anova_result, which = "method", conf.level = 0.95)'); dr = r; r += 1
    line(r, f"{name}: lower 95% limit", f"=B{dr}-B{mgr}", t["lwr"], "diff - margin", "(same call as above)"); r += 1
    line(r, f"{name}: upper 95% limit", f"=B{dr}+B{mgr}", t["upr"], "diff + margin", "(same call as above)"); r += 1
    line(r, f"{name}: adjusted p (from R)", f"={t['p']!r}", t["p"], "No Excel function for the Tukey p-value; copied from TukeyHSD()", "(same call as above)"); r += 1
    decision(r, f"{name}: significant?", f'=IF(ABS(B{dr})>B{mgr},"Significant","Not significant")',
             "Significant" if abs(t["diff"]) > margin else "Not significant",
             "Significant when the interval excludes 0 (|diff| > margin)", "(same call as above)"); r += 1
r += 1

# 4. APA + submit
r = block(r, "4. APA sentence")
def d2(x): return f"{x:.2f}"
apa = (f"Quiz scores differed by study method, F(2, 42) = {d2(F)}, p < .001, eta squared = {d2(eta).lstrip('0')}. Tukey's HSD showed that flashcards "
       f"(M = {d2(gm['Flashcards'])}, SD = {d2(gs['Flashcards'])}) and video lectures (M = {d2(gm['Video'])}, SD = {d2(gs['Video'])}) produced higher scores than the textbook "
       f"(M = {d2(gm['Textbook'])}, SD = {d2(gs['Textbook'])}), while flashcards and video did not differ.")
f = (f'="Quiz scores differed by study method, F("&B{dbr}&", "&B{der}&") = "&TEXT(B{fr},"0.00")&", "&IF(B{pr}<0.001,"p < .001","p = "&SUBSTITUTE(TEXT(B{pr},"0.000"),"0.","."))'
     f'&", eta squared = "&SUBSTITUTE(TEXT(B{etr},"0.00"),"0.",".")&". Tukey\'s HSD showed that flashcards (M = "&TEXT(B{g0+2},"0.00")&", SD = "&TEXT(C{g0+2},"0.00")'
     f'&") and video lectures (M = "&TEXT(B{g0},"0.00")&", SD = "&TEXT(C{g0},"0.00")&") produced higher scores than the textbook (M = "&TEXT(B{g0+1},"0.00")'
     f'&", SD = "&TEXT(C{g0+1},"0.00")&"), while flashcards and video did not differ."')
ws.write(f"A{r}", "APA sentence", wrap); ws.merge_range(f"B{r}:D{r}", "", wrap); ws.write_formula(f"B{r}", f, wrap, apa); ws.set_row(r - 1, 64); r += 2
r = block(r, "Submit question 3")
ws.write(f"A{r}", "What if the ANOVA had not been significant?", wrap)
ws.merge_range(f"B{r}:D{r}", "F would be close to 1 and p above .05: variability between the group means would be no larger than ordinary variability within groups. "
               "We would fail to reject H0 (no evidence the methods differ; not proof they are equal), and we would not run Tukey's HSD.", wrap)
ws.set_row(r - 1, 64)

# ------------------------------------------------------------------ By-hand sheet (lecture example)
bw = wb.add_worksheet("By Hand (Lecture)")
bw.set_column("A:A", 34); bw.set_column("B:D", 14); bw.set_column("E:F", 14); bw.set_column("G:G", 70)
bw.write("A1", "Lecture 12 by-hand example: nine people, three groups (Excel version)", title)
bw.write("A2", "Yellow cells are the scores. Change them and every answer updates.", note)
bw.write("A4", "Happiness (1 to 10)", hdr)
for c, h in zip("BCD", ["Coffee", "Placebo", "Control"]): bw.write(f"{c}4", h, hdr)
tiny = {"B": [7, 8, 9], "C": [4, 6, 8], "D": [3, 4, 5]}
for c, vals in tiny.items():
    for j, v in enumerate(vals): bw.write(f"{c}{5+j}", v, inp)
for j in range(3): bw.write(f"A{5+j}", f"Score {j+1}", wrap)
tm = {c: st.mean(v) for c, v in tiny.items()}
bw.write("A9", "Group size n_j", wrap); bw.write("A10", "Group mean (x-bar j)", wrap); bw.write("A11", "SS within this group", wrap)
for c, v in tiny.items():
    bw.write_formula(f"{c}9", f"=COUNT({c}5:{c}7)", int_, 3)
    bw.write_formula(f"{c}10", f"=AVERAGE({c}5:{c}7)", num, tm[c])
    bw.write_formula(f"{c}11", f"=DEVSQ({c}5:{c}7)", num, sum((x - tm[c]) ** 2 for x in v))
bw.write("G9", "R: tapply(X = tiny$happiness, INDEX = tiny$condition, FUN = length)", note)
bw.write("G10", "R: tapply(X = tiny$happiness, INDEX = tiny$condition, FUN = mean)", note)
bw.write("G11", "R: tapply(X = tiny$happiness, INDEX = tiny$condition, FUN = function(x) sum((x - mean(x))^2))", note)
allv = [x for v in tiny.values() for x in v]
tg = st.mean(allv); tssb = sum(3 * (tm[c] - tg) ** 2 for c in tiny); tsse = sum(sum((x - tm[c]) ** 2 for x in v) for c, v in tiny.items())
tsst = sum((x - tg) ** 2 for x in allv); tF = (tssb / 2) / (tsse / 6)
tp = float(subprocess.run(["Rscript", "-e", f"cat(pf(q={tF!r}, df1=2, df2=6, lower.tail=FALSE))"], capture_output=True, text=True, check=True).stdout)
bw.merge_range("A13:G13", "Step by step", sec)
for c, h in zip("ABG", ["Quantity", "Value", "Equivalent in R (all arguments named)"]): bw.write(f"{c}14", h, hdr)
def bl(rr, label, formula, val, rcode, fmt=num):
    bw.write(f"A{rr}", label, wrap); bw.write_formula(f"B{rr}", formula, fmt, val); bw.write(f"G{rr}", rcode, wrap)
bl(15, "Grand mean", "=AVERAGE(B5:D7)", tg, "grand_mean <- mean(x = tiny$happiness)")
bl(16, "SS between = sum n_j (mean_j - grand)^2", "=SUMPRODUCT(B9:D9,(B10:D10-B15)^2)", tssb, "ss_between <- sum(n_j * (group_means - grand_mean)^2)")
bl(17, "SS error = sum of the within-group SS", "=SUM(B11:D11)", tsse, "ss_error <- sum((tiny$happiness - ave(x = tiny$happiness, tiny$condition))^2)")
bl(18, "SS total = sum (x - grand)^2", "=DEVSQ(B5:D7)", tsst, "ss_total <- sum((tiny$happiness - grand_mean)^2)")
bl(19, "Check: SS between + SS error - SS total", "=B16+B17-B18", 0.0, "ss_between + ss_error - ss_total")
bl(20, "df between = k - 1", "=COUNTA(B4:D4)-1", 2, "df_between <- 3 - 1", int_)
bl(21, "df error = N - k", "=COUNT(B5:D7)-COUNTA(B4:D4)", 6, "df_error <- 9 - 3", int_)
bl(22, "MS between = SS_B / df_B", "=B16/B20", tssb / 2, "ms_between <- ss_between / df_between")
bl(23, "MS error = SS_E / df_E", "=B17/B21", tsse / 6, "ms_error <- ss_error / df_error")
bl(24, "F = MS_B / MS_E", "=B22/B23", tF, "f_value <- ms_between / ms_error")
bl(25, "p-value", "=F.DIST.RT(B24,B20,B21)", tp, "pf(q = f_value, df1 = df_between, df2 = df_error, lower.tail = FALSE)")
bl(26, "Eta squared = SS_B / SS_Total", "=B16/B18", tssb / tsst, "ss_between / ss_total")
bw.merge_range("A28:G28", "ANOVA summary table", sec)
for c, h in zip("ABCDEF", ["Source", "SS", "df", "MS", "F", "p"]): bw.write(f"{c}29", h, hdr)
bw.write("A30", "Between groups", wrap); bw.write_formula("B30", "=B16", num, tssb); bw.write_formula("C30", "=B20", int_, 2)
bw.write_formula("D30", "=B22", num, tssb / 2); bw.write_formula("E30", "=B24", num, tF); bw.write_formula("F30", "=B25", num, tp)
bw.write("A31", "Within groups (error)", wrap); bw.write_formula("B31", "=B17", num, tsse); bw.write_formula("C31", "=B21", int_, 6)
bw.write_formula("D31", "=B23", num, tsse / 6)
bw.write("A32", "Total", wrap); bw.write_formula("B32", "=B18", num, tsst); bw.write_formula("C32", "=C30+C31", int_, 8)
bw.write("G30", "R: summary(object = aov(formula = happiness ~ condition, data = tiny))", note)
wb.close()
print("wrote lab10/lab10_instr.xlsx", dict(F=F, p=pval, eta=eta, tiny_F=tF, tiny_p=tp))
