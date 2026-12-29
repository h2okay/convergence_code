const { Document, Packer, Paragraph, TextRun, Table, TableRow, TableCell,
        WidthType, AlignmentType, BorderStyle, ShadingType, HeadingLevel,
        PageOrientation, ImageRun } = require('docx');
const fs = require('fs');
const path = require('path');

// Builds output/Supplementary_Material.docx from the tables in output/supp_csv/
// and the figures in fig/. Run after run_all.R and 09_sensitivity.R:
//
//   cd tools && npm install && node build_supplement_docx.js
//
// The prose of the supplement is written out below; the tables are read from
// the CSV files, and the radius from output/radius_pseudo.txt.

const CSV = path.join(__dirname, '..', 'output', 'supp_csv') + path.sep;
const EPS = parseFloat(fs.readFileSync(path.join(__dirname, '..', 'output', 'radius_pseudo.txt'), 'utf8')).toFixed(3);
// trial letters in front of the trial names, as in Table S2
const LETTER = { "Coupling without convergence": "A", "Coupling and convergence": "B",
                 "Shared affect": "C", "Emotion co-sharing": "D" };
const named = x => Object.entries(LETTER).reduce((s, [n, l]) => s.replace(n, l + "  " + n), x);
const REPO_URL = "https://figshare.com/s/2ce790d2e4bec8e977d5";   // link to the code, as given in the Supplementary Material
function readCsv(f) {
  const txt = fs.readFileSync(CSV + f, 'utf8').trim().split('\n');
  return txt.map(l => {
    const out = []; let cur = '', q = false;
    for (const ch of l) {
      if (ch === '"') q = !q;
      else if (ch === ',' && !q) { out.push(cur); cur = ''; }
      else cur += ch;
    }
    out.push(cur); return out;
  });
}
const TW = 9639;                      // A4 portrait text width in DXA (2 cm margins)
const F = "Times New Roman";

// ---- inline markup: *italic*, ~subscript~ -----------------------------
function runs(s, opt = {}) {
  const sz = opt.size || 20, bold = !!opt.bold;
  const out = []; const re = /(\*[^*]+\*|~[^~]+~)/g; let last = 0, m;
  while ((m = re.exec(s)) !== null) {
    if (m.index > last) out.push(new TextRun({ text: s.slice(last, m.index), font: F, size: sz, bold }));
    const t = m[0], b = t.slice(1, -1);
    if (t[0] === '*') out.push(new TextRun({ text: b, italics: true, font: F, size: sz, bold }));
    else out.push(new TextRun({ text: b, subScript: true, font: F, size: sz, bold }));
    last = re.lastIndex;
  }
  if (last < s.length) out.push(new TextRun({ text: s.slice(last), font: F, size: sz, bold }));
  return out;
}
const P = (s, o = {}) => new Paragraph({
  children: runs(s, o),
  spacing: { before: o.before ?? 0, after: o.after ?? 120, line: o.line ?? 276 },
  alignment: o.align
});
const H = (s) => new Paragraph({
  children: [new TextRun({ text: s, font: F, size: 24, bold: true })],
  spacing: { before: 360, after: 160 }
});
const TITLE = (s) => new Paragraph({
  children: [new TextRun({ text: s, font: F, size: 22, bold: true })],
  spacing: { before: 320, after: 100 }
});
const NOTE = (s) => new Paragraph({
  children: [new TextRun({ text: "Note. ", font: F, size: 18, italics: true }), ...runs(s, { size: 18 })],
  spacing: { before: 100, after: 240, line: 240 }
});

const NB = { top:{style:BorderStyle.NONE}, bottom:{style:BorderStyle.NONE},
             left:{style:BorderStyle.NONE}, right:{style:BorderStyle.NONE} };
const LINE = (sz) => ({ style: BorderStyle.SINGLE, size: sz, color: "000000" });

function cell(txt, w, o = {}) {
  return new TableCell({
    width: { size: w, type: WidthType.DXA },
    borders: {
      top: o.top ? LINE(o.top) : { style: BorderStyle.NONE },
      bottom: o.bottom ? LINE(o.bottom) : { style: BorderStyle.NONE },
      left: { style: BorderStyle.NONE }, right: { style: BorderStyle.NONE }
    },
    margins: { top: 40, bottom: 40, left: 60, right: 60 },
    columnSpan: o.span || 1,
    children: [new Paragraph({
      children: runs(txt, { size: o.size || 16, bold: o.bold }),
      spacing: { before: 20, after: 20, line: 240 },
      alignment: o.align
    })]
  });
}

// headers: array of strings (may contain *italic* / ~sub~)
// rows: array of arrays of strings
// widths: array of DXA summing to TW
// align: array of AlignmentType
function table(headers, rows, widths, align, totw, groups) {
  const trs = [];
  if (groups) {
    let k = 0;
    trs.push(new TableRow({ tableHeader: true, children: groups.map(g => {
      const w = widths.slice(k, k + g.span).reduce((a, b) => a + b, 0); k += g.span;
      return cell(g.label, w, { bold: true, top: 8, bottom: g.label ? 4 : 0,
                                span: g.span, align: AlignmentType.CENTER });
    }) }));
  }
  trs.push(new TableRow({ tableHeader: true, children: headers.map((h, i) =>
    cell(h, widths[i], { bold: true, top: groups ? 0 : 8, bottom: 4, align: align[i] })) }));
  rows.forEach((r, ri) => {
    const lastRow = ri === rows.length - 1;
    trs.push(new TableRow({ children: r.map((v, i) =>
      cell(v, widths[i], { bottom: lastRow ? 8 : 0, align: align[i] })) }));
  });
  return new Table({ columnWidths: widths, width: { size: totw || TW, type: WidthType.DXA },
                     borders: NB, rows: trs });
}
const dec = (x, d) => (x === "NA" || x === "" || x == null) ? "\u2013"
  : (isNaN(parseFloat(x)) ? x : (parseFloat(x) < 0 ? "\u2212" : "") + Math.abs(parseFloat(x)).toFixed(d));
const L = AlignmentType.LEFT, R = AlignmentType.RIGHT, C = AlignmentType.CENTER;

// a figure from the repository folder, with its caption
function figure(file, wpx, hpx, label, caption) {
  body.push(new Paragraph({ alignment: C, spacing: { before: 240, after: 80 }, keepNext: true,
    children: [new ImageRun({ type: "png", data: fs.readFileSync(path.join(__dirname, '..', 'fig', file)),
                              transformation: { width: wpx, height: hpx } })] }));
  body.push(new Paragraph({ spacing: { before: 60, after: 240, line: 240 },
    children: [new TextRun({ text: label + ". ", font: F, size: 18, bold: true }), ...runs(caption, { size: 18 })] }));
}

const body = [];
body.push(new Paragraph({
  children: [new TextRun({ text: "Supplementary Material", font: F, size: 28, bold: true })],
  spacing: { after: 200 } }));
body.push(P("Emotional congruence as convergence in a shared affective state space: parameters, robustness checks, and complete results for the four illustrative trials.", { size: 22 }));
body.push(P("The main text reports the illustrative example in condensed form. This supplement gives what it leaves out: the simulation (Section S1), the construction of the state vectors (S2), the distance matrix and the recurrence radius (S3), the episodes of congruence (S4), approach, that is, who closes the distance (S5), all analysis settings (S6), and a sensitivity analysis with pseudo-dyads (S7).", { size: 22 }));
body.push(P("Unless a table states otherwise, all analyses use the settings listed in Table S10: three-dimensional delay embedding with τ = 10, a recurrence radius of ε = " + EPS + ", set on pseudo-dyads and fixed across trials, a minimum episode duration of 20 time points, a simultaneity band of ±15 time points, and a delay window of ±90 time points. Distances are Euclidean distances between embedded state vectors and are reported in the units of the simulated valence–arousal space.", { size: 22 }));

// ===================== S1 =====================
body.push(H("Section S1. Simulation"));
body.push(P("The fluctuations were generated as a stationary first-order autoregressive process (\u03c6 = .85), smoothed with a moving average of 30 time points and scaled to a standard deviation of *SD* = 0.45. The observer's trajectory was constructed as a delayed response to the target's trajectory. In trials A and B, both the target's drift and its fluctuations were introduced into the observer's trajectory with a true lag of 30 time points. In trial C, shared affect was modeled instead as concurrent synchrony, with a true lag of 0. The observer's fluctuations comprised a weighted mixture of the target's delayed fluctuations and an independent process of the same form. The weights were selected to yield an expected maximum cross-correlation of (*r* = .85) between the two fluctuation series. Trial D was constructed differently, because emotion co-sharing has no partner whose course the other follows. A single joint course was generated in the same manner as the target's, but deepening further, from (0, 0) to (\u22123.6, \u22123.6) between *t* = 60 and *t* = 360. Both partners carry this one course; which of them carries it without delay and which of them carries it 30 time points behind is determined by a weighting function that switches in four blocks, with the target ahead from *t* = 1 to *t* = 90 and from *t* = 220 to *t* = 310, and the observer ahead from *t* = 110 to *t* = 200 and from *t* = 330 to *t* = 400, with transitions of 20 time points. The lead therefore changes hands three times over the interaction. Each partner\u2019s independent process entered at the same weight as in the coupled trials, so that the strength of the coupling is comparable across all four.", { size: 20 }));
{
  const p = {}; readCsv('S1_S10_parameters.csv').slice(1).forEach(r => p[r[0]] = r[1]);
  const meaning = {
    Tn: ["Series length before embedding", "time points"],
    seed: ["Random seed", "—"],
    phi: ["AR(1) coefficient of the underlying fluctuation", "—"],
    span: ["Moving-average smoothing window", "time points"],
    amp: ["Amplitude of the fluctuation after standardization", "—"],
    t_move: ["Onset of the target's drift (trials A–C)", "time point"],
    t_settle: ["End of the target's drift (trials A–C)", "time point"],
    lag_true: ["Delay between the two trajectories (all trials except C)", "time points"],
    coupling_r: ["Weight of the shared fluctuation in each individual's own fluctuation", "—"],
    obs_noise: ["SD of independent observation noise", "—"]
  };
  const order = ["Tn","seed","phi","span","amp","t_move","t_settle","lag_true","coupling_r","obs_noise"];
  const w = [1657, 1105, 967, 5910];
  body.push(TITLE("Table S1"));
  body.push(P("Parameters of the data-generating process.", { size: 20, after: 100 }));
  body.push(table(["Parameter", "Value", "Unit", "Meaning"],
    order.map(k => [k, p[k], meaning[k][1], meaning[k][0]]),
    w, [L, R, L, L]));
  body.push(NOTE("The target's trajectory is identical in trials A, B and C. It begins at the origin of the valence–arousal space, drifts linearly to (−3, −3) between time points 100 and 300, and fluctuates about that position thereafter. Trial D has no such trajectory: the dyad carries one joint course, drifting to (−3.6, −3.6) between time points 60 and 360, and which of the two individuals carries it without delay alternates over four blocks (see Table S2). Smoothing is applied once, during generation, so that the trajectories plotted are the trajectories analyzed."));

  body.push(TITLE("Table S2"));
  body.push(P("Construction of the two trajectories in each trial.", { size: 20, after: 100 }));
  const w2 = [2210, 1657, 5772];
  body.push(table(["Trial", "Delay", "Departure from a single shared course"],
    [["A  Coupling without convergence", "30 time points",
      "The observer starts at (+4.5, +4.5) and descends only as far as neutral; the offset closes on the observer's delayed clock, so the gap narrows throughout without ever closing."],
     ["B  Coupling and convergence", "30 time points",
      "None. The observer starts where the target starts and follows its whole movement, drift and fluctuation, 30 time points behind; the distance opens because the target moves first and closes as the observer follows."],
     ["C  Shared affect", "none",
      "The target's own trajectory plus independent fluctuation at 20% of the target's amplitude; both move together from the outset and neither leads."],
     ["D  Emotion co-sharing", "30 time points, alternating",
      "Neither individual has a course of their own. One joint course is generated as the target's is, but deepening to (\u22123.6, \u22123.6) between time points 60 and 360. Which individual carries it without delay, and which carries it 30 time points behind, is set by a weighting function switching in four blocks, with the target ahead from 1 to 90 and from 220 to 310 and the observer ahead from 110 to 200 and from 330 to 400, transitions spanning 20 time points."]],
    w2, [L, L, L]));
  body.push(NOTE("In trials A, B and D each individual's fluctuation mixes the shared fluctuation with an independent one at weights *r* and \u221a(1\u2212*r*\u00b2) respectively, with *r* = .85, so that the strength of the coupling is comparable across them. The delay applies to the whole movement, drift as well as fluctuation, so that a single delay characterizes the relation between the two trajectories at any moment. Trial C is the exception by design: there both react to the same occasion with no delay at all."));
}

// ===================== S3/S4: embedding =====================
figure("fig_S_timecourses.png", 640, 212, "Figure S1", "Valence and arousal of target and observer over time in the four trials. Dotted vertical lines mark the beginning and the end of the target\u2019s drift in trials A to C.");

body.push(H("Section S2. State vectors"));
body.push(P("Approach and congruence are computed between states, not between momentary positions. The channels recorded from each individual, valence and arousal, are combined into a single state vector and extended by the values those channels take a short time later, so that each vector describes a brief stretch of movement through the affective state space (Marwan et al., 2007; Wallot, 2019). Such embedding distinguishes two individuals occupying the same position from two individuals undergoing the same movement. The dimension was set to *D* = 3, because under-embedding produces spurious recurrences whereas over-embedding merely lowers the recurrence rate (Table S4). The delay was set to τ = 10, so that the span of a single state vector, (*D* − 1)τ = 20 time points, remains below the delay of 30 time points that the simulation is built to expose (Tables S3 and S5). Both values were held constant across the four trials.", { size: 20 }));
{
  const a = readCsv('S3_ami.csv').slice(1);
  const w = [1243, 1381, 1657];
  body.push(TITLE("Table S3"));
  body.push(P("Average mutual information of the target's trajectory.", { size: 20, after: 100 }));
  body.push(table(["*τ* (time points)", "AMI, raw", "AMI, detrended"],
    a.map(r => [r[0], dec(r[1],3), dec(r[2],3)]), w, [R, R, R], 6200));
  body.push(NOTE("AMI in bits, averaged over the valence and arousal channels, computed on 16 equiprobable bins. The detrended series has the linear trend removed before estimation. The curve declines smoothly and flattens from about τ = 13 onward without a pronounced first minimum, which is what a smoothed stochastic process produces; it identifies a broad admissible band rather than a single value."));

  const f = readCsv('S4_fnn.csv').slice(1);
  const w2 = [4391, ...Array(8).fill(656)];
  body.push(TITLE("Table S4"));
  body.push(P("False nearest neighbors (%) by embedding dimension, at τ = 10.", { size: 20, after: 100 }));
  body.push(table(["Series", ...Array.from({length:8}, (_,i)=>`*D* = ${i+1}`)],
    f.map(r => [named(r[0]), ...r.slice(1).map(x => dec(x,1))]), w2, [L, ...Array(8).fill(R)]));
  body.push(NOTE("Multivariate embedding of both channels jointly; Kennel criterion with *R*ₜₒₗ = 15, *A*ₜₒₗ = 2 and a Theiler window of τ time points. FNN reaches zero at *D* = 2 in every series but one (0.5% for the observer in trial C) and at *D* = 3 in all, because smoothing makes temporally adjacent points nearly identical. *D* = 3 was chosen to keep one dimension of margin: under-embedding produces false recurrences, whereas over-embedding only lowers the recurrence rate, which the fixed radius absorbs."));

  const s = readCsv('S5_embedding.csv').slice(1);
  const w3 = [622, 622, 691, 829, 1036, 1312, 829, 1243, 1243, 1214];
  const d5 = [0,0,0,2,0,1,0,1,1,1];
  body.push(TITLE("Table S5"));
  body.push(P("Sensitivity of the results to the embedding.", { size: 20, after: 100 }));
  body.push(table(["*D*", "*\u03c4*", "Span", "*\u03b5*", "A: *n* epi.",
                   "B: target-led (%)", "B: lag", "C: simult. (%)",
                   "D: target-led (%)", "D: observer-led (%)"],
    s.map(r => r.map((x, i) => dec(x, d5[i]))), w3,
    [R, R, R, R, R, R, R, R, R, R]));
  body.push(NOTE("Span = (*D*\u22121)\u03c4, the number of time points spanned by one state vector. The radius is recalibrated for each row on pseudo-dyads, to a pooled recurrence rate of 5% (100 draws per constellation, so the value for *D* = 3 and τ = 10 differs from the main analysis in the third decimal); the minimum episode duration (20), the simultaneity band (\u00b115) and the delay window (\u00b190) are held constant, as they are criteria about the interaction rather than about the reconstruction. The ordering of the four trials is unchanged across the whole grid: trial A yields no episodes at any setting, trial C is entirely simultaneous, trial B is predominantly target-led, and trial D shows substantial coverage in both led directions. The coverage-weighted lag of the target-led episodes in trial B lies between 32 and 39 time points, somewhat above the delay built into the simulation (30), because at this radius episodes also form on the diagonals next to it; target-led coverage in trial B grows with the span, since a state vector spanning more time points smooths over the fluctuations that interrupt an episode. \u03c4 is capped so that the span stays below the delay to be resolved."));
}

// ===================== radius =====================
body.push(H("Section S3. Distance matrix and recurrence radius"));
body.push(P("The Euclidean distance between the target's state vector at time *i* and the observer's state vector at time *j* is computed for every pair of time points, yielding the distance matrix. A cross-recurrence point is registered wherever that distance falls below the recurrence radius ε; it indicates that the two occupied sufficiently similar states, at the same moment or at different ones. On the main diagonal of the matrix the two are compared at the same moment. Points below it mark moments at which the observer arrived at a state the target had occupied earlier, points above it the reverse (Figure S2). The radius was set on pseudo-dyads: pairs formed from the observer of one simulated dyad and the target of the next dyad of the same constellation, the last observer paired with the first target, so that the 300 simulated dyads of each constellation yield 300 pseudo-dyads (see Section S7). The members of a pseudo-dyad share the scripted course over time, that is, when and where each of them moves, but not the coupling, since the observer follows the moment-to-moment fluctuations of a different target. To set ε, the distances between all pairs of time points were computed for every pseudo-dyad and pooled over the 300 pseudo-dyads of all four constellations. ε = " + EPS + " is the 5th percentile of these distances, a rate commonly used to fix a radius (Webber & Zbilut, 2005). The whole distance matrix enters here; the delay window of ±90 time points applies only to the search for episodes (Section S4). Two states thus count as congruent when they are closer than two people come who go through the same occasion without responding to each other. The radius was then applied unchanged to all four trials, whose recurrence rates are 0.18%, 9.71%, 12.34% and 11.79% (Table S6).", { size: 20 }));
figure("fig_S_schema.png", 560, 300, "Figure S2", "How a cross-recurrence plot is read. Schematic; the distance matrices of the four trials are shown in Figure 2 of the main text. Each point compares the observer’s state at one time point (horizontal axis) with the target’s state at another (vertical axis). As in Figure 2, episodes are colored by who follows: the observer (below the main diagonal), neither (on it) or the target (above it).");
{
  const s = readCsv('S6_radius.csv').slice(1);
  const w = [1174, 1036, ...Array(4).fill(967), ...Array(4).fill(821)];
  body.push(TITLE("Table S6"));
  body.push(P("Radius calibration and its consequences.", { size: 20, after: 100 }));
  body.push(table(["Pseudo-dyad REC (%)", "*ε*", "A", "B", "C", "D", "A", "B", "C", "D"],
    s.map(r => r.map((x,i) => dec(x, i===0?0 : i===1?3 : i<6?2:0))), w.map(x=>Math.round(x)),
    Array(10).fill(R), null,
    [{ label: "", span: 2 }, { label: "Recurrence rate (%)", span: 4 },
     { label: "Number of episodes", span: 4 }]));
  body.push(NOTE("The radius in each row is the distance that pseudo-dyads undercut at the given percentage of all pairs of time points, pooled over the four constellations and 300 draws. Columns 3–6 give the recurrence rate (%) this radius produces in each trial, columns 7–10 the number of episodes. The row for 5% is the one used throughout the article. Across the range of 2–6%, trial A produces no episodes at any setting and the rank ordering of the remaining three is unchanged; what varies is how many episodes are detected, from 65 to 250 in trial B, 79 to 214 in trial C and 171 to 296 in trial D. Applied to the four trials themselves instead of to pseudo-dyads, the same rule of a 5% recurrence rate gives ε = 0.926; a radius calibrated on the analyzed dyads depends on which dyads these are, whereas one calibrated on pseudo-dyads states a criterion that can be carried over to other data."));
}

// ===================== episodes =====================
body.push(H("Section S4. Episodes of congruence"));
body.push(P("Isolated recurrence points indicate momentary correspondence. Sustained correspondence appears as diagonal lines: runs of consecutive recurrence points, which arise wherever the two trajectories remain within ε of one another over a stretch of time at a constant delay (Tomashin et al., 2026). Every such line of at least 20 points was extracted as an episode of congruence, characterized by its duration, its delay and the moment in the interaction at which it occurred. The minimum duration was set independently of the embedding. Only delays of up to ±90 time points were searched: beyond that, two people occupying the same state is treated as a coincidence of position rather than a response. Episodes were classified by delay as target-led, observer-led or simultaneous, the last comprising delays within ±15 time points, half the width over which these signals remain autocorrelated (Table S7).", { size: 20 }));
{
  const s = readCsv('S7_episodes.csv').slice(1);
  const w = [2279, 1312, 622, 898, 760, 760, 760, 760, 760, 731];
  const dirname = { target: "target-led", simultaneous: "simultaneous", observer: "observer-led" };
  body.push(TITLE("Table S7"));
  body.push(P("Recurrence episodes in each of the four reported trials (one dyad per case), by direction.", { size: 20, after: 100 }));
  body.push(table(["Trial", "Direction", "*n*", "Coverage (%)", "*M* length",
                   "*SD* length", "Max length", "*M* lag", "*M* distance", "*M* nadir"],
    s.map(r => [named(r[0]), dirname[r[1]], dec(r[2],0), dec(r[3],1), dec(r[4],1), dec(r[5],1),
                dec(r[6],0), dec(r[7],1), dec(r[8],2), dec(r[9],2)]),
    w, [L, L, R, R, R, R, R, R, R, R]));
  body.push(NOTE("Values refer to the single dyad of each case shown in the main text; results across all 300 dyads are given in Table S11. An episode is a diagonal line of at least 20 consecutive recurrence points. Episodes with a delay above +15 are classified as target-led, below \u221215 as observer-led, and within the band as simultaneous. Coverage is the proportion of the interaction spanned by episodes of that direction and does not sum to 100 across directions, since episodes of different directions may span the same moments. Lengths and lags are in time points; *M* distance is the mean lag-corrected distance within episodes and *M* nadir the smallest distance per episode, averaged over episodes. The global recurrence rates are 0.18%, 9.71%, 12.34% and 11.79% for trials A to D. With the radius set on pseudo-dyads, episodes in the less frequent directions also occur in trials B and C, mostly on diagonals adjacent to the main structure; the coverage of the dominant direction is what distinguishes the trials (target-led in B, simultaneous in C), and how often it does so across draws is given in Table S11."));
}

// ===================== approach =====================
body.push(H("Section S5. Approach: who closes the distance"));
body.push(P("Approach is the movement of one state towards the other. It was quantified by splitting the change in the distance between the two state vectors from one time point to the next into the part produced by the observer’s movement and the part produced by the target’s. Between two consecutive time points both move. Each person’s part is the change in distance that their own move produces, averaged over the two orders in which the two moves can be taken, observer first or target first, so that the two parts sum to the change in distance without remainder. A positive part means that the person moved toward the other, a negative part that they moved away. Summed over time, each part is the distance that person has closed in total, in the units of the state vectors (Table S8).", { size: 20 }));
body.push(P("Parts were summed only over time points at which the two were further apart than ε, since within the radius the two already correspond and the direction toward the other is set by fluctuation from one time point to the next. Whether the two end up within the radius plays no role otherwise: approach can be complete, partial or absent irrespective of congruence. The decomposition has no parameter of its own.", { size: 20 }));
body.push(P("In the distance matrix, a step from one time point to the next along the main diagonal consists of a step to the right, in which only the observer’s time advances, and a step up, in which only the target’s does (Figure S2). The observer’s part is therefore read from how the distance changes along a row of the matrix, the target’s from how it changes along a column. Read in this way in every cell, the decomposition gives the direction in which the distance falls; Figure 2 of the main text shows it as arrows, averaged over blocks of 15 × 15 time points. Around every region of small distance the arrows point inward from both sides, because on one side the observer has not yet reached the target’s states and on the other the target has not yet reached the observer’s. The arrows on the main diagonal give the decomposition at the same moment, which Table S8 and the bottom row of Figure 1 report.", { size: 20 }));
body.push(P("Applied along the diagonal at a delay τ, the decomposition compares the target at time *t* with the observer at time *t* + τ and asks whether the observer moves toward the state the target had τ time points earlier. Summed along each diagonal, it gives the distance each partner closed as a function of the delay (Figure S3; Table S9). Where the observer follows the target at a constant delay, the observer’s part changes sign at that delay: at shorter delays the observer has not yet reached the target’s states, at longer ones the observer has passed them. In trial B this happens at a delay of 29.5 time points and in trial C at −1. In trial A the observer’s part is positive at every delay, because the observer approaches the region the target occupies throughout without reaching any of its states. In trial D it changes sign three times, the largest change lying at −21.5, as the lead passes back and forth.", { size: 20 }));
{
  const a = readCsv('S8_approaches.csv').slice(1);
  const w = [3200, 1340, 1340, 1340, 1340, 1079];
  body.push(TITLE("Table S8"));
  body.push(P("Distance closed by the observer and by the target, at the same moment.", { size: 20, after: 100 }));
  body.push(table(["Trial", "Distance, start", "Distance, end", "Closed by observer", "Closed by target", "Outside *ε* (%)"],
    a.map(r => [named(r[0]), dec(r[1],2), dec(r[2],2), dec(r[3],2), dec(r[4],2), dec(r[5],1)]), w, [L, R, R, R, R, R]));
  body.push(P("", { after: 60 }));
  const b = readCsv('S8_approaches_D.csv').slice(1);
  const w2 = [2200, 2500, 1340, 1340, 1180, 1079];
  body.push(table(["Trial D, time points", "Ahead by construction", "Closed by observer", "Closed by target", "Difference", "Outside *ε* (%)"],
    b.map(r => [r[0].replace('-', '–'), r[1], dec(r[2],2), dec(r[3],2), dec(r[4],2), dec(r[5],1)]), w2, [L, L, R, R, R, R]));
  body.push(NOTE("Distance at the start and at the end is the mean over the first and the last 38 time points. Negative values mean that the movement opened distance. Outside *ε* is the share of time points at which the two were further apart than the radius and at which parts were therefore summed. In trial A the observer closes 10.7 units while the target moves away by 7.0, and the two never come within the radius. In trial B the observer closes 8.1 units and the target opens 8.5: since the target moves first, the observer’s approach keeps the distance from growing rather than shrinking it, until the target comes to rest. In trial C the two are never further apart than the radius. The lower panel splits trial D into the four blocks in which one partner is ahead by construction; in this trial the partner plotted as target is the first partner and the one plotted as observer the second. Difference is the observer’s part minus the target’s: it should be positive where the first partner is ahead, since the second then follows, and negative where the second is ahead. In the reported draw this holds clearly for the second and third block, weakly for the fourth and not for the first. How often it holds across draws is given in Table S11."));

  const pr = readCsv('S9_profile.csv').slice(1);
  const w3 = [2069, ...Array(10).fill(612), 760, 690];
  body.push(TITLE("Table S9"));
  body.push(P("Approach across delays: distance closed by each partner when the target at *t* is compared with the observer at *t* + τ.", { size: 20, after: 100 }));
  body.push(table(["Trial", "−60", "−30", "0", "30", "60", "−60", "−30", "0", "30", "60", "Sign change", "Changes"],
    pr.map(r => [named(r[0]), ...r.slice(1, 11).map(x => dec(x, 1)), dec(r[11], 1), dec(r[12], 0)]),
    w3, [L, ...Array(12).fill(R)], null,
    [{ label: "", span: 1 }, { label: "Closed by observer, at delay τ", span: 5 },
     { label: "Closed by target, at delay τ", span: 5 }, { label: "Observer’s part", span: 2 }]));
  body.push(NOTE("Delays in time points; positive delays compare the target with a later state of the observer. Parts are summed along the diagonal over the time points at which the two were further apart than ε, so that values at different delays sum over slightly different numbers of steps. Sign change is the delay at which the observer’s part changes from closing to opening; where it changes more than once, the change with the steepest fall is given, and stretches at zero (within the radius) are skipped. Changes is the number of sign changes between −90 and +90. A dash means that the observer’s part does not change sign."));
}
figure("fig_S_profile.png", 640, 197, "Figure S3", "Approach across delays. Distance closed by the observer and by the target in each trial when the target at time *t* is compared with the observer at time *t* + τ, for delays τ from −90 to +90 time points (Table S9). The dashed line marks the delay at which the observer’s part changes from closing to opening.");

// ===================== analysis params =====================
body.push(H("Section S6. Analysis parameters and software"));
{
  const w = [2072, 1105, 6462];
  body.push(TITLE("Table S10"));
  body.push(P("Parameters of the recurrence and approach analyses.", { size: 20, after: 100 }));
  body.push(table(["Parameter", "Value", "Rationale"], [
    ["Embedding dimension *D*", "3", "Smallest dimension at which FNN vanishes, plus one of margin (Table S4)."],
    ["Embedding delay *τ*", "10", "Within the flat region of the AMI curve, and low enough that the span stays below the delay to be resolved (Tables S3, S5)."],
    ["Embedding span (*D*−1)*τ*", "20", "Below the coupling delay of 30 time points, so that one state vector does not straddle it."],
    ["Series length after embedding", "380", "400 time points less the embedding span."],
    ["Recurrence radius *ε*", EPS, "Set on pseudo-dyads: the distance that pairs of a target and an observer from different simulated interactions of the same constellation undercut at 5% of all pairs of time points; then held fixed across trials (Section S3, Table S6)."],
    ["Minimum episode duration", "20", "A correspondence must be held for 20 time points to count as sustained. Set as a duration, independently of the embedding."],
    ["Simultaneity band", "±15", "Half the smoothing span, i.e. the autocorrelation width of the signals. A band as wide as the coupling delay would reclassify most target-led episodes as simultaneous."],
    ["Delay window", "±90", "The longest delay at which one person's state is still treated as a response to the other's. Also the range over which approach is shown across delays (Figure 2, Figure S3)."],
    ["Arrow blocks", "15 × 15", "For display only: the arrows of Figure 2 average the decomposition over blocks of this many time points. The decomposition itself uses every time point."]
  ], w, [L, R, L]));
  body.push(NOTE("All analyses were carried out in R 4.3.3 using base and *stats* functions only; no additional packages are required. Distances are Euclidean distances between embedded state vectors, computed directly rather than through a recurrence-analysis package, so that the distance matrix and the thresholded recurrence matrix are both available. Code to reproduce every table and figure is available at " + REPO_URL + "."));
}

// ===================== sensitivity =====================
body.push(H("Section S7. Sensitivity analysis and pseudo-dyads"));
body.push(P("The four trials rest on a single random draw. To show how far their patterns depend on it, the simulation was repeated under 300 seeds and analyzed with the settings of Table S10. The radius was held at ε = " + EPS + " in every draw, so that recurrence denotes the same distance throughout. For each draw a pseudo-dyad was formed as well, by pairing the observer of one draw with the target of the next, the last observer with the first target, as for setting the radius (Section S3). The members of a pseudo-dyad share the occasion, that is, the same scripted course over time, but not the interaction, since their fluctuations are unrelated. What a measure returns for pseudo-dyads is what it returns without any coupling between two particular people (Table S11).", { size: 20 }));
{
  const pt = readCsv('S11_patterns.csv').slice(1);
  const w = [900, 6339, 1200, 1200];
  body.push(TITLE("Table S11"));
  body.push(P("Patterns of the four trials across 300 draws, for real and for pseudo-dyads.", { size: 20, after: 100 }));
  body.push(table(["Trial", "Pattern", "Real (%)", "Pseudo (%)"],
    pt.map(r => [r[0], r[1].replace(" -5 to 5", " −5 to 5"), dec(r[2],0), dec(r[3],0)]), w, [L, L, R, R], null,
    [{ label: "", span: 2 }, { label: "Draws in which the pattern holds", span: 2 }]));
  body.push(P("", { after: 60 }));
  const sv = readCsv('S11_sensitivity.csv').slice(1);
  const name = { n_episodes: ["Episodes (*n*)", 0], cov_target: ["Coverage, target-led (%)", 1],
                 cov_simult: ["Coverage, simultaneous (%)", 1], cov_observer: ["Coverage, observer-led (%)", 1],
                 closed_observer: ["Closed by observer", 2], closed_target: ["Closed by target", 2],
                 crossing: ["Delay of the sign change", 1] };
  const trials = [...new Set(sv.map(r => r[0]))];
  const rows = [];
  Object.keys(name).forEach(ind => ["real", "pseudo"].forEach(pair => {
    const d = name[ind][1];
    rows.push([pair === "real" ? name[ind][0] : "", pair, ...trials.map(tr => {
      const r = sv.find(x => x[0] === tr && x[1] === pair && x[2] === ind);
      if (r[3] === "NA" || r[3] === "") return "–";
      return dec(r[3], d) + " [" + dec(r[4], d) + ", " + dec(r[5], d) + "]"; })]);
  }));
  const w2 = [2500, 819, 1580, 1580, 1580, 1580];
  body.push(table(["Measure", "Dyads", "A", "B", "C", "D"], rows, w2, [L, L, R, R, R, R]));
  body.push(NOTE("Upper panel: percentage of the 300 draws in which a pattern of the reported draw recurs. Lower panel: median and, in brackets, the 5th and 95th percentile over draws; for the delay of the sign change, over the draws that have one. Pseudo-dyads also show episodes, in trial B in 97% of draws, because they share the scripted course and the radius admits the closeness that course produces. What separates real from pseudo-dyads is the pattern of the episodes: target-led coverage dominates in 99% of real and 54% of pseudo-dyads in trial B, and the simultaneous band of trial C is present in every real and in no pseudo-dyad. The sign change of the observer’s part lies within five time points of the built-in delay in 93% of real and 10% of pseudo-dyads in trial B, and within five time points of zero in 94% and 11% in trial C. The distance closed by the observer separates them less. In trial B it exceeds five units in 82% of real and 27% of pseudo-dyads; in trial A it does so in every draw of both, because the observer’s descent from far away is part of the scripted course, which the members of a pseudo-dyad share, and nothing in the simulation ties that movement to a particular partner. In trial D the decomposition recovers the lead blocks more often in real than in pseudo-dyads (at least three of four in 89% against 46%); with four blocks, all four signs agree by chance in 6% of cases and at least three in 31%. Both led directions exceed 20% coverage in 81% of real and 27% of pseudo-dyads."));
}

const doc = new Document({ sections: [{
  properties: { page: { size: { width: 11906, height: 16838, orientation: PageOrientation.PORTRAIT },
                        margin: { top: 1134, bottom: 1134, left: 1134, right: 1134 } } },
  children: body }] });

Packer.toBuffer(doc).then(b => { fs.writeFileSync(path.join(__dirname, '..', 'output', 'Supplementary_Material.docx'), b); console.log('ok'); });
