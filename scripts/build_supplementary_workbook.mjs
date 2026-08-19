#!/usr/bin/env node

import fs from "node:fs/promises";
import path from "node:path";
import crypto from "node:crypto";
import { FileBlob, SpreadsheetFile, Workbook } from "@oai/artifact-tool";

const workingDirectory = path.resolve(process.cwd());
const repoRoot = path.basename(workingDirectory) === "tte-paper-repro"
  ? workingDirectory
  : path.join(workingDirectory, "tte-paper-repro");
const sourceDir = path.join(repoRoot, "results", "workbook_sources");
const canonicalOutputDir = path.join(repoRoot, "results", "supplementary");
const previewDir = path.join(repoRoot, ".local", "supplementary_workbook", "previews");
const canonicalOutputPath = path.join(canonicalOutputDir, "Supplementary_Tables_ST1-ST5.xlsx");

const sourcePaths = {
  ST1: path.join(sourceDir, "ST1.csv"),
  ST2: path.join(sourceDir, "ST2.csv"),
  ST3: path.join(sourceDir, "ST3.csv"),
  ST4: path.join(sourceDir, "ST4.csv"),
  ST5: path.join(sourceDir, "ST5.csv"),
};

const COLORS = {
  navy: "#24313F",
  teal: "#147D92",
  blue: "#355C7D",
  paleBlue: "#EAF3F6",
  paleTeal: "#E8F4F4",
  amber: "#FFF2CC",
  red: "#9C2F2F",
  grey: "#667085",
  lightGrey: "#E6E9ED",
  white: "#FFFFFF",
  black: "#1F2933",
};

function columnName(index) {
  let value = index + 1;
  let name = "";
  while (value > 0) {
    const remainder = (value - 1) % 26;
    name = String.fromCharCode(65 + remainder) + name;
    value = Math.floor((value - 1) / 26);
  }
  return name;
}

function cleanMatrix(matrix) {
  return matrix.map((row) => row.map((value) => {
    if (value === undefined) return null;
    if (typeof value === "string" && value.startsWith("=")) return `'${value}`;
    return value;
  }));
}

async function importWorkbook(filePath) {
  const input = await FileBlob.load(filePath);
  return SpreadsheetFile.importXlsx(input);
}

function recordsFromMatrix(matrix) {
  const headers = matrix[0].map((value) => String(value));
  return matrix.slice(1).filter((row) => row.some((value) => value !== null && value !== ""))
    .map((row) => Object.fromEntries(headers.map((header, index) => [header, row[index] ?? null])));
}

async function importCsvRecords(filePath) {
  const csvText = await fs.readFile(filePath, "utf8");
  const sourceWorkbook = await Workbook.fromCSV(csvText, { sheetName: "Source" });
  const matrix = sourceWorkbook.worksheets.getItem("Source").getUsedRange(true).values;
  return recordsFromMatrix(cleanMatrix(matrix));
}

function recordsOfType(records, recordType) {
  return records.filter((record) => record.record_type === recordType)
    .sort((left, right) => Number(left.record_order) - Number(right.record_order));
}

const NUMERIC_HEADERS = new Set([
  "pair_id", "source_study_id", "close_emulation", "n", "source_studies", "value",
  "tte_estimate", "tte_ci_lower", "tte_ci_upper", "rct_estimate", "rct_ci_lower", "rct_ci_upper",
  "tte_p_benefit", "tte_p_null", "tte_p_harm", "rct_p_benefit", "rct_p_null", "rct_p_harm",
  "tte_claim_probability", "rct_support_for_tte_claim", "rct_same_tte_direction_prob",
  "pooled_log_ror", "pooled_ror", "ci_lower", "ci_upper",
  "prediction_interval_lower", "prediction_interval_upper", "tau2_source_study", "tau2_pair",
  "tau2_total", "i2_percent", "mean_abs_log_ror", "support_gt_50_count",
  "support_gt_50_rate", "support_ge_80_count", "support_ge_80_rate",
  "median_support_probability", "conversion_ratio", "log_target_magnitude",
  "cohens_d_magnitude", "target_delta", "tte_prob_theta_mu",
  "tte_prob_benefit_theta_mu", "tte_prob_theta_sd", "tte_prob_p_benefit",
  "tte_prob_p_null", "tte_prob_p_harm", "rct_prob_theta_mu", "rct_prob_benefit_theta_mu",
  "rct_prob_theta_sd", "rct_prob_p_benefit", "rct_prob_p_null", "rct_prob_p_harm",
  "tte_directional_target_probability", "rct_same_direction_probability",
  "tte_noninferior_probability", "rct_noninferior_probability", "component", "prior_weight",
  "snr_sd", "snr_scale", "scenario_order", "support_gt_50", "support_ge_80", "median_support",
]);

function typedValue(header, value) {
  if (!NUMERIC_HEADERS.has(header) || value === null || value === undefined || value === "") {
    return value;
  }
  if (typeof value === "number") return value;
  const parsed = Number(value);
  if (!Number.isFinite(parsed)) {
    throw new Error(`Expected numeric value for ${header}; found ${JSON.stringify(value)}`);
  }
  return parsed;
}

function matrixFor(records, headers) {
  return [headers, ...records.map((record) => headers.map((header) =>
    typedValue(header, record[header] ?? null)))];
}

function parsePercentage(value) {
  if (typeof value === "number") return value > 1 ? value / 100 : value;
  const match = String(value ?? "").match(/(-?[0-9.]+)%/);
  return match ? Number(match[1]) / 100 : null;
}

function parseSupport(value) {
  const match = String(value ?? "").match(/(\d+)\/(\d+)\s*\(([-0-9.]+)%\)/);
  if (!match) return { count: null, denominator: null, rate: null };
  return {
    count: Number(match[1]),
    denominator: Number(match[2]),
    rate: Number(match[1]) / Number(match[2]),
  };
}

function normaliseProbabilityLabel(value) {
  return String(value ?? "")
    .replaceAll("P(non-null)", "P(meaningful effect)")
    .replaceAll("P(practical-null)", "P(practical null)")
    .replaceAll(">=", "≥");
}

function sectionLabel(sheet, row, title, width, startColumn = 0) {
  const firstColumn = columnName(startColumn);
  const lastColumn = columnName(startColumn + Math.max(1, width) - 1);
  const range = sheet.getRange(`${firstColumn}${row}:${lastColumn}${row}`);
  range.merge();
  range.values = [[title]];
  range.format = {
    fill: COLORS.teal,
    font: { name: "Arial", size: 10, bold: true, color: COLORS.white },
    verticalAlignment: "center",
  };
  range.format.rowHeight = 23;
}

function writeDataBlock(sheet, startRow, label, headers, rows, tableName, startColumn = 0) {
  const width = headers.length;
  sectionLabel(sheet, startRow, label, width, startColumn);
  const headerRow = startRow + 1;
  const endRow = headerRow + rows.length;
  const firstColumn = columnName(startColumn);
  const lastColumn = columnName(startColumn + width - 1);
  sheet.getRange(`${firstColumn}${headerRow}:${lastColumn}${endRow}`).values = cleanMatrix([headers, ...rows]);
  const table = sheet.tables.add(`${firstColumn}${headerRow}:${lastColumn}${endRow}`, true, tableName);
  table.style = "TableStyleMedium2";
  table.showFilterButton = true;
  sheet.getRange(`${firstColumn}${headerRow}:${lastColumn}${headerRow}`).format = {
    fill: COLORS.blue,
    font: { name: "Arial", size: 9, bold: true, color: COLORS.white },
    wrapText: true,
    verticalAlignment: "center",
  };
  sheet.getRange(`${firstColumn}${headerRow}:${lastColumn}${headerRow}`).format.rowHeight = 38;
  if (rows.length) {
    sheet.getRange(`${firstColumn}${headerRow + 1}:${lastColumn}${endRow}`).format = {
      font: { name: "Arial", size: 9, color: COLORS.black },
      verticalAlignment: "top",
    };
  }
  return { headerRow, dataStartRow: headerRow + 1, endRow, width, startColumn, nextRow: endRow + 2 };
}

function writeDictionary(sheet, startRow, entries, startColumn) {
  const headers = ["Field", "Definition"];
  const rows = entries.map(([field, definition]) => [field, definition]);
  const block = writeDataBlock(sheet, startRow, "Data dictionary", headers, rows,
    `${sheet.name}Dictionary`, startColumn);
  const fieldColumn = columnName(startColumn);
  const definitionColumn = columnName(startColumn + 1);
  sheet.getRange(`${fieldColumn}1:${fieldColumn}${block.endRow}`).format.columnWidthPx = 235;
  sheet.getRange(`${definitionColumn}${block.dataStartRow}:${definitionColumn}${block.endRow}`).format.wrapText = true;
  sheet.getRange(`${definitionColumn}1:${definitionColumn}${block.endRow}`).format.columnWidthPx = 500;
  return block.nextRow;
}

function setupSheet(sheet, title, note, source, maxColumns, warning = null) {
  sheet.showGridLines = false;
  const lastColumn = columnName(maxColumns - 1);
  sheet.getRange(`A1:${lastColumn}1`).merge();
  sheet.getRange("A1").values = [[title]];
  sheet.getRange(`A1:${lastColumn}1`).format = {
    fill: COLORS.navy,
    font: { name: "Arial", size: 15, bold: true, color: COLORS.white },
    verticalAlignment: "center",
  };
  sheet.getRange(`A1:${lastColumn}1`).format.rowHeight = 30;

  sheet.getRange(`A2:${lastColumn}2`).merge();
  sheet.getRange("A2").values = [[note]];
  sheet.getRange(`A2:${lastColumn}2`).format = {
    fill: COLORS.paleBlue,
    font: { name: "Arial", size: 9, color: COLORS.black },
    wrapText: true,
    verticalAlignment: "center",
  };
  sheet.getRange(`A2:${lastColumn}2`).format.rowHeight = 32;

  sheet.getRange(`A3:${lastColumn}3`).merge();
  sheet.getRange("A3").values = [[`Source: ${source}`]];
  sheet.getRange(`A3:${lastColumn}3`).format = {
    fill: COLORS.paleTeal,
    font: { name: "Arial", size: 8, italic: true, color: COLORS.grey },
    wrapText: true,
    verticalAlignment: "center",
  };
  sheet.getRange(`A3:${lastColumn}3`).format.rowHeight = 28;

  if (warning) {
    sheet.getRange(`A4:${lastColumn}4`).merge();
    sheet.getRange("A4").values = [[warning]];
    sheet.getRange(`A4:${lastColumn}4`).format = {
      fill: COLORS.amber,
      font: { name: "Arial", size: 9, bold: true, color: COLORS.red },
      wrapText: true,
      verticalAlignment: "center",
      borders: { preset: "outside", style: "thin", color: "#D6B656" },
    };
    sheet.getRange(`A4:${lastColumn}4`).format.rowHeight = 40;
  }
}

function setSemanticFormats(sheet, block, headers) {
  const dataStart = block.dataStartRow;
  const end = block.endRow;
  if (end < dataStart) return;
  headers.forEach((header, index) => {
    const column = columnName(index);
    const range = sheet.getRange(`${column}${dataStart}:${column}${end}`);
    const lower = header.toLowerCase();
    if (/(probability|_p_|_prob$|^p_|_rate$|median_support|prior_weight|support_for)/.test(lower)) {
      range.format.numberFormat = "0.0%";
    } else if (/_percent$/.test(lower)) {
      range.format.numberFormat = "0.0";
    } else if (/(estimate|ci_lower|ci_upper|target_delta|snr_scale|snr_sd|theta_|log_|^se_)/.test(lower)) {
      range.format.numberFormat = "0.000";
    } else if (/^(n|pair_id|source_study_id|scenario_order|component|support_.*_count)$/.test(lower)) {
      range.format.numberFormat = "0";
    }
  });
}

function setColumnWidths(sheet, headers, endRow) {
  headers.forEach((header, index) => {
    const lower = String(header).toLowerCase();
    let width = 105;
    if (/^(pair_id|source_study_id|n|component|scenario_order)$/.test(lower)) width = 85;
    else if (/^analysis$/.test(lower)) width = 175;
    else if (/^subset$/.test(lower)) width = 155;
    else if (/^(trial_name|trial|underlying_trial)$/.test(lower)) width = 145;
    else if (/outcome/.test(lower)) width = 190;
    else if (/(source_url|source_location|adjudication_note|notes|definition|question|claim|specification)/.test(lower)) width = 240;
    else if (/(classification|direction|method|design|threshold|record_type)/.test(lower)) width = 145;
    else if (/(estimate|lower|upper|probability|support|median|target|snr|weight|theta|^p_)/.test(lower)) width = 100;
    sheet.getRange(`${columnName(index)}1:${columnName(index)}${endRow}`).format.columnWidthPx = width;
  });
}

function combineHeaderRoles(...headerLists) {
  const width = Math.max(...headerLists.map((headers) => headers.length));
  return Array.from({ length: width }, (_, index) =>
    headerLists.map((headers) => headers[index] ?? "").filter(Boolean).join(" "));
}

function assert(condition, message) {
  if (!condition) throw new Error(message);
}

const [st1Source, st2Source, st3Source, st4Source, st5Source] = await Promise.all(
  ["ST1", "ST2", "ST3", "ST4", "ST5"].map((key) => importCsvRecords(sourcePaths[key])),
);

const workbook = Workbook.create();
const st1 = workbook.worksheets.add("ST1");
const st2 = workbook.worksheets.add("ST2");
const st3 = workbook.worksheets.add("ST3");
const st4 = workbook.worksheets.add("ST4");
const st5 = workbook.worksheets.add("ST5");

// ST1: one row per corrected pair, with an explicit mutually exclusive TTE claim classification.
const st1Records = recordsOfType(st1Source, "all_pair");
assert(st1Records.length === 106, `ST1 expected 106 pairs; found ${st1Records.length}`);
const st1Headers = [
  "pair_id", "source_study_id", "trial_name", "outcome", "close_emulation",
  "benefit_direction_label", "tte_estimate", "tte_ci_lower", "tte_ci_upper",
  "rct_estimate", "rct_ci_lower", "rct_ci_upper", "tte_p_benefit", "tte_p_null",
  "tte_p_harm", "rct_p_benefit", "rct_p_null", "rct_p_harm", "tte_claim_classification",
  "tte_claim_probability", "tte_likely_direction", "rct_support_for_tte_claim",
  "rct_same_tte_direction_prob",
];
const st1Rows = st1Records.map((record) => {
  const pBenefit = Number(record.tte_p_benefit);
  const pNull = Number(record.tte_p_null);
  const pHarm = Number(record.tte_p_harm);
  let classification = "No claim at ≥80%";
  let claimProbability = Math.max(pBenefit, pNull, pHarm);
  let rctSupport = null;
  if (pNull >= 0.8) {
    classification = "Practical null";
    claimProbability = pNull;
    rctSupport = Number(record.rct_p_null);
  } else if (pBenefit >= 0.8) {
    classification = "Meaningful benefit";
    claimProbability = pBenefit;
    rctSupport = Number(record.rct_p_benefit);
  } else if (pHarm >= 0.8) {
    classification = "Meaningful harm";
    claimProbability = pHarm;
    rctSupport = Number(record.rct_p_harm);
  }
  const likelyDirection = pBenefit >= pHarm ? "Benefit" : "Harm";
  const values = { ...record,
    tte_claim_classification: classification,
    tte_claim_probability: claimProbability,
    tte_likely_direction: likelyDirection,
    rct_support_for_tte_claim: rctSupport,
  };
  return st1Headers.map((header) => typedValue(header, values[header] ?? null));
});
const st1Null = st1Rows.filter((row) => row[18] === "Practical null").length;
const st1Directional = st1Rows.filter((row) => ["Meaningful benefit", "Meaningful harm"].includes(row[18])).length;
const st1Close = st1Rows.filter((row) => Number(row[4]) === 1).length;
assert(st1Null === 35, `ST1 expected 35 practical null claims; found ${st1Null}`);
assert(st1Directional === 34, `ST1 expected 34 directional claims; found ${st1Directional}`);
assert(st1Close === 62, `ST1 expected 62 close emulations; found ${st1Close}`);
st1Records.forEach((record) => {
  const tteSum = Number(record.tte_p_benefit) + Number(record.tte_p_null) + Number(record.tte_p_harm);
  const rctSum = Number(record.rct_p_benefit) + Number(record.rct_p_null) + Number(record.rct_p_harm);
  assert(Math.abs(tteSum - 1) < 1e-8, `ST1 TTE probabilities do not sum to 1 for pair ${record.pair_id}`);
  assert(Math.abs(rctSum - 1) < 1e-8, `ST1 RCT probabilities do not sum to 1 for pair ${record.pair_id}`);
});
setupSheet(
  st1,
  "Supplementary Table ST1 — Pair-level findings",
  `All 106 corrected TTE–RCT pairs, the overall and close-emulation ratio-of-ratios models, and the average-effect practical null split. TTE claims use a probability threshold of 80% and a practical null interval of 0.80–1.25 (±ln[1.25]). Counts: ${st1Null} practical null claims, ${st1Directional} directional claims, ${106 - st1Null - st1Directional} without a strong claim; ${st1Close} close emulations.`,
  "data/derived/analysis_input_106_pairs.csv; results/data/pair_probabilities_primary.csv; corrected source: https://www.bmj.com/content/394/bmj-2026-100303",
  st1Headers.length,
);
const st1RorHeaders = [
  "dataset", "n", "source_studies", "pooled_log_ror", "pooled_ror", "ci_lower", "ci_upper",
  "prediction_interval_lower", "prediction_interval_upper", "tau2_source_study", "tau2_pair",
  "tau2_total", "i2_percent", "mean_abs_log_ror",
];
const st1RorRecords = recordsOfType(st1Source, "ror_model");
assert(st1RorRecords.length === 2, `ST1 expected overall and close-emulation RoR rows; found ${st1RorRecords.length}`);
assert(st1RorRecords.every((record) => [
  "prediction_interval_lower", "prediction_interval_upper", "tau2_source_study", "tau2_pair", "tau2_total",
].every((field) => Number.isFinite(Number(record[field])))),
"ST1 RoR rows must include both prediction-interval limits and all variance components");
const st1RorMatrix = matrixFor(st1RorRecords, st1RorHeaders);
const st1RorBlock = writeDataBlock(st1, 5, "A. Ratio-of-ratios model reconciliation",
  st1RorMatrix[0], st1RorMatrix.slice(1), "ST1RoRModels");
setSemanticFormats(st1, st1RorBlock, st1RorHeaders);

const st1AverageHeaders = ["metric_id", "value"];
const st1AverageRecords = recordsOfType(st1Source, "average_effect_split");
const expectedAverageMetrics = [
  "average_effect_null_n", "average_effect_nonnull_n",
  "average_effect_null_mean_abs_log_ror", "average_effect_nonnull_mean_abs_log_ror",
  "average_effect_null_relative_deviation_pct", "average_effect_nonnull_relative_deviation_pct",
];
assert(st1AverageRecords.length === expectedAverageMetrics.length,
  `ST1 expected six average-effect split rows; found ${st1AverageRecords.length}`);
assert(expectedAverageMetrics.every((metric) => st1AverageRecords.some((record) => record.metric_id === metric)),
  "ST1 average-effect split is missing a registered metric");
const st1AverageMatrix = matrixFor(st1AverageRecords, st1AverageHeaders);
const st1AverageBlock = writeDataBlock(st1, st1RorBlock.nextRow,
  "B. Average-effect practical null split", st1AverageMatrix[0], st1AverageMatrix.slice(1),
  "ST1AverageEffectSplit");
setSemanticFormats(st1, st1AverageBlock, st1AverageHeaders);

const st1Block = writeDataBlock(st1, st1AverageBlock.nextRow, "C. All corrected pairs",
  st1Headers, st1Rows, "ST1PairFindings");
setSemanticFormats(st1, st1Block, st1Headers);
const st1End = writeDictionary(st1, 5, [
  ["close_emulation", "Prespecified corrected-source indicator: 1 = close emulation; 0 = not close."],
  ["benefit_direction_label", "Direction in which the reported effect ratio favours treatment."],
  ["tte_p_null / rct_p_null", "Probability that the benefit-oriented ln effect lies within ±ln(1.25)."],
  ["tte_p_benefit / rct_p_benefit", "Probability that the benefit-oriented ln effect is above +ln(1.25)."],
  ["tte_p_harm / rct_p_harm", "Probability that the benefit-oriented ln effect is below −ln(1.25)."],
  ["tte_claim_classification", "Mutually exclusive TTE classification at the prespecified 80% probability threshold."],
  ["tte_claim_probability", "TTE probability supporting the displayed classification; for unclassified rows, the largest of the three category probabilities."],
  ["rct_support_for_tte_claim", "RCT probability for the TTE-selected category; blank when the TTE has no ≥80% claim."],
  ["rct_same_tte_direction_prob", "RCT probability of a meaningful effect in the TTE-selected benefit/harm direction, irrespective of whether the TTE reaches 80%."],
  ["prediction_interval_*", "Lower and upper limits of the 95% prediction interval for the ratio of ratios."],
  ["tau2_source_study / tau2_pair / tau2_total", "Source-study and pair variance components and their sum from the multilevel random-effects model."],
], 24);
setColumnWidths(st1, combineHeaderRoles(st1Headers, st1RorHeaders, st1AverageHeaders), st1End);
st1.getRange(`A1:A${st1Block.endRow}`).format.columnWidthPx = 310;
st1.getRange(`B1:B${st1Block.endRow}`).format.columnWidthPx = 115;
st1.freezePanes.freezeRows(st1Block.headerRow);
st1.freezePanes.freezeColumns(4);

// ST2: harmonise four conditional analyses into one long-format numeric table.
const st2Configs = [
  { type: "reverse_conditioning", analysis: "Reverse conditioning", subset: "All pairs", conditioning: "RCT", tte: "Raw", rct: "van Zwet-regularised" },
  { type: "close_primary", analysis: "Close-emulation primary", subset: "Close emulations", conditioning: "TTE", tte: "Raw", rct: "van Zwet-regularised" },
  { type: "no_shrink_all", analysis: "Unregularised", subset: "All pairs", conditioning: "TTE", tte: "Raw", rct: "Unregularised" },
  { type: "no_shrink_close", analysis: "Unregularised close", subset: "Close emulations", conditioning: "TTE", tte: "Raw", rct: "Unregularised" },
];
const st2Headers = [
  "analysis", "subset", "conditioning_estimate", "tte_specification", "rct_specification",
  "question", "n", "supporting_estimate", "support_gt_50_count", "support_gt_50_rate",
  "support_ge_80_count", "support_ge_80_rate", "median_support_probability",
];
const st2Rows = [];
for (const config of st2Configs) {
  const records = recordsOfType(st2Source, config.type);
  assert(records.length === 4, `ST2 ${config.type} expected 4 rows; found ${records.length}`);
  for (const record of records) {
    const supportPrefix = config.conditioning === "TTE" ? "RCT" : "TTE";
    const support50Key = `${supportPrefix} support >50%`;
    const support80Key = `${supportPrefix} support ≥80%`;
    const medianKey = `Median ${supportPrefix} support`;
    const support50 = parseSupport(record[support50Key]);
    const support80 = parseSupport(record[support80Key]);
    const question = normaliseProbabilityLabel(record.Question);
    st2Rows.push([
      config.analysis, config.subset, config.conditioning, config.tte, config.rct,
      question, Number(record.n), config.conditioning === "TTE" ? "RCT" : "TTE",
      support50.count, support50.rate, support80.count, support80.rate,
      parsePercentage(record[medianKey]),
    ]);
  }
}
assert(st2Rows.length === 16, `ST2 expected 16 long-format rows; found ${st2Rows.length}`);
assert(st2Rows.every((row) => row[8] !== null && row[10] !== null && row[8] <= row[6] && row[10] <= row[6]),
  "ST2 support-count parse failed");
setupSheet(
  st2,
  "Supplementary Table ST2 — Conditional sensitivity analyses",
  "Long-format summary of reverse conditioning, the close-emulation primary subset, and the all-pair and close-emulation unregularised analyses. Rates are stored as numeric proportions; counts retain their exact numerators.",
  "results/data/pair_probabilities_primary.csv, results/data/pair_probabilities_no_shrinkage.csv and results/data/ror_summary.csv",
  14,
);
const st2Block = writeDataBlock(st2, 5, "Conditional analyses", st2Headers, st2Rows, "ST2ConditionalSensitivities");
setSemanticFormats(st2, st2Block, st2Headers);
const st2RorHeaders = [
  "dataset", "n", "source_studies", "pooled_log_ror", "pooled_ror", "ci_lower", "ci_upper",
  "prediction_interval_lower", "prediction_interval_upper", "tau2_source_study", "tau2_pair",
  "tau2_total", "i2_percent", "mean_abs_log_ror",
];
const st2RorMatrix = matrixFor(recordsOfType(st2Source, "close_ror"), st2RorHeaders);
assert(st2RorMatrix.length - 1 === 1, `ST2 expected one close-emulation RoR row; found ${st2RorMatrix.length - 1}`);
const st2RorBlock = writeDataBlock(st2, st2Block.nextRow, "Close-emulation ratio-of-ratios model",
  st2RorMatrix[0], st2RorMatrix.slice(1), "ST2CloseRoRModel");
setSemanticFormats(st2, st2RorBlock, st2RorHeaders);
const st2End = writeDictionary(st2, 5, [
  ["conditioning_estimate", "Design whose probability threshold defines the selected claim set."],
  ["tte_specification / rct_specification", "Raw normal-likelihood or van Zwet mixture-regularised probability specification."],
  ["question", "Selected claim and probability threshold; practical null means the 0.80–1.25 ratio interval."],
  ["supporting_estimate", "Other design used to assess support for the selected claim."],
  ["support_gt_50_count / rate", "Number and proportion of selected claims with support probability greater than 50%."],
  ["support_ge_80_count / rate", "Number and proportion of selected claims with support probability at least 80%."],
  ["median_support_probability", "Median support probability among selected claims."],
  ["pooled_ror / ci_* / prediction_interval_*", "Pooled ratio-of-ratios, its 95% confidence interval, and 95% prediction interval for close emulations."],
  ["tau2_source_study / tau2_pair / tau2_total / i2_percent", "Variance components from the source-study and pair-clustered model, their sum, and the corresponding I²."],
], 15);
setColumnWidths(st2, combineHeaderRoles(st2Headers, st2RorHeaders), st2End);
st2.getRange(`A1:A${st2End}`).format.columnWidthPx = 240;
st2.getRange(`B1:B${st2End}`).format.columnWidthPx = 220;
st2.freezePanes.freezeRows(st2Block.headerRow);
st2.freezePanes.freezeColumns(2);

// ST3: retain the three logically distinct machine-readable blocks on one worksheet.
const st3TargetHeaders = [
  "trial", "claim_type", "source_native_target", "original_measure", "conversion_ratio",
  "log_target_magnitude", "cohens_d_magnitude", "conversion_status", "endpoint_match_v9",
  "source_url", "source_location", "valid_votes", "evidence_confidence",
  "material_numeric_change_after_audit", "adjudication_note", "notes",
];
const st3SummaryHeaders = [
  "design", "threshold_definition", "claim", "n", "support_gt_50_count",
  "support_gt_50_rate", "support_ge_80_count", "support_ge_80_rate",
  "median_support_probability",
];
const st3PairHeaders = [
  "pair_id", "source_study_id", "trial_name", "outcome", "underlying_trial", "trial",
  "design_group", "exact_endpoint", "threshold_definition", "target_delta",
  "tte_prob_theta_mu", "tte_prob_benefit_theta_mu", "tte_prob_theta_sd",
  "tte_prob_p_benefit", "tte_prob_p_null", "tte_prob_p_harm", "rct_prob_theta_mu",
  "rct_prob_benefit_theta_mu", "rct_prob_theta_sd", "rct_prob_p_benefit",
  "rct_prob_p_null", "rct_prob_p_harm", "tte_direction",
  "tte_directional_target_probability", "rct_same_direction_probability",
  "tte_noninferior_probability", "rct_noninferior_probability",
];
const st3Targets = matrixFor(recordsOfType(st3Source, "trial_target"), st3TargetHeaders);
const st3SummaryRecords = recordsOfType(st3Source, "exact_endpoint_summary");
const st3SummaryRows = st3SummaryRecords.map((record) => {
  const support50 = parseSupport(record["RCT support >50%"]);
  const support80 = parseSupport(record["RCT support ≥80%"]);
  return [record.Design, record.threshold_definition, normaliseProbabilityLabel(record.Claim), Number(record.n),
    support50.count, support50.rate, support80.count, support80.rate,
    parsePercentage(record["Median RCT support"])];
});
const st3Summary = [st3SummaryHeaders, ...st3SummaryRows];
const st3Pairs = matrixFor(recordsOfType(st3Source, "pair_level_target"), st3PairHeaders);
assert(st3Targets.length - 1 === 73, `ST3 expected 73 target definitions; found ${st3Targets.length - 1}`);
assert(st3Summary.length - 1 === 8, `ST3 expected 8 exact-endpoint summary rows; found ${st3Summary.length - 1}`);
assert(st3Pairs.length - 1 === 194, `ST3 expected 194 pair-threshold rows; found ${st3Pairs.length - 1}`);
const st3MaxColumns = Math.max(st3Targets[0].length, st3Summary[0].length, st3Pairs[0].length);
setupSheet(
  st3,
  "Supplementary Table ST3 — Trial targets, margins and target-specific results",
  "The target audit contains 73 trial-level thresholds. Pair-level results contain 97 linked TTE–RCT pairs evaluated twice (trial-specific threshold and fixed ratio 1.25), giving 194 rows. Exact-endpoint summaries are reported separately within this sheet.",
  "data/reference/trial_design_targets_adjudicated.csv; data/reference/trial_target_family_links.csv; row-specific publication URLs appear in the trial-target block",
  st3MaxColumns,
  "Target conversion assumptions and endpoint matches are manually adjudicated. Treat rows marked as approximate accordingly; the target-reference inputs do not have a standalone redistribution licence.",
);
let st3Row = 6;
const st3TargetBlock = writeDataBlock(st3, st3Row, "A. Trial-design targets and margins", st3Targets[0], st3Targets.slice(1), "ST3TrialTargets");
setSemanticFormats(st3, st3TargetBlock, st3Targets[0]);
st3Row = st3TargetBlock.nextRow;
const st3SummaryBlock = writeDataBlock(st3, st3Row, "B. Exact-endpoint sensitivity summary", st3Summary[0], st3Summary.slice(1), "ST3ExactEndpointSummary");
setSemanticFormats(st3, st3SummaryBlock, st3Summary[0]);
st3Row = st3SummaryBlock.nextRow;
const st3PairBlock = writeDataBlock(st3, st3Row, "C. Pair-level target calculations", st3Pairs[0], st3Pairs.slice(1), "ST3PairTargetResults");
setSemanticFormats(st3, st3PairBlock, st3Pairs[0]);
st3Row = st3PairBlock.nextRow;
const st3End = writeDictionary(st3, 6, [
  ["conversion_ratio / log_target_magnitude", "Adjudicated target or non-inferiority margin expressed as a ratio and its absolute natural-log magnitude."],
  ["conversion_status", "Whether the conversion was exact or approximate and, where relevant, the source effect measure."],
  ["endpoint_match_v9 / exact_endpoint", "Trial-level and pair-level indicators of whether the TTE outcome matched the target-trial endpoint used to define the threshold."],
  ["threshold_definition", "Trial-specific adjudicated threshold or the fixed ratio 1.25 comparator."],
  ["tte_prob_p_* / rct_prob_p_*", "Raw TTE and van Zwet-regularised RCT probabilities relative to the row-specific threshold."],
  ["tte_directional_target_probability", "TTE probability of a target-sized effect in its more likely benefit/harm direction."],
  ["rct_same_direction_probability", "RCT probability of a target-sized effect in the direction selected by the TTE."],
  ["tte_noninferior_probability / rct_noninferior_probability", "Probability of not crossing the harm-oriented non-inferiority margin."],
], 28);
setColumnWidths(st3, combineHeaderRoles(st3Targets[0], st3Summary[0], st3Pairs[0]), st3End);
st3.freezePanes.freezeRows(st3TargetBlock.headerRow);
st3.freezePanes.freezeColumns(4);

// ST4: mixture specification, numerical summary, and pair-level graded sensitivity.
const st4MixtureHeaders = ["component", "prior_weight", "snr_sd"];
const st4SummaryHeaders = [
  "subset", "prior_specification", "snr_scale", "claim", "n",
  "support_gt_50_count", "support_gt_50_rate", "support_ge_80_count",
  "support_ge_80_rate", "median_support_probability",
];
const st4PairHeaders = [
  "pair_id", "source_study_id", "trial_name", "outcome", "close_emulation",
  "prior_specification", "snr_scale", "scenario_order", "tte_p_benefit", "tte_p_null",
  "tte_p_harm", "rct_p_benefit", "rct_p_null", "rct_p_harm",
  "rct_same_tte_direction_prob",
];
const st4Mixture = matrixFor(recordsOfType(st4Source, "prior_mixture"), st4MixtureHeaders);
const st4SummaryRecords = recordsOfType(st4Source, "sensitivity_summary");
const st4SummaryRows = st4SummaryRecords.map((record) => {
  const support50 = parseSupport(record["RCT support >50%"]);
  const support80 = parseSupport(record["RCT support ≥80%"]);
  return [record.Subset, record["Prior specification"], typedValue("snr_scale", record["SNR scale"]), normaliseProbabilityLabel(record.Claim),
    Number(record.n), support50.count, support50.rate, support80.count, support80.rate,
    Number(record["Median RCT support"])];
});
const st4Summary = [st4SummaryHeaders, ...st4SummaryRows];
const st4Pairs = matrixFor(recordsOfType(st4Source, "pair_level"), st4PairHeaders);
assert(st4Mixture.length - 1 === 4, `ST4 expected 4 mixture components; found ${st4Mixture.length - 1}`);
assert(st4Summary.length - 1 === 28, `ST4 expected 28 summary rows; found ${st4Summary.length - 1}`);
assert(st4Pairs.length - 1 === 742, `ST4 expected 742 pair-scenario rows; found ${st4Pairs.length - 1}`);
const st4MaxColumns = Math.max(st4Mixture[0].length, st4Summary[0].length, st4Pairs[0].length);
setupSheet(
  st4,
  "Supplementary Table ST4 — van Zwet prior and graded prior sensitivity",
  "Four-component signal-to-noise-ratio mixture and seven RCT prior-width scenarios. Raw TTE claim selection is held fixed; only RCT regularisation changes. Pair-level probabilities provide a complete audit trail for all 106 pairs × 7 scenarios.",
  "results/data/prior_sensitivity_summary.csv and results/data/prior_sensitivity_pair_level.csv; van Zwet et al., NEJM Evidence 2024, https://doi.org/10.1056/EVIDoa2300003",
  st4MaxColumns,
);
let st4Row = 5;
const st4MixtureBlock = writeDataBlock(st4, st4Row, "A. Primary van Zwet mixture", st4Mixture[0], st4Mixture.slice(1), "ST4PriorMixture");
setSemanticFormats(st4, st4MixtureBlock, st4Mixture[0]);
st4Row = st4MixtureBlock.nextRow;
const st4SummaryBlock = writeDataBlock(st4, st4Row, "B. Graded prior-sensitivity summary", st4Summary[0], st4Summary.slice(1), "ST4PriorSummary");
setSemanticFormats(st4, st4SummaryBlock, st4Summary[0]);
st4Row = st4SummaryBlock.nextRow;
const st4PairBlock = writeDataBlock(st4, st4Row, "C. Pair-level graded prior sensitivity", st4Pairs[0], st4Pairs.slice(1), "ST4PriorPairLevel");
setSemanticFormats(st4, st4PairBlock, st4Pairs[0]);
st4Row = st4PairBlock.nextRow;
const st4End = writeDictionary(st4, 5, [
  ["prior_weight", "Mixture weight for the signal-to-noise component; the four weights sum to 1."],
  ["snr_sd", "Standard deviation of the component's true signal-to-noise ratio."],
  ["snr_scale", "Multiplier applied to each primary mixture component width; blank for no regularisation."],
  ["scenario_order", "Ordering from stronger regularisation to no regularisation."],
  ["support_gt_50 / support_ge_80", "Count of TTE-selected claims with RCT support above 50% or at least 80%."],
  ["median_support", "Median RCT probability supporting the TTE-selected category."],
  ["rct_same_tte_direction_prob", "RCT probability of a meaningful effect in the TTE-selected direction."],
], 16);
setColumnWidths(st4, combineHeaderRoles(st4Mixture[0], st4Summary[0], st4Pairs[0]), st4End);
st4.freezePanes.freezeRows(st4MixtureBlock.headerRow);
st4.freezePanes.freezeColumns(4);

// ST5: numeric 2×2 diagnostic with the estimand warning visible before the table.
const st5NumericHeaders = [
  "TTE specification", "RCT specification", "Subset", "Claim", "n", "support_gt_50",
  "support_ge_80", "median_support",
];
const st5Numeric = matrixFor(recordsOfType(st5Source, "diagnostic_numeric"), st5NumericHeaders);
assert(st5Numeric.length - 1 === 16, `ST5 expected 16 diagnostic rows; found ${st5Numeric.length - 1}`);
const st5Headers = st5Numeric[0];
const st5Rows = st5Numeric.slice(1);
setupSheet(
  st5,
  "Supplementary Table ST5 — 2×2 regularisation diagnostic",
  "Diagnostic cross of unregularised versus van Zwet-regularised TTE and RCT estimates, shown for all pairs and close emulations. This table is a stress test and is not part of the primary or sensitivity estimands.",
  "Canonical 106-pair input; diagnostic computation in R/tables.R and results/data probability files",
  st5Headers.length,
  "DIAGNOSTIC ONLY — Regularising TTE estimates changes which TTE claims are selected and assumes unestablished cross-design exchangeability. Do not present both-regularised results as a primary or sensitivity estimand.",
);
const st5Block = writeDataBlock(st5, 6, "2×2 regularisation stress test", st5Headers, st5Rows, "ST5RegularisationDiagnostic");
setSemanticFormats(st5, st5Block, st5Headers);
const st5End = writeDictionary(st5, 6, [
  ["TTE specification / RCT specification", "Whether probabilities are calculated from the unregularised likelihood or the van Zwet mixture-regularised distribution."],
  ["Subset", "All 106 pairs or the 62 prespecified close-emulation pairs."],
  ["Claim", "TTE-selected meaningful benefit/harm or practical null category at the 80% probability threshold."],
  ["n", "Number of TTE-selected claims under that specification and subset."],
  ["support_gt_50 / support_ge_80", "Number of selected claims with RCT support above 50% or at least 80%."],
  ["median_support", "Median RCT probability supporting the TTE-selected category."],
  ["Cross-design exchangeability", "Not established: the empirical RCT prior is not assumed valid for TTE estimates in primary analyses."],
], 9);
setColumnWidths(st5, st5Headers, st5End);
st5.freezePanes.freezeRows(st5Block.headerRow);
st5.freezePanes.freezeColumns(2);

await fs.mkdir(canonicalOutputDir, { recursive: true });
await fs.mkdir(previewDir, { recursive: true });

const output = await SpreadsheetFile.exportXlsx(workbook);
await output.save(canonicalOutputPath);

const sha256 = async (filePath) => crypto.createHash("sha256")
  .update(await fs.readFile(filePath)).digest("hex");
const canonicalHash = await sha256(canonicalOutputPath);

const finalWorkbook = await importWorkbook(canonicalOutputPath);
const finalSheets = finalWorkbook.worksheets.items.map((sheet) => sheet.name);
assert(JSON.stringify(finalSheets) === JSON.stringify(["ST1", "ST2", "ST3", "ST4", "ST5"]),
  `Final workbook sheet contract failed: ${finalSheets.join(", ")}`);
const exportedRowCount = (sheetName, range) => {
  const matrix = finalWorkbook.worksheets.getItem(sheetName).getRange(range).values;
  return matrix.slice(1).filter((row) => row.some((value) => value !== null && value !== "")).length;
};
const assertNumericBlock = (sheetName, block, headers) => {
  if (block.endRow < block.dataStartRow) return;
  const firstColumn = columnName(block.startColumn);
  const lastColumn = columnName(block.startColumn + headers.length - 1);
  const matrix = finalWorkbook.worksheets.getItem(sheetName)
    .getRange(`${firstColumn}${block.dataStartRow}:${lastColumn}${block.endRow}`).values;
  headers.forEach((header, columnIndex) => {
    if (!NUMERIC_HEADERS.has(header)) return;
    matrix.forEach((row, rowIndex) => {
      const value = row[columnIndex];
      if (value === null || value === undefined || value === "") return;
      assert(typeof value === "number" && Number.isFinite(value),
        `${sheetName}!${columnName(block.startColumn + columnIndex)}${block.dataStartRow + rowIndex} ` +
        `must be numeric for ${header}; found ${JSON.stringify(value)}`);
    });
  });
};
assert(exportedRowCount("ST1", `A${st1RorBlock.headerRow}:N${st1RorBlock.endRow}`) === 2,
  "Exported ST1 RoR model count failed");
assert(exportedRowCount("ST1", `A${st1AverageBlock.headerRow}:B${st1AverageBlock.endRow}`) === 6,
  "Exported ST1 average-effect split count failed");
assert(exportedRowCount("ST1", `A${st1Block.headerRow}:W${st1Block.endRow}`) === 106,
  "Exported ST1 pair count failed");
assert(exportedRowCount("ST2", "A6:M22") === 16, "Exported ST2 conditional count failed");
assert(exportedRowCount("ST2", "A25:N26") === 1, "Exported ST2 close-RoR count failed");
assert(exportedRowCount("ST3", "A7:P80") === 73, "Exported ST3 target count failed");
assert(exportedRowCount("ST3", "A83:I91") === 8, "Exported ST3 summary count failed");
assert(exportedRowCount("ST3", "A94:AA288") === 194, "Exported ST3 pair-target count failed");
assert(exportedRowCount("ST4", "A6:C10") === 4, "Exported ST4 mixture count failed");
assert(exportedRowCount("ST4", "A13:J41") === 28, "Exported ST4 summary count failed");
assert(exportedRowCount("ST4", "A44:O786") === 742, "Exported ST4 pair-scenario count failed");
assert(exportedRowCount("ST5", "A7:H23") === 16, "Exported ST5 diagnostic count failed");
[
  ["ST1", st1RorBlock, st1RorHeaders],
  ["ST1", st1AverageBlock, st1AverageHeaders],
  ["ST1", st1Block, st1Headers],
  ["ST2", st2Block, st2Headers],
  ["ST2", st2RorBlock, st2RorHeaders],
  ["ST3", st3TargetBlock, st3Targets[0]],
  ["ST3", st3SummaryBlock, st3Summary[0]],
  ["ST3", st3PairBlock, st3Pairs[0]],
  ["ST4", st4MixtureBlock, st4Mixture[0]],
  ["ST4", st4SummaryBlock, st4Summary[0]],
  ["ST4", st4PairBlock, st4Pairs[0]],
  ["ST5", st5Block, st5Headers],
].forEach(([sheetName, block, headers]) => assertNumericBlock(sheetName, block, headers));
const expectedTableCounts = { ST1: 4, ST2: 3, ST3: 4, ST4: 4, ST5: 2 };
for (const [sheetName, expectedCount] of Object.entries(expectedTableCounts)) {
  const actualCount = finalWorkbook.worksheets.getItem(sheetName).tables.items.length;
  assert(actualCount === expectedCount,
    `Exported ${sheetName} table count failed: expected ${expectedCount}; found ${actualCount}`);
}
const formulaErrorPattern = /#REF!|#DIV\/0!|#VALUE!|#NAME\?|#N\/A/;
for (const sheet of finalWorkbook.worksheets.items) {
  const used = sheet.getUsedRange(true);
  const values = used ? used.values : [];
  const formulas = used ? used.formulas : [];
  assert(!values.flat().some((value) => formulaErrorPattern.test(String(value ?? ""))),
    `Formula-error value found in ${sheet.name}`);
  assert(!formulas.flat().some((value) => formulaErrorPattern.test(String(value ?? ""))),
    `Formula-error expression found in ${sheet.name}`);
}

const renderRequests = [
  { sheetName: "ST1", range: `A1:W${st1Block.headerRow + 10}`, file: "ST1.png" },
  { sheetName: "ST2", range: "A1:N42", file: "ST2.png" },
  { sheetName: "ST3", range: "A1:AA24", file: "ST3.png" },
  { sheetName: "ST4", range: "A1:O44", file: "ST4.png" },
  { sheetName: "ST5", range: "A1:H24", file: "ST5.png" },
  { sheetName: "ST3", range: `A${st3PairBlock.headerRow - 1}:AA${st3PairBlock.headerRow + 10}`, file: "ST3_pair_level.png" },
  { sheetName: "ST4", range: `A${st4PairBlock.headerRow - 1}:O${st4PairBlock.headerRow + 10}`, file: "ST4_pair_level.png" },
  { sheetName: "ST1", range: `Y5:Z${st1End - 1}`, file: "ST1_dictionary.png" },
  { sheetName: "ST2", range: `P5:Q${st2End - 1}`, file: "ST2_dictionary.png" },
  { sheetName: "ST3", range: `AC6:AD${st3End - 1}`, file: "ST3_dictionary.png" },
  { sheetName: "ST4", range: `Q5:R${st4End - 1}`, file: "ST4_dictionary.png" },
  { sheetName: "ST5", range: `J6:K${st5End - 1}`, file: "ST5_dictionary.png" },
];
for (const request of renderRequests) {
  const preview = await finalWorkbook.render({
    sheetName: request.sheetName,
    range: request.range,
    scale: 1,
    format: "png",
  });
  await fs.writeFile(path.join(previewDir, request.file), new Uint8Array(await preview.arrayBuffer()));
}
await fs.rm(`${canonicalOutputPath}.inspect.ndjson`, { force: true });

console.log(JSON.stringify({
  canonicalOutputPath,
  sha256: canonicalHash,
  sheets: finalSheets,
  reconciliations: {
    ST1: {
      pairs: 106,
      practical_null_claims: st1Null,
      directional_claims: st1Directional,
      close_emulations: st1Close,
      ror_model_rows: st1RorRecords.length,
      average_effect_split_rows: st1AverageRecords.length,
    },
    ST2: { conditional_rows: st2Rows.length, close_ror_rows: st2RorMatrix.length - 1 },
    ST3: { target_definitions: 73, exact_endpoint_summary_rows: 8, pair_threshold_rows: 194 },
    ST4: { mixture_components: 4, summary_rows: 28, pair_scenario_rows: 742 },
    ST5: { diagnostic_rows: 16 },
  },
  previewDir,
}, null, 2));
