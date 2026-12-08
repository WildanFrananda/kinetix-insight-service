import {
  ADDRESS_CRF_FEATURE_COLUMNS,
  assembleTaggedAddress,
  buildCrfAttributeMatrix,
  decodeCrfSequence,
  prepareGazetteerSets,
  tagWithGazetteer,
  tokenizeAddress
} from "./crf_engine.js";

const FIELD_NAMES = [
  "street",
  "number",
  "rt",
  "rw",
  "village",
  "district",
  "city",
  "province",
  "postal_code"
];

const inputEl = document.getElementById("address-input");
const fieldsBody = document.getElementById("fields-body");
const tokensBody = document.getElementById("tokens-body");
const confidenceEl = document.getElementById("confidence-val");
const latencyEl = document.getElementById("latency-val");
const badgeEl = document.getElementById("model-badge");

let modelWeights = null;
let gazetteerSets = null;
let featureColumns = ADDRESS_CRF_FEATURE_COLUMNS;

function makeTagPill(labelText) {
  const span = document.createElement("span");
  span.className = labelText === "O" ? "tag-pill tag-o" : "tag-pill";
  span.textContent = labelText;
  return span;
}

function renderFieldsTable(crfParsed, baseParsed) {
  fieldsBody.replaceChildren();
  for (const field of FIELD_NAMES) {
    const tr = document.createElement("tr");

    const th = document.createElement("th");
    th.scope = "row";
    th.textContent = field;

    const tdCrf = document.createElement("td");
    const crfVal = crfParsed[field];
    tdCrf.textContent = crfVal || "—";
    if (!crfVal) {
      tdCrf.className = "empty-cell";
    }

    const tdBase = document.createElement("td");
    const baseVal = baseParsed[field];
    tdBase.textContent = baseVal || "—";
    if (!baseVal) {
      tdBase.className = "empty-cell";
    }

    tr.append(th, tdCrf, tdBase);
    fieldsBody.append(tr);
  }
}

function renderTokensTable(tokens, crfLabels, marginals, baseLabels) {
  tokensBody.replaceChildren();
  for (let i = 0; i < tokens.length; i += 1) {
    const tr = document.createElement("tr");

    const th = document.createElement("th");
    th.scope = "row";
    th.textContent = tokens[i];

    const tdCrf = document.createElement("td");
    tdCrf.append(makeTagPill(crfLabels[i]));

    const tdMarg = document.createElement("td");
    tdMarg.textContent = `${(marginals[i] * 100).toFixed(1)}%`;

    const tdBase = document.createElement("td");
    tdBase.append(makeTagPill(baseLabels[i]));

    tr.append(th, tdCrf, tdMarg, tdBase);
    tokensBody.append(tr);
  }
}

function runInference() {
  if (!modelWeights || !gazetteerSets) {
    return;
  }

  const started = performance.now();
  const tokens = tokenizeAddress(inputEl.value);
  const attrRows = buildCrfAttributeMatrix(tokens, gazetteerSets, featureColumns);
  const crfOut = decodeCrfSequence(attrRows, modelWeights);
  const crfParsed = assembleTaggedAddress(tokens, crfOut.labels);
  const baseOut = tagWithGazetteer(tokens, gazetteerSets);
  const elapsedMs = performance.now() - started;

  confidenceEl.textContent = tokens.length > 0 ? `${(crfOut.confidence * 100).toFixed(1)}%` : "—";
  latencyEl.textContent = `${elapsedMs.toFixed(2)} ms`;
  renderFieldsTable(crfParsed, baseOut.parsed);
  renderTokensTable(tokens, crfOut.labels, crfOut.marginals, baseOut.labels);
}

async function init() {
  try {
    const [weightsRes, gazRes, manifestRes] = await Promise.all([
      fetch("./data/crf_weights.json"),
      fetch("./data/gazetteer.json"),
      fetch("./data/manifest.json")
    ]);

    if (!weightsRes.ok || !gazRes.ok || !manifestRes.ok) {
      throw new Error("failed to load static model assets");
    }

    const [weights, rawGaz, manifest] = await Promise.all([
      weightsRes.json(),
      gazRes.json(),
      manifestRes.json()
    ]);

    modelWeights = weights;
    gazetteerSets = prepareGazetteerSets(rawGaz);
    if (Array.isArray(manifest.feature_columns) && manifest.feature_columns.length > 0) {
      featureColumns = manifest.feature_columns;
    }

    const shortCommit = String(weights.model_commit || manifest.commit_sha || "").slice(0, 8);
    badgeEl.textContent = `v${manifest.model_version} · ${shortCommit || "pinned"} · 0 .rds`;
    runInference();
  } catch (err) {
    badgeEl.textContent = "Model load failed";
    confidenceEl.textContent = String(err.message || err);
  }
}

inputEl.addEventListener("input", runInference);

for (const btn of document.querySelectorAll(".sample-btn")) {
  btn.addEventListener("click", () => {
    inputEl.value = btn.dataset.sample || "";
    runInference();
  });
}

init();
