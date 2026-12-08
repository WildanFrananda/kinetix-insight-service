export const ADDRESS_CRF_FEATURE_COLUMNS = [
  "lower",
  "shape",
  "prefix2",
  "prefix3",
  "suffix2",
  "suffix3",
  "is_digits",
  "is_postal",
  "is_alnum_mixed",
  "has_dot",
  "is_street_prefix",
  "is_number_prefix",
  "is_rt_marker",
  "is_rw_marker",
  "is_village_prefix",
  "is_district_prefix",
  "is_city_prefix",
  "is_province_prefix",
  "pos_bucket",
  "prev_lower",
  "prev2_lower",
  "next_lower",
  "next2_lower",
  "prev_shape",
  "next_shape",
  "prev_is_comma",
  "next_is_comma",
  "prev_is_street_prefix",
  "prev_is_number_prefix",
  "prev_is_village_prefix",
  "prev_is_district_prefix",
  "prev_is_city_prefix",
  "prev_is_rt_marker",
  "prev_is_rw_marker",
  "in_village",
  "in_district",
  "in_city",
  "in_province",
  "in_city_alias",
  "prev_in_city",
  "next_in_city"
];

export const CANONICAL_CITY_ALIASES = {
  jakpus: "Jakarta Pusat",
  jaksel: "Jakarta Selatan",
  jakbar: "Jakarta Barat",
  jaktim: "Jakarta Timur",
  jakut: "Jakarta Utara",
  bdg: "Bandung",
  sby: "Surabaya",
  jogja: "Yogyakarta",
  yogya: "Yogyakarta",
  smg: "Semarang",
  tgr: "Tangerang",
  tangsel: "Tangerang Selatan",
  bks: "Bekasi",
  dpk: "Depok",
  mdn: "Medan",
  mks: "Makassar",
  dps: "Denpasar",
  plg: "Palembang",
  mlg: "Malang",
  solo: "Surakarta"
};

const STREET_PREFIXES = new Set(["jl", "jln", "jalan", "gg", "gang", "komp", "komplek", "perum", "blok", "kav"]);
const NUMBER_PREFIXES = new Set(["no", "nomor", "nmr"]);
const VILLAGE_PREFIXES = new Set(["kel", "kelurahan", "desa", "ds"]);
const DISTRICT_PREFIXES = new Set(["kec", "kecamatan"]);
const CITY_PREFIXES = new Set(["kab", "kabupaten", "kota"]);
const PROVINCE_PREFIXES = new Set(["prov", "provinsi", "dki", "diy"]);
const STOP_MARKERS = new Set([
  ",",
  "/",
  "no",
  "nomor",
  "nmr",
  "rt",
  "rw",
  "kel",
  "kelurahan",
  "desa",
  "ds",
  "kec",
  "kecamatan",
  "kab",
  "kabupaten",
  "kota",
  "prov",
  "provinsi"
]);

export function normalizeAddressText(rawAddress) {
  if (typeof rawAddress !== "string") {
    return "";
  }
  return rawAddress.trim().replace(/\s+/g, " ");
}

export function tokenizeAddress(rawAddress) {
  const cleaned = normalizeAddressText(rawAddress);
  if (!cleaned) {
    return [];
  }
  const spaced = cleaned.replace(/([,/\-])/g, " $1 ");
  return spaced
    .replace(/\s+/g, " ")
    .trim()
    .split(" ")
    .filter((tok) => tok.length > 0);
}

export function prepareGazetteerSets(rawGazetteer) {
  const toSet = (arr) => {
    const out = new Set();
    if (Array.isArray(arr)) {
      for (const item of arr) {
        const clean = String(item).trim().toLowerCase();
        if (clean.length > 0) {
          out.add(clean);
        }
      }
    }
    return out;
  };
  return {
    villages: toSet(rawGazetteer.villages),
    districts: toSet(rawGazetteer.districts),
    cities: toSet(rawGazetteer.cities),
    provinces: toSet(rawGazetteer.provinces)
  };
}

function tokenWordShape(tok) {
  return tok.replace(/[A-Z]+/g, "X").replace(/[a-z]+/g, "x").replace(/[0-9]+/g, "d");
}

function matchNgramGazetteer(lowerTokens, phraseSet) {
  const n = lowerTokens.length;
  const hits = new Array(n).fill(false);
  if (n === 0 || !phraseSet || phraseSet.size === 0) {
    return hits;
  }
  for (const span of [3, 2, 1]) {
    if (n < span) {
      continue;
    }
    for (let start = 0; start <= n - span; start += 1) {
      const phrase = lowerTokens.slice(start, start + span).join(" ");
      if (phrase.length > 0 && phraseSet.has(phrase)) {
        for (let k = start; k < start + span; k += 1) {
          hits[k] = true;
        }
      }
    }
  }
  return hits;
}

function shiftArr(arr, offset, pad) {
  const n = arr.length;
  const out = new Array(n);
  for (let i = 0; i < n; i += 1) {
    const src = i - offset;
    out[i] = src >= 0 && src < n ? arr[src] : pad;
  }
  return out;
}

export function buildCrfAttributeMatrix(tokens, gazetteer, featureColumns = ADDRESS_CRF_FEATURE_COLUMNS) {
  const n = tokens.length;
  const lower = tokens.map((t) => t.toLowerCase());
  const cleanLower = lower.map((t) => t.replace(/\.$/, ""));
  const shapes = tokens.map(tokenWordShape);

  const isStreetPrefix = cleanLower.map((t) => STREET_PREFIXES.has(t));
  const isNumberPrefix = cleanLower.map((t) => NUMBER_PREFIXES.has(t));
  const isRtMarker = cleanLower.map((t, i) => t === "rt" || /^rt\.?[0-9]+$/.test(lower[i]));
  const isRwMarker = cleanLower.map((t, i) => t === "rw" || /^rw\.?[0-9]+$/.test(lower[i]));
  const isVillagePrefix = cleanLower.map((t) => VILLAGE_PREFIXES.has(t));
  const isDistrictPrefix = cleanLower.map((t) => DISTRICT_PREFIXES.has(t));
  const isCityPrefix = cleanLower.map((t) => CITY_PREFIXES.has(t));
  const isProvincePrefix = cleanLower.map((t) => PROVINCE_PREFIXES.has(t));
  const isComma = tokens.map((t) => t === ",");

  const inVillage = matchNgramGazetteer(cleanLower, gazetteer.villages);
  const inDistrict = matchNgramGazetteer(cleanLower, gazetteer.districts);
  const inCity = matchNgramGazetteer(cleanLower, gazetteer.cities);
  const inProvince = matchNgramGazetteer(cleanLower, gazetteer.provinces);

  const prevLower = shiftArr(lower, 1, "<BOS>");
  const prev2Lower = shiftArr(lower, 2, "<BOS2>");
  const nextLower = shiftArr(lower, -1, "<EOS>");
  const next2Lower = shiftArr(lower, -2, "<EOS2>");
  const prevShape = shiftArr(shapes, 1, "<BOS>");
  const nextShape = shiftArr(shapes, -1, "<EOS>");
  const prevIsComma = shiftArr(isComma, 1, false);
  const nextIsComma = shiftArr(isComma, -1, false);
  const prevIsStreetPrefix = shiftArr(isStreetPrefix, 1, false);
  const prevIsNumberPrefix = shiftArr(isNumberPrefix, 1, false);
  const prevIsVillagePrefix = shiftArr(isVillagePrefix, 1, false);
  const prevIsDistrictPrefix = shiftArr(isDistrictPrefix, 1, false);
  const prevIsCityPrefix = shiftArr(isCityPrefix, 1, false);
  const prevIsRtMarker = shiftArr(isRtMarker, 1, false);
  const prevIsRwMarker = shiftArr(isRwMarker, 1, false);
  const prevInCity = shiftArr(inCity, 1, false);
  const nextInCity = shiftArr(inCity, -1, false);

  const rows = new Array(n);
  for (let i = 0; i < n; i += 1) {
    const tok = tokens[i];
    const lw = lower[i];
    const relPos = n > 1 ? i / (n - 1) : 0.0;
    const posBucket =
      relPos <= 0.2 ? "start" : relPos <= 0.4 ? "early" : relPos <= 0.65 ? "mid" : relPos <= 0.85 ? "late" : "end";

    const featureMap = {
      lower: lw,
      shape: shapes[i],
      prefix2: lw.slice(0, Math.min(lw.length, 2)),
      prefix3: lw.slice(0, Math.min(lw.length, 3)),
      suffix2: lw.slice(Math.max(0, lw.length - 2)),
      suffix3: lw.slice(Math.max(0, lw.length - 3)),
      is_digits: /^[0-9]+$/.test(tok) ? "1" : "0",
      is_postal: /^[0-9]{5}$/.test(tok) ? "1" : "0",
      is_alnum_mixed: /[A-Za-z]/.test(tok) && /[0-9]/.test(tok) ? "1" : "0",
      has_dot: /\./.test(tok) ? "1" : "0",
      is_street_prefix: isStreetPrefix[i] ? "1" : "0",
      is_number_prefix: isNumberPrefix[i] ? "1" : "0",
      is_rt_marker: isRtMarker[i] ? "1" : "0",
      is_rw_marker: isRwMarker[i] ? "1" : "0",
      is_village_prefix: isVillagePrefix[i] ? "1" : "0",
      is_district_prefix: isDistrictPrefix[i] ? "1" : "0",
      is_city_prefix: isCityPrefix[i] ? "1" : "0",
      is_province_prefix: isProvincePrefix[i] ? "1" : "0",
      pos_bucket: posBucket,
      prev_lower: prevLower[i],
      prev2_lower: prev2Lower[i],
      next_lower: nextLower[i],
      next2_lower: next2Lower[i],
      prev_shape: prevShape[i],
      next_shape: nextShape[i],
      prev_is_comma: prevIsComma[i] ? "1" : "0",
      next_is_comma: nextIsComma[i] ? "1" : "0",
      prev_is_street_prefix: prevIsStreetPrefix[i] ? "1" : "0",
      prev_is_number_prefix: prevIsNumberPrefix[i] ? "1" : "0",
      prev_is_village_prefix: prevIsVillagePrefix[i] ? "1" : "0",
      prev_is_district_prefix: prevIsDistrictPrefix[i] ? "1" : "0",
      prev_is_city_prefix: prevIsCityPrefix[i] ? "1" : "0",
      prev_is_rt_marker: prevIsRtMarker[i] ? "1" : "0",
      prev_is_rw_marker: prevIsRwMarker[i] ? "1" : "0",
      in_village: inVillage[i] ? "1" : "0",
      in_district: inDistrict[i] ? "1" : "0",
      in_city: inCity[i] ? "1" : "0",
      in_province: inProvince[i] ? "1" : "0",
      in_city_alias: Object.prototype.hasOwnProperty.call(CANONICAL_CITY_ALIASES, cleanLower[i]) ? "1" : "0",
      prev_in_city: prevInCity[i] ? "1" : "0",
      next_in_city: nextInCity[i] ? "1" : "0"
    };

    rows[i] = featureColumns.map((col) => `${col}=${featureMap[col]}`);
  }
  return rows;
}

function logSumExp(arr) {
  let maxVal = -Infinity;
  for (let i = 0; i < arr.length; i += 1) {
    if (arr[i] > maxVal) {
      maxVal = arr[i];
    }
  }
  if (!Number.isFinite(maxVal)) {
    return -Infinity;
  }
  let sum = 0.0;
  for (let i = 0; i < arr.length; i += 1) {
    sum += Math.exp(arr[i] - maxVal);
  }
  return maxVal + Math.log(sum);
}

export function decodeCrfSequence(attrRows, modelWeights) {
  const labels = modelWeights.labels;
  const transitions = modelWeights.transitions;
  const stateFeatures = modelWeights.state_features;
  const n = attrRows.length;
  const k = labels.length;

  if (n === 0) {
    return { labels: [], marginals: [], confidence: 0.0 };
  }

  const stateScores = Array.from({ length: n }, () => new Float64Array(k));
  for (let t = 0; t < n; t += 1) {
    const row = attrRows[t];
    const scores = stateScores[t];
    for (let j = 0; j < row.length; j += 1) {
      const entries = stateFeatures[row[j]];
      if (!entries) {
        continue;
      }
      for (let e = 0; e < entries.length; e += 1) {
        scores[entries[e][0]] += entries[e][1];
      }
    }
  }

  const dp = Array.from({ length: n }, () => new Float64Array(k));
  const back = Array.from({ length: n }, () => new Int32Array(k));

  for (let y = 0; y < k; y += 1) {
    dp[0][y] = stateScores[0][y];
  }

  for (let t = 1; t < n; t += 1) {
    for (let y = 0; y < k; y += 1) {
      let bestScore = -Infinity;
      let bestPrev = 0;
      for (let py = 0; py < k; py += 1) {
        const cand = dp[t - 1][py] + transitions[py][y];
        if (cand > bestScore) {
          bestScore = cand;
          bestPrev = py;
        }
      }
      dp[t][y] = bestScore + stateScores[t][y];
      back[t][y] = bestPrev;
    }
  }

  const bestPath = new Int32Array(n);
  let lastBest = 0;
  let lastBestScore = -Infinity;
  for (let y = 0; y < k; y += 1) {
    if (dp[n - 1][y] > lastBestScore) {
      lastBestScore = dp[n - 1][y];
      lastBest = y;
    }
  }
  bestPath[n - 1] = lastBest;
  for (let t = n - 1; t >= 1; t -= 1) {
    bestPath[t - 1] = back[t][bestPath[t]];
  }

  const alpha = Array.from({ length: n }, () => new Float64Array(k));
  const beta = Array.from({ length: n }, () => new Float64Array(k));
  for (let y = 0; y < k; y += 1) {
    alpha[0][y] = stateScores[0][y];
  }
  const buf = new Float64Array(k);
  for (let t = 1; t < n; t += 1) {
    for (let y = 0; y < k; y += 1) {
      for (let py = 0; py < k; py += 1) {
        buf[py] = alpha[t - 1][py] + transitions[py][y];
      }
      alpha[t][y] = logSumExp(buf) + stateScores[t][y];
    }
  }
  for (let t = n - 2; t >= 0; t -= 1) {
    for (let py = 0; py < k; py += 1) {
      for (let y = 0; y < k; y += 1) {
        buf[y] = transitions[py][y] + stateScores[t + 1][y] + beta[t + 1][y];
      }
      beta[t][py] = logSumExp(buf);
    }
  }

  const logZ = logSumExp(alpha[n - 1]);
  const outLabels = new Array(n);
  const marginals = new Array(n);
  let sumMarg = 0.0;
  for (let t = 0; t < n; t += 1) {
    const y = bestPath[t];
    outLabels[t] = labels[y];
    const p = Math.exp(alpha[t][y] + beta[t][y] - logZ);
    marginals[t] = Math.min(1.0, Math.max(0.0, p));
    sumMarg += marginals[t];
  }

  return {
    labels: outLabels,
    marginals,
    confidence: sumMarg / n
  };
}

function titleCaseWords(text) {
  if (!text) {
    return "";
  }
  return text
    .split(" ")
    .map((w) => {
      const lw = w.toLowerCase();
      if (lw === "jl" || lw === "jl." || lw === "jln" || lw === "jln." || lw === "jalan") {
        return "Jl.";
      }
      if (lw === "gg" || lw === "gg." || lw === "gang") {
        return "Gg.";
      }
      if (lw === "dki" || lw === "diy") {
        return lw.toUpperCase();
      }
      return w.charAt(0).toUpperCase() + w.slice(1).toLowerCase();
    })
    .join(" ");
}

export function assembleTaggedAddress(tokens, labels) {
  const buckets = {
    STREET: [],
    NUMBER: [],
    RT: [],
    RW: [],
    VILLAGE: [],
    DISTRICT: [],
    CITY: [],
    PROVINCE: [],
    POSTAL_CODE: []
  };

  for (let i = 0; i < tokens.length; i += 1) {
    const rawLbl = String(labels[i] || "O")
      .toUpperCase()
      .replace(/^[BI]-/, "");
    if (Object.prototype.hasOwnProperty.call(buckets, rawLbl)) {
      buckets[rawLbl].push(tokens[i]);
    }
  }

  const collapseClean = (vec) => {
    if (vec.length === 0) {
      return "";
    }
    return vec.join(" ").replace(/\s+([,.])/g, "$1").trim();
  };

  const padRtRw = (vec) => {
    if (vec.length === 0) {
      return "";
    }
    const digits = vec.join("").replace(/[^0-9]/g, "");
    if (!digits) {
      return collapseClean(vec);
    }
    const num = Number.parseInt(digits, 10);
    if (!Number.isFinite(num)) {
      return digits;
    }
    return String(num).padStart(3, "0");
  };

  const cleanNumber = (vec) => {
    const raw = collapseClean(vec);
    if (!raw) {
      return "";
    }
    return raw.replace(/^(no\.?|nomor|nmr\.?)\s*/i, "").trim();
  };

  const normalizeCity = (vec) => {
    const rawCity = collapseClean(vec);
    if (!rawCity) {
      return "";
    }
    const stripped = rawCity.replace(/^(kabupaten|kab\.?|kota)(\s+(adm\.?|administrasi))?\s+/i, "");
    const key = stripped.replace(/\.$/, "").toLowerCase();
    if (Object.prototype.hasOwnProperty.call(CANONICAL_CITY_ALIASES, key)) {
      return CANONICAL_CITY_ALIASES[key];
    }
    return titleCaseWords(stripped);
  };

  return {
    street: titleCaseWords(collapseClean(buckets.STREET)),
    number: cleanNumber(buckets.NUMBER),
    rt: padRtRw(buckets.RT),
    rw: padRtRw(buckets.RW),
    village: titleCaseWords(collapseClean(buckets.VILLAGE)),
    district: titleCaseWords(collapseClean(buckets.DISTRICT)),
    city: normalizeCity(buckets.CITY),
    province: titleCaseWords(collapseClean(buckets.PROVINCE)),
    postal_code: collapseClean(buckets.POSTAL_CODE)
  };
}

export function tagWithGazetteer(tokens, gazetteer) {
  const n = tokens.length;
  if (n === 0) {
    return { parsed: assembleTaggedAddress([], []), confidence: 0.0, labels: [] };
  }

  const labels = new Array(n).fill("O");
  const lower = tokens.map((t) => t.toLowerCase());
  const cleanLower = lower.map((t) => t.replace(/\.$/, ""));

  const inProvince = matchNgramGazetteer(cleanLower, gazetteer.provinces);
  const inCityRaw = matchNgramGazetteer(cleanLower, gazetteer.cities);
  const inCity = inCityRaw.map(
    (hit, idx) => hit || Object.prototype.hasOwnProperty.call(CANONICAL_CITY_ALIASES, cleanLower[idx])
  );
  const inDistrict = matchNgramGazetteer(cleanLower, gazetteer.districts);
  const inVillage = matchNgramGazetteer(cleanLower, gazetteer.villages);

  let i = 0;
  while (i < n) {
    const tk = cleanLower[i];
    const rawTk = lower[i];

    if (["jl", "jln", "jalan", "gg", "gang", "komp", "komplek", "perum"].includes(tk)) {
      labels[i] = "B-STREET";
      let j = i + 1;
      while (j < n) {
        const nxt = cleanLower[j];
        if (STOP_MARKERS.has(nxt) || /^rt\.?[0-9]+$/.test(lower[j]) || /^rw\.?[0-9]+$/.test(lower[j])) {
          break;
        }
        const isAdminHit = inCity[j] || inProvince[j] || inDistrict[j] || inVillage[j];
        if (/^[0-9]{5}$/.test(tokens[j]) || isAdminHit) {
          break;
        }
        labels[j] = "I-STREET";
        j += 1;
      }
      i = j;
      continue;
    }

    if (NUMBER_PREFIXES.has(tk) && i + 1 < n) {
      labels[i + 1] = "B-NUMBER";
      i += 2;
      continue;
    }

    if (/^no\.?[0-9]+[a-z]?$/.test(rawTk)) {
      labels[i] = "B-NUMBER";
      i += 1;
      continue;
    }

    if (/^rt\.?[0-9]+$/.test(rawTk)) {
      labels[i] = "B-RT";
      i += 1;
      continue;
    }

    if (tk === "rt" && i + 1 < n) {
      labels[i + 1] = "B-RT";
      i += 2;
      continue;
    }

    if (/^rw\.?[0-9]+$/.test(rawTk)) {
      labels[i] = "B-RW";
      i += 1;
      continue;
    }

    if (tk === "rw" && i + 1 < n) {
      labels[i + 1] = "B-RW";
      i += 2;
      continue;
    }

    if (VILLAGE_PREFIXES.has(tk) && i + 1 < n) {
      labels[i + 1] = "B-VILLAGE";
      i += 2;
      continue;
    }

    if (DISTRICT_PREFIXES.has(tk) && i + 1 < n) {
      labels[i + 1] = "B-DISTRICT";
      i += 2;
      continue;
    }

    if (CITY_PREFIXES.has(tk) && i + 1 < n) {
      labels[i + 1] = "B-CITY";
      i += 2;
      continue;
    }

    if ((tk === "prov" || tk === "provinsi") && i + 1 < n) {
      labels[i + 1] = "B-PROVINCE";
      i += 2;
      continue;
    }

    if (/^[0-9]{5}$/.test(tokens[i])) {
      labels[i] = "B-POSTAL_CODE";
      i += 1;
      continue;
    }

    if (inProvince[i]) {
      labels[i] = "B-PROVINCE";
    } else if (inCity[i]) {
      labels[i] = "B-CITY";
    } else if (inDistrict[i]) {
      labels[i] = "B-DISTRICT";
    } else if (inVillage[i]) {
      labels[i] = "B-VILLAGE";
    }

    i += 1;
  }

  let matched = 0;
  for (let k = 0; k < n; k += 1) {
    if (labels[k] !== "O") {
      matched += 1;
    }
  }

  return {
    parsed: assembleTaggedAddress(tokens, labels),
    confidence: matched / Math.max(1, n),
    labels
  };
}
