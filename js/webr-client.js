import { WebR, ChannelType } from 'https://webr.r-wasm.org/v0.4.2/webr.mjs';

const R_SCRIPT_URL = new URL('../r/sensitivity.R', import.meta.url);
const R_SCRIPT_PATH = '/home/web_user/evalue.R';

let runtimePromise = null;

async function boot() {
  // PostMessage 通道不需要 COOP/COEP 响应头，任意静态服务器都能跑
  const webR = new WebR({ channelType: ChannelType.PostMessage });
  await webR.init();

  const response = await fetch(R_SCRIPT_URL);
  if (!response.ok) {
    throw new Error(`无法读取 r/sensitivity.R（HTTP ${response.status}）`);
  }
  // FS.writeFile 只接受字节数组，传字符串会被写成一串 0x00
  await webR.FS.writeFile(R_SCRIPT_PATH, new Uint8Array(await response.arrayBuffer()));
  await webR.evalRVoid(`source('${R_SCRIPT_PATH}', encoding = 'UTF-8')`);

  return webR;
}

export function initWebR() {
  if (!runtimePromise) {
    runtimePromise = boot().catch((error) => {
      runtimePromise = null;
      throw error;
    });
  }
  return runtimePromise;
}

export async function evalueFromEffect(effectType, est, ciLow, ciUp, rare) {
  const webR = await initWebR();
  if (!['HR', 'RR', 'OR'].includes(effectType)) {
    throw new Error('效应指标必须是 HR、RR 或 OR');
  }
  const args = [est, ciLow, ciUp].map(toRNumber).join(', ');
  const rareArg = rare ? 'TRUE' : 'FALSE';
  // 从 R 的 list 里按名取出两个字段，直接拿到数值向量，避免 toJs 的嵌套结构
  const values = await webR.evalRRaw(
    `with(evalue_from_effect('${effectType}', ${args}, ${rareArg}), c(evalue_point, evalue_ci))`,
    'number[]',
  );

  const [evaluePoint, evalueCi] = values;
  if (values.length !== 2 || !Number.isFinite(evaluePoint) || !Number.isFinite(evalueCi)) {
    throw new Error('R 返回的结果不是两个有效数值');
  }
  return { evaluePoint, evalueCi };
}

function toRNumber(value) {
  const number = Number(value);
  if (!Number.isFinite(number)) {
    throw new Error('输入必须是有效数字');
  }
  return String(number);
}

// 分布名只允许白名单，避免把用户输入直接拼进 R 表达式
const DISTRIBUTION_NAMES = ['uniform', 'normal', 'lognormal', 'beta', 'triangular'];

function toRString(dist) {
  const name = String(dist ?? 'uniform').toLowerCase();
  if (!DISTRIBUTION_NAMES.includes(name)) {
    throw new Error('未知的分布类型');
  }
  return `'${name}'`;
}

export async function selectionBiasOr(orr, s11, s10, s01, s00) {
  const webR = await initWebR();
  const args = [orr, s11, s10, s01, s00].map(toRNumber).join(', ');
  const orAdjusted = await webR.evalRNumber(`selection_bias_or(${args})`);

  if (!Number.isFinite(orAdjusted)) {
    throw new Error('R 返回的结果不是有效数值');
  }
  return orAdjusted;
}

export async function misclassExposure(a, b, c, d, se1, se0, sp1, sp0) {
  return evalMisclass('misclass_exposure', [a, b, c, d, se1, se0, sp1, sp0]);
}

export async function misclassOutcome(a, b, c, d, seZ1, seZ0, spZ1, spZ0) {
  return evalMisclass('misclass_outcome', [a, b, c, d, seZ1, seZ0, spZ1, spZ0]);
}

async function evalMisclass(functionName, values) {
  const webR = await initWebR();
  const args = values.map(toRNumber).join(', ');
  // 按名字取子集，顺序固定为 a/b/c/d/or，一次取回长度 5 的数值数组
  const cells = await webR.evalRRaw(
    `unlist(${functionName}(${args})[c("a", "b", "c", "d", "or")])`,
    'number[]',
  );

  if (cells.length !== 5) {
    throw new Error('R 返回的结果长度不是 5');
  }

  const [cellA, cellB, cellC, cellD, orAdjusted] = cells;
  if (![cellA, cellB, cellC, cellD].every(Number.isFinite)) {
    throw new Error('R 返回的校正计数不是有效数值');
  }
  return { a: cellA, b: cellB, c: cellC, d: cellD, or: orAdjusted };
}

export async function unmeasuredConfoundingRr(rrObs, pUZ0, pUZ1, rrUy) {
  const webR = await initWebR();
  const args = [rrObs, pUZ0, pUZ1, rrUy].map(toRNumber).join(', ');
  const rrAdjusted = await webR.evalRNumber(`unmeasured_confounding_rr(${args})`);

  if (!Number.isFinite(rrAdjusted)) {
    throw new Error('R 返回的结果不是有效数值');
  }
  return rrAdjusted;
}

export async function unmeasuredConfoundingRd(rdObs, rdUy, pUZ0, pUZ1) {
  const webR = await initWebR();
  const args = [rdObs, rdUy, pUZ0, pUZ1].map(toRNumber).join(', ');
  const rdAdjusted = await webR.evalRNumber(`unmeasured_confounding_rd(${args})`);

  if (!Number.isFinite(rdAdjusted)) {
    throw new Error('R 返回的结果不是有效数值');
  }
  return rdAdjusted;
}

export async function ruleOutOrEc(arr, rrCd, pC, pE) {
  const webR = await initWebR();
  const args = [arr, rrCd, pC, pE].map(toRNumber).join(', ');
  // 四个字段类型不统一（数值/布尔/字符串），统一转成字符一次取回，
  // 顺序固定为 pc1 / or_ec / feasible / message。
  // 用 paste 而非 as.character：R 侧的 NA 会被转成字符串 "NA"，
  // 否则字符向量里的 NA 会让 webR 的 string[] 转换报错。
  const parts = await webR.evalRRaw(
    `paste(unlist(rule_out_or_ec(${args})[c("pc1", "or_ec", "feasible", "message")]))`,
    'string[]',
  );

  if (parts.length !== 4) {
    throw new Error('R 返回的结果长度不是 4');
  }

  const [pc1, orEc, feasible, message] = parts;
  const pc1Value = Number(pc1);
  const orEcValue = Number(orEc);
  return {
    pc1: Number.isNaN(pc1Value) ? null : pc1Value,
    orEc: Number.isNaN(orEcValue) ? null : orEcValue,
    feasible: feasible === 'TRUE',
    message,
  };
}

export async function probsensConfRr(
  rrObs,
  p0Min,
  p0Max,
  p1Min,
  p1Max,
  rruyMin,
  rruyMax,
  reps,
  dist,
) {
  const webR = await initWebR();
  const args = [rrObs, p0Min, p0Max, p1Min, p1Max, rruyMin, rruyMax, reps]
    .map(toRNumber)
    .concat(toRString(dist))
    .join(', ');
  // 顺序固定为 中位数 / 2.5% 分位 / 97.5% 分位 / 有效模拟次数
  const values = await webR.evalRRaw(`probsens_conf_rr(${args})`, 'number[]');

  if (values.length !== 4) {
    throw new Error('R 返回的结果长度不是 4');
  }

  const [median, lower, upper, validReps] = values;
  if (!Number.isFinite(validReps)) {
    throw new Error('R 返回的有效模拟次数不是有效数值');
  }
  return {
    median: Number.isFinite(median) ? median : null,
    lower: Number.isFinite(lower) ? lower : null,
    upper: Number.isFinite(upper) ? upper : null,
    validReps: Math.round(validReps),
  };
}

export async function probsensSelectionOr(
  orr,
  s11Min,
  s11Max,
  s10Min,
  s10Max,
  s01Min,
  s01Max,
  s00Min,
  s00Max,
  reps,
  dist,
) {
  return evalProbsens('probsens_selection_or', [
    orr, s11Min, s11Max, s10Min, s10Max, s01Min, s01Max, s00Min, s00Max, reps,
  ], dist);
}

export async function probsensMisclassExposure(
  a,
  b,
  c,
  d,
  se1Min,
  se1Max,
  se0Min,
  se0Max,
  sp1Min,
  sp1Max,
  sp0Min,
  sp0Max,
  reps,
  dist,
) {
  return evalProbsens('probsens_misclass_exposure', [
    a, b, c, d,
    se1Min, se1Max, se0Min, se0Max,
    sp1Min, sp1Max, sp0Min, sp0Max,
    reps,
  ], dist);
}

export async function probsensMisclassOutcome(
  a,
  b,
  c,
  d,
  seZ1Min,
  seZ1Max,
  seZ0Min,
  seZ0Max,
  spZ1Min,
  spZ1Max,
  spZ0Min,
  spZ0Max,
  reps,
  dist,
) {
  return evalProbsens('probsens_misclass_outcome', [
    a, b, c, d,
    seZ1Min, seZ1Max, seZ0Min, seZ0Max,
    spZ1Min, spZ1Max, spZ0Min, spZ0Max,
    reps,
  ], dist);
}

// 概率偏倚分析共用：R 返回长度 4 的数值向量，
// 顺序固定为 中位数 / 2.5% 分位 / 97.5% 分位 / 有效模拟次数
async function evalProbsens(functionName, values, dist) {
  const webR = await initWebR();
  const args = values
    .map(toRNumber)
    .concat(toRString(dist))
    .join(', ');
  const stats = await webR.evalRRaw(`${functionName}(${args})`, 'number[]');

  if (stats.length !== 4) {
    throw new Error('R 返回的结果长度不是 4');
  }

  const [median, lower, upper, validReps] = stats;
  if (!Number.isFinite(validReps)) {
    throw new Error('R 返回的有效模拟次数不是有效数值');
  }
  return {
    median: Number.isFinite(median) ? median : null,
    lower: Number.isFinite(lower) ? lower : null,
    upper: Number.isFinite(upper) ? upper : null,
    validReps: Math.round(validReps),
  };
}

export async function unmeasuredConfoundingRrMulti(rrObs, pRef0, pRef1, pU0, pU1, rrUu) {
  const webR = await initWebR();
  const args = [
    toRNumber(rrObs),
    toRNumber(pRef0),
    toRNumber(pRef1),
    toRVector(pU0),
    toRVector(pU1),
    toRVector(rrUu),
  ].join(', ');
  const rrAdjusted = await webR.evalRNumber(`unmeasured_confounding_rr_multi(${args})`);

  if (!Number.isFinite(rrAdjusted)) {
    throw new Error('R 返回的结果不是有效数值');
  }
  return rrAdjusted;
}

function toRVector(values) {
  if (!Array.isArray(values) || values.length === 0) {
    throw new Error('向量参数不能为空');
  }
  return `c(${values.map(toRNumber).join(', ')})`;
}
