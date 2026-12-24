import {
  initWebR,
  evalueFromEffect,
  selectionBiasOr,
  misclassExposure,
  misclassOutcome,
  unmeasuredConfoundingRr,
  unmeasuredConfoundingRd,
  ruleOutOrEc,
  probsensConfRr,
  probsensSelectionOr,
  probsensMisclassExposure,
  probsensMisclassOutcome,
  unmeasuredConfoundingRrMulti,
} from './webr-client.js';

const form = document.getElementById('evalue-form');
const submitButton = document.getElementById('submit-btn');
const statusElement = document.getElementById('status');
const resultElement = document.getElementById('result');
const pointElement = document.getElementById('evalue-point');
const ciElement = document.getElementById('evalue-ci');
const effectTypeElement = document.getElementById('evalue-effect-type');
const rareElement = document.getElementById('evalue-rare');
const rareFieldElement = document.getElementById('evalue-rare-field');
const rareStaticElement = document.getElementById('evalue-rare-static');
const estLabelElement = document.getElementById('evalue-est-label');

// 效应指标决定点估计的标签与「结局发生率」的选项文案
const EFFECT_LABELS = {
  HR: '风险比（hazard ratio, HR）',
  RR: '危险度比（risk ratio, RR）',
  OR: '比值比（odds ratio, OR）',
};
// 只有 OR 需要用户选择结局发生率，HR 与 RR 一律按罕见结局处理
const RARE_LABELS = {
  OR: ['罕见（<15%）', '常见（15%–85%）'],
};

const biasForm = document.getElementById('bias-form');
const biasSubmitButton = document.getElementById('bias-submit');
const biasStatusElement = document.getElementById('bias-status');
const biasResultElement = document.getElementById('bias-result');
const biasOrAdjustedElement = document.getElementById('bias-or-adjusted');

const expmisForm = document.getElementById('expmis-form');
const expmisSubmitButton = document.getElementById('expmis-submit');
const expmisStatusElement = document.getElementById('expmis-status');
const expmisResultElement = document.getElementById('expmis-result');
const expmisOrElement = document.getElementById('expmis-or');
const expmisCells = {
  a: document.getElementById('expmis-out-a'),
  b: document.getElementById('expmis-out-b'),
  c: document.getElementById('expmis-out-c'),
  d: document.getElementById('expmis-out-d'),
};

const outmisForm = document.getElementById('outmis-form');
const outmisSubmitButton = document.getElementById('outmis-submit');
const outmisStatusElement = document.getElementById('outmis-status');
const outmisResultElement = document.getElementById('outmis-result');
const outmisOrElement = document.getElementById('outmis-or');
const outmisCells = {
  a: document.getElementById('outmis-out-a'),
  b: document.getElementById('outmis-out-b'),
  c: document.getElementById('outmis-out-c'),
  d: document.getElementById('outmis-out-d'),
};

const ucrrForm = document.getElementById('ucrr-form');
const ucrrSubmitButton = document.getElementById('ucrr-submit');
const ucrrStatusElement = document.getElementById('ucrr-status');
const ucrrResultElement = document.getElementById('ucrr-result');
const ucrrAdjustedElement = document.getElementById('ucrr-adjusted');

const ucrdForm = document.getElementById('ucrd-form');
const ucrdSubmitButton = document.getElementById('ucrd-submit');
const ucrdStatusElement = document.getElementById('ucrd-status');
const ucrdResultElement = document.getElementById('ucrd-result');
const ucrdAdjustedElement = document.getElementById('ucrd-adjusted');

const ruleoutForm = document.getElementById('ruleout-form');
const ruleoutSubmitButton = document.getElementById('ruleout-submit');
const ruleoutStatusElement = document.getElementById('ruleout-status');
const ruleoutResultElement = document.getElementById('ruleout-result');
const ruleoutFeasibleElement = document.getElementById('ruleout-feasible');
const ruleoutPc1Element = document.getElementById('ruleout-pc1');
const ruleoutOrecElement = document.getElementById('ruleout-orec');
const ruleoutMessageElement = document.getElementById('ruleout-message');

const probsensForm = document.getElementById('probsens-form');
const probsensSubmitButton = document.getElementById('probsens-submit');
const probsensStatusElement = document.getElementById('probsens-status');
const probsensResultElement = document.getElementById('probsens-result');
const probsensMedianElement = document.getElementById('probsens-median');
const probsensLowerElement = document.getElementById('probsens-lower');
const probsensUpperElement = document.getElementById('probsens-upper');
const probsensValidElement = document.getElementById('probsens-valid');

const pselForm = document.getElementById('psel-form');
const pselSubmitButton = document.getElementById('psel-submit');
const pselStatusElement = document.getElementById('psel-status');
const pselResultElement = document.getElementById('psel-result');
const pselMedianElement = document.getElementById('psel-median');
const pselLowerElement = document.getElementById('psel-lower');
const pselUpperElement = document.getElementById('psel-upper');
const pselValidElement = document.getElementById('psel-valid');

const pexpForm = document.getElementById('pexp-form');
const pexpSubmitButton = document.getElementById('pexp-submit');
const pexpStatusElement = document.getElementById('pexp-status');
const pexpResultElement = document.getElementById('pexp-result');
const pexpMedianElement = document.getElementById('pexp-median');
const pexpLowerElement = document.getElementById('pexp-lower');
const pexpUpperElement = document.getElementById('pexp-upper');
const pexpValidElement = document.getElementById('pexp-valid');

const poutForm = document.getElementById('pout-form');
const poutSubmitButton = document.getElementById('pout-submit');
const poutStatusElement = document.getElementById('pout-status');
const poutResultElement = document.getElementById('pout-result');
const poutMedianElement = document.getElementById('pout-median');
const poutLowerElement = document.getElementById('pout-lower');
const poutUpperElement = document.getElementById('pout-upper');
const poutValidElement = document.getElementById('pout-valid');

const mucForm = document.getElementById('muc-form');
const mucSubmitButton = document.getElementById('muc-submit');
const mucStatusElement = document.getElementById('muc-status');
const mucResultElement = document.getElementById('muc-result');
const mucAdjustedElement = document.getElementById('muc-adjusted');

let ready = false;

// 每张卡片的状态区与结果区一一对应：状态变为错误时清空旧结果，避免误读
const RESULT_BY_STATUS = new Map([
  [statusElement, resultElement],
  [biasStatusElement, biasResultElement],
  [expmisStatusElement, expmisResultElement],
  [outmisStatusElement, outmisResultElement],
  [ucrrStatusElement, ucrrResultElement],
  [ucrdStatusElement, ucrdResultElement],
  [ruleoutStatusElement, ruleoutResultElement],
  [probsensStatusElement, probsensResultElement],
  [pselStatusElement, pselResultElement],
  [pexpStatusElement, pexpResultElement],
  [poutStatusElement, poutResultElement],
  [mucStatusElement, mucResultElement],
]);

function setStatus(element, text, kind = 'info') {
  element.textContent = text;
  element.dataset.kind = kind;
  if (kind === 'error') {
    const resultElement = RESULT_BY_STATUS.get(element);
    if (resultElement) {
      resultElement.hidden = true;
    }
  }
}

initWebR()
  .then(() => {
    ready = true;
    submitButton.disabled = false;
    biasSubmitButton.disabled = false;
    expmisSubmitButton.disabled = false;
    outmisSubmitButton.disabled = false;
    ucrrSubmitButton.disabled = false;
    ucrdSubmitButton.disabled = false;
    ruleoutSubmitButton.disabled = false;
    probsensSubmitButton.disabled = false;
    pselSubmitButton.disabled = false;
    pexpSubmitButton.disabled = false;
    poutSubmitButton.disabled = false;
    mucSubmitButton.disabled = false;
    setStatus(statusElement, 'R 环境已就绪', 'ok');
  })
  .catch((error) => {
    const message = `R 环境加载失败：${error.message}`;
    setStatus(statusElement, message, 'error');
    setStatus(biasStatusElement, message, 'error');
    setStatus(expmisStatusElement, message, 'error');
    setStatus(outmisStatusElement, message, 'error');
    setStatus(ucrrStatusElement, message, 'error');
    setStatus(ucrdStatusElement, message, 'error');
    setStatus(ruleoutStatusElement, message, 'error');
    setStatus(probsensStatusElement, message, 'error');
    setStatus(pselStatusElement, message, 'error');
    setStatus(pexpStatusElement, message, 'error');
    setStatus(poutStatusElement, message, 'error');
    setStatus(mucStatusElement, message, 'error');
  });

// 切换效应指标时同步点估计标签与「结局发生率」字段
// RR 不需要该字段；HR 只有罕见结局一种情形，固定为直接代入；OR 才区分罕见/常见
function syncEffectFields() {
  const effectType = effectTypeElement.value;
  estLabelElement.textContent = EFFECT_LABELS[effectType] ?? EFFECT_LABELS.HR;

  rareFieldElement.hidden = effectType === 'RR';
  rareElement.hidden = effectType === 'HR';
  rareStaticElement.hidden = effectType !== 'HR';

  if (effectType === 'OR') {
    const [rareText, commonText] = RARE_LABELS.OR;
    rareElement.options[0].textContent = rareText;
    rareElement.options[1].textContent = commonText;
  } else {
    rareElement.value = 'rare';
  }
}

syncEffectFields();
effectTypeElement.addEventListener('change', syncEffectFields);

form.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const effectType = effectTypeElement.value;
  const rare = effectType === 'OR' ? rareElement.value === 'rare' : true;
  const data = new FormData(form);
  const raw = ['est', 'ci_lower', 'ci_upper'].map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(statusElement, '请填写完整的三个数字', 'error');
    return;
  }

  const [est, ciLower, ciUpper] = raw.map(Number);
  if (![est, ciLower, ciUpper].every(Number.isFinite)) {
    setStatus(statusElement, '三个输入都必须是有效数字', 'error');
    return;
  }
  if (!(est > 0 && ciLower > 0 && ciUpper > 0)) {
    setStatus(statusElement, '三个输入都必须是正数', 'error');
    return;
  }
  if (ciLower >= ciUpper) {
    setStatus(statusElement, 'CI 下限必须小于 CI 上限', 'error');
    return;
  }
  if (est < ciLower || est > ciUpper) {
    setStatus(statusElement, '效应点估计应落在 CI 区间内', 'error');
    return;
  }

  submitButton.disabled = true;
  setStatus(statusElement, '计算中…', 'info');

  try {
    const { evaluePoint, evalueCi } = await evalueFromEffect(
      effectType,
      est,
      ciLower,
      ciUpper,
      rare,
    );
    pointElement.textContent = format(evaluePoint);
    ciElement.textContent = format(evalueCi);
    resultElement.hidden = false;
    setStatus(statusElement, '计算完成', 'ok');
  } catch (error) {
    resultElement.hidden = true;
    setStatus(statusElement, `计算失败：${error.message}`, 'error');
  } finally {
    submitButton.disabled = false;
  }
});

biasForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(biasForm);
  const raw = ['orr', 's11', 's10', 's01', 's00'].map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(biasStatusElement, '请填写完整的五个数字', 'error');
    return;
  }

  const [orr, s11, s10, s01, s00] = raw.map(Number);
  if (![orr, s11, s10, s01, s00].every(Number.isFinite)) {
    setStatus(biasStatusElement, '五个输入都必须是有效数字', 'error');
    return;
  }
  if (!(orr > 0)) {
    setStatus(biasStatusElement, 'OR 必须是正数', 'error');
    return;
  }
  if (![s11, s10, s01, s00].every((probability) => probability >= 0 && probability <= 1)) {
    setStatus(biasStatusElement, '四个选择概率都必须落在 0 到 1 之间', 'error');
    return;
  }
  if (!(s11 > 0 && s00 > 0)) {
    setStatus(biasStatusElement, 'S11 与 S00 必须大于 0，否则公式分母为 0', 'error');
    return;
  }

  biasSubmitButton.disabled = true;
  setStatus(biasStatusElement, '计算中…', 'info');

  try {
    const orAdjusted = await selectionBiasOr(orr, s11, s10, s01, s00);
    biasOrAdjustedElement.textContent = format(orAdjusted);
    biasResultElement.hidden = false;
    setStatus(biasStatusElement, '计算完成', 'ok');
  } catch (error) {
    biasResultElement.hidden = true;
    setStatus(biasStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    biasSubmitButton.disabled = false;
  }
});

expmisForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(expmisForm);
  const raw = ['a', 'b', 'c', 'd', 'se1', 'sp1', 'se0', 'sp0'].map((name) =>
    String(data.get(name) ?? '').trim(),
  );

  if (raw.some((text) => text === '')) {
    setStatus(expmisStatusElement, '请填写完整的八个数字', 'error');
    return;
  }

  const [a, b, c, d, se1, sp1, se0, sp0] = raw.map(Number);
  if (![a, b, c, d, se1, sp1, se0, sp0].every(Number.isFinite)) {
    setStatus(expmisStatusElement, '八个输入都必须是有效数字', 'error');
    return;
  }
  if ([a, b, c, d].some((count) => count < 0)) {
    setStatus(expmisStatusElement, '四个计数不能为负', 'error');
    return;
  }
  if ([se1, sp1, se0, sp0].some((value) => value <= 0 || value >= 1)) {
    setStatus(expmisStatusElement, '灵敏度与特异度必须落在 0 与 1 之间（不含端点）', 'error');
    return;
  }
  if (se1 + sp1 <= 1 || se0 + sp0 <= 1) {
    setStatus(expmisStatusElement, '每一层的灵敏度 + 特异度必须大于 1', 'error');
    return;
  }

  expmisSubmitButton.disabled = true;
  setStatus(expmisStatusElement, '计算中…', 'info');

  try {
    const result = await misclassExposure(a, b, c, d, se1, se0, sp1, sp0);
    const orReady = Number.isFinite(result.or);
    fillCountTable(expmisCells, result);
    expmisOrElement.textContent = orReady ? format(result.or) : '—';
    expmisResultElement.hidden = false;
    setStatus(
      expmisStatusElement,
      orReady ? '计算完成' : '校正后 B 或 C 为 0，OR 无法计算',
      // warn：保留已算出的校正计数，OR 位置显示 —，不算旧结果
      orReady ? 'ok' : 'warn',
    );
  } catch (error) {
    expmisResultElement.hidden = true;
    setStatus(expmisStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    expmisSubmitButton.disabled = false;
  }
});

outmisForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(outmisForm);
  const raw = ['a', 'b', 'c', 'd', 'se_z1', 'sp_z1', 'se_z0', 'sp_z0'].map((name) =>
    String(data.get(name) ?? '').trim(),
  );

  if (raw.some((text) => text === '')) {
    setStatus(outmisStatusElement, '请填写完整的八个数字', 'error');
    return;
  }

  const [a, b, c, d, seZ1, spZ1, seZ0, spZ0] = raw.map(Number);
  if (![a, b, c, d, seZ1, spZ1, seZ0, spZ0].every(Number.isFinite)) {
    setStatus(outmisStatusElement, '八个输入都必须是有效数字', 'error');
    return;
  }
  if ([a, b, c, d].some((count) => count < 0)) {
    setStatus(outmisStatusElement, '四个计数不能为负', 'error');
    return;
  }
  if ([seZ1, spZ1, seZ0, spZ0].some((value) => value <= 0 || value >= 1)) {
    setStatus(outmisStatusElement, '灵敏度与特异度必须落在 0 与 1 之间（不含端点）', 'error');
    return;
  }
  if (seZ1 + spZ1 <= 1 || seZ0 + spZ0 <= 1) {
    setStatus(outmisStatusElement, '每一层的灵敏度 + 特异度必须大于 1', 'error');
    return;
  }

  outmisSubmitButton.disabled = true;
  setStatus(outmisStatusElement, '计算中…', 'info');

  try {
    const result = await misclassOutcome(a, b, c, d, seZ1, seZ0, spZ1, spZ0);
    const orReady = Number.isFinite(result.or);
    fillCountTable(outmisCells, result);
    outmisOrElement.textContent = orReady ? format(result.or) : '—';
    outmisResultElement.hidden = false;
    setStatus(
      outmisStatusElement,
      orReady ? '计算完成' : '校正后 B 或 C 为 0，OR 无法计算',
      // warn：保留已算出的校正计数，OR 位置显示 —，不算旧结果
      orReady ? 'ok' : 'warn',
    );
  } catch (error) {
    outmisResultElement.hidden = true;
    setStatus(outmisStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    outmisSubmitButton.disabled = false;
  }
});

ucrrForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(ucrrForm);
  const raw = ['rr_obs', 'p_u_z0', 'p_u_z1', 'rr_uy'].map((name) =>
    String(data.get(name) ?? '').trim(),
  );

  if (raw.some((text) => text === '')) {
    setStatus(ucrrStatusElement, '请填写完整的四个数字', 'error');
    return;
  }

  const [rrObs, pUZ0, pUZ1, rrUy] = raw.map(Number);
  if (![rrObs, pUZ0, pUZ1, rrUy].every(Number.isFinite)) {
    setStatus(ucrrStatusElement, '四个输入都必须是有效数字', 'error');
    return;
  }
  if (!(rrObs > 0) || !(rrUy > 0)) {
    setStatus(ucrrStatusElement, 'RR_obs 与 RR_UY|Z 必须是正数', 'error');
    return;
  }
  if (![pUZ0, pUZ1].every((probability) => probability >= 0 && probability <= 1)) {
    setStatus(ucrrStatusElement, '两个概率必须落在 0 到 1 之间', 'error');
    return;
  }

  ucrrSubmitButton.disabled = true;
  setStatus(ucrrStatusElement, '计算中…', 'info');

  try {
    const rrAdjusted = await unmeasuredConfoundingRr(rrObs, pUZ0, pUZ1, rrUy);
    ucrrAdjustedElement.textContent = format(rrAdjusted);
    ucrrResultElement.hidden = false;
    setStatus(ucrrStatusElement, '计算完成', 'ok');
  } catch (error) {
    ucrrResultElement.hidden = true;
    setStatus(ucrrStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    ucrrSubmitButton.disabled = false;
  }
});

ucrdForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(ucrdForm);
  const raw = ['rd_obs', 'rd_uy', 'p_u_z0', 'p_u_z1'].map((name) =>
    String(data.get(name) ?? '').trim(),
  );

  if (raw.some((text) => text === '')) {
    setStatus(ucrdStatusElement, '请填写完整的四个数字', 'error');
    return;
  }

  const [rdObs, rdUy, pUZ0, pUZ1] = raw.map(Number);
  if (![rdObs, rdUy, pUZ0, pUZ1].every(Number.isFinite)) {
    setStatus(ucrdStatusElement, '四个输入都必须是有效数字', 'error');
    return;
  }
  if (rdUy < -1 || rdUy > 1) {
    setStatus(ucrdStatusElement, '混杂与结局的危险度差必须落在 -1 到 1 之间', 'error');
    return;
  }
  if (![pUZ0, pUZ1].every((probability) => probability >= 0 && probability <= 1)) {
    setStatus(ucrdStatusElement, '两个概率必须落在 0 到 1 之间', 'error');
    return;
  }

  ucrdSubmitButton.disabled = true;
  setStatus(ucrdStatusElement, '计算中…', 'info');

  try {
    const rdAdjusted = await unmeasuredConfoundingRd(rdObs, rdUy, pUZ0, pUZ1);
    ucrdAdjustedElement.textContent = format(rdAdjusted);
    ucrdResultElement.hidden = false;
    setStatus(ucrdStatusElement, '计算完成', 'ok');
  } catch (error) {
    ucrdResultElement.hidden = true;
    setStatus(ucrdStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    ucrdSubmitButton.disabled = false;
  }
});

ruleoutForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(ruleoutForm);
  const raw = ['arr', 'rr_cd', 'p_c', 'p_e'].map((name) =>
    String(data.get(name) ?? '').trim(),
  );

  if (raw.some((text) => text === '')) {
    setStatus(ruleoutStatusElement, '请填写完整的四个数字', 'error');
    return;
  }

  const [arr, rrCd, pC, pE] = raw.map(Number);
  if (![arr, rrCd, pC, pE].every(Number.isFinite)) {
    setStatus(ruleoutStatusElement, '四个输入都必须是有效数字', 'error');
    return;
  }
  if (!(arr > 0) || !(rrCd > 0)) {
    setStatus(ruleoutStatusElement, 'ARR 与 RR_CD 必须是正数', 'error');
    return;
  }
  if (![pC, pE].every((probability) => probability > 0 && probability < 1)) {
    setStatus(ruleoutStatusElement, 'P_C 与 P_E 必须落在 0 与 1 之间（不含端点）', 'error');
    return;
  }

  ruleoutSubmitButton.disabled = true;
  setStatus(ruleoutStatusElement, '计算中…', 'info');

  try {
    const result = await ruleOutOrEc(arr, rrCd, pC, pE);
    ruleoutFeasibleElement.textContent = result.feasible ? '可行' : '不可行';
    ruleoutPc1Element.textContent = result.pc1 === null ? '—' : format(result.pc1);
    ruleoutOrecElement.textContent = result.orEc === null ? '—' : format(result.orEc);
    ruleoutMessageElement.textContent = result.message;
    ruleoutMessageElement.dataset.kind = result.feasible ? 'ok' : 'error';
    ruleoutResultElement.hidden = false;
    setStatus(ruleoutStatusElement, '计算完成', 'ok');
  } catch (error) {
    ruleoutResultElement.hidden = true;
    setStatus(ruleoutStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    ruleoutSubmitButton.disabled = false;
  }
});

probsensForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(probsensForm);
  const names = [
    'rr_obs', 'p0_min', 'p0_max', 'p1_min', 'p1_max', 'rruy_min', 'rruy_max', 'reps',
  ];
  const raw = names.map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(probsensStatusElement, '请填写完整的八个数字', 'error');
    return;
  }

  const [rrObs, p0Min, p0Max, p1Min, p1Max, rruyMin, rruyMax, reps] = raw.map(Number);
  if (![rrObs, p0Min, p0Max, p1Min, p1Max, rruyMin, rruyMax, reps].every(Number.isFinite)) {
    setStatus(probsensStatusElement, '八个输入都必须是有效数字', 'error');
    return;
  }
  if (!(rrObs > 0)) {
    setStatus(probsensStatusElement, 'RR_obs 必须是正数', 'error');
    return;
  }
  const dist = String(data.get('dist') ?? 'uniform');
  const rangeError = validateDistParams(dist, [
    { label: 'P(U=1|Z=0)', a: p0Min, b: p0Max, kind: 'unit' },
    { label: 'P(U=1|Z=1)', a: p1Min, b: p1Max, kind: 'unit' },
    { label: 'RR_UY|Z', a: rruyMin, b: rruyMax, kind: 'positive' },
  ]);
  if (rangeError) {
    setStatus(probsensStatusElement, rangeError, 'error');
    return;
  }
  if (!Number.isInteger(reps) || reps < 1 || reps > 10000) {
    setStatus(probsensStatusElement, '模拟次数必须是 1 到 10000 之间的整数', 'error');
    return;
  }

  probsensSubmitButton.disabled = true;
  setStatus(probsensStatusElement, '计算中…', 'info');

  try {
    const result = await probsensConfRr(
      rrObs, p0Min, p0Max, p1Min, p1Max, rruyMin, rruyMax, reps, dist,
    );
    probsensMedianElement.textContent = result.median === null ? '—' : format(result.median);
    probsensLowerElement.textContent = result.lower === null ? '—' : format(result.lower);
    probsensUpperElement.textContent = result.upper === null ? '—' : format(result.upper);
    probsensValidElement.textContent = String(result.validReps);
    probsensResultElement.hidden = false;
    if (result.validReps === 0) {
      setStatus(probsensStatusElement, '所有抽样均无效，无法给出分位数', 'error');
    } else {
      setStatus(probsensStatusElement, `计算完成（有效 ${result.validReps} 次）`, 'ok');
    }
  } catch (error) {
    probsensResultElement.hidden = true;
    setStatus(probsensStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    probsensSubmitButton.disabled = false;
  }
});

pselForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(pselForm);
  const names = [
    'orr',
    's11_min', 's11_max', 's10_min', 's10_max',
    's01_min', 's01_max', 's00_min', 's00_max',
    'reps',
  ];
  const raw = names.map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(pselStatusElement, '请填写完整的十个数字', 'error');
    return;
  }

  const [
    orr,
    s11Min, s11Max, s10Min, s10Max,
    s01Min, s01Max, s00Min, s00Max,
    reps,
  ] = raw.map(Number);
  if (
    ![orr, s11Min, s11Max, s10Min, s10Max, s01Min, s01Max, s00Min, s00Max, reps]
      .every(Number.isFinite)
  ) {
    setStatus(pselStatusElement, '十个输入都必须是有效数字', 'error');
    return;
  }
  if (!(orr > 0)) {
    setStatus(pselStatusElement, 'OR 必须是正数', 'error');
    return;
  }
  const dist = String(data.get('dist') ?? 'uniform');
  const rangeError = validateDistParams(dist, [
    { label: 'S11', a: s11Min, b: s11Max, kind: 'open-unit' },
    { label: 'S10', a: s10Min, b: s10Max, kind: 'unit' },
    { label: 'S01', a: s01Min, b: s01Max, kind: 'unit' },
    { label: 'S00', a: s00Min, b: s00Max, kind: 'open-unit' },
  ]);
  if (rangeError) {
    setStatus(pselStatusElement, rangeError, 'error');
    return;
  }
  if (!Number.isInteger(reps) || reps < 1 || reps > 10000) {
    setStatus(pselStatusElement, '模拟次数必须是 1 到 10000 之间的整数', 'error');
    return;
  }

  pselSubmitButton.disabled = true;
  setStatus(pselStatusElement, '计算中…', 'info');

  try {
    const result = await probsensSelectionOr(
      orr, s11Min, s11Max, s10Min, s10Max, s01Min, s01Max, s00Min, s00Max, reps, dist,
    );
    pselMedianElement.textContent = result.median === null ? '—' : format(result.median);
    pselLowerElement.textContent = result.lower === null ? '—' : format(result.lower);
    pselUpperElement.textContent = result.upper === null ? '—' : format(result.upper);
    pselValidElement.textContent = String(result.validReps);
    pselResultElement.hidden = false;
    if (result.validReps === 0) {
      setStatus(pselStatusElement, '所有抽样均无效，无法给出分位数', 'error');
    } else {
      setStatus(pselStatusElement, `计算完成（有效 ${result.validReps} 次）`, 'ok');
    }
  } catch (error) {
    pselResultElement.hidden = true;
    setStatus(pselStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    pselSubmitButton.disabled = false;
  }
});

pexpForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(pexpForm);
  const names = [
    'a', 'b', 'c', 'd',
    'se1_min', 'se1_max', 'sp1_min', 'sp1_max',
    'se0_min', 'se0_max', 'sp0_min', 'sp0_max',
    'reps',
  ];
  const raw = names.map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(pexpStatusElement, '请填写完整的十三个数字', 'error');
    return;
  }

  const [
    a, b, c, d,
    se1Min, se1Max, sp1Min, sp1Max,
    se0Min, se0Max, sp0Min, sp0Max,
    reps,
  ] = raw.map(Number);
  if (
    ![a, b, c, d, se1Min, se1Max, sp1Min, sp1Max, se0Min, se0Max, sp0Min, sp0Max, reps]
      .every(Number.isFinite)
  ) {
    setStatus(pexpStatusElement, '十三个输入都必须是有效数字', 'error');
    return;
  }
  if ([a, b, c, d].some((count) => count < 0)) {
    setStatus(pexpStatusElement, '四个计数不能为负', 'error');
    return;
  }
  const dist = String(data.get('dist') ?? 'uniform');
  const rangeError = validateDistParams(dist, [
    { label: 'Se_Y1', a: se1Min, b: se1Max, kind: 'strict-unit' },
    { label: 'Sp_Y1', a: sp1Min, b: sp1Max, kind: 'strict-unit' },
    { label: 'Se_Y0', a: se0Min, b: se0Max, kind: 'strict-unit' },
    { label: 'Sp_Y0', a: sp0Min, b: sp0Max, kind: 'strict-unit' },
  ]);
  if (rangeError) {
    setStatus(pexpStatusElement, rangeError, 'error');
    return;
  }
  if (!Number.isInteger(reps) || reps < 1 || reps > 10000) {
    setStatus(pexpStatusElement, '模拟次数必须是 1 到 10000 之间的整数', 'error');
    return;
  }

  pexpSubmitButton.disabled = true;
  setStatus(pexpStatusElement, '计算中…', 'info');

  try {
    const result = await probsensMisclassExposure(
      a, b, c, d,
      se1Min, se1Max, se0Min, se0Max,
      sp1Min, sp1Max, sp0Min, sp0Max,
      reps, dist,
    );
    pexpMedianElement.textContent = result.median === null ? '—' : format(result.median);
    pexpLowerElement.textContent = result.lower === null ? '—' : format(result.lower);
    pexpUpperElement.textContent = result.upper === null ? '—' : format(result.upper);
    pexpValidElement.textContent = String(result.validReps);
    pexpResultElement.hidden = false;
    if (result.validReps === 0) {
      setStatus(pexpStatusElement, '所有抽样均无效，无法给出分位数', 'error');
    } else {
      setStatus(pexpStatusElement, `计算完成（有效 ${result.validReps} 次）`, 'ok');
    }
  } catch (error) {
    pexpResultElement.hidden = true;
    setStatus(pexpStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    pexpSubmitButton.disabled = false;
  }
});

poutForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(poutForm);
  const names = [
    'a', 'b', 'c', 'd',
    'se_z1_min', 'se_z1_max', 'sp_z1_min', 'sp_z1_max',
    'se_z0_min', 'se_z0_max', 'sp_z0_min', 'sp_z0_max',
    'reps',
  ];
  const raw = names.map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(poutStatusElement, '请填写完整的十三个数字', 'error');
    return;
  }

  const [
    a, b, c, d,
    seZ1Min, seZ1Max, spZ1Min, spZ1Max,
    seZ0Min, seZ0Max, spZ0Min, spZ0Max,
    reps,
  ] = raw.map(Number);
  if (
    ![a, b, c, d, seZ1Min, seZ1Max, spZ1Min, spZ1Max, seZ0Min, seZ0Max, spZ0Min, spZ0Max, reps]
      .every(Number.isFinite)
  ) {
    setStatus(poutStatusElement, '十三个输入都必须是有效数字', 'error');
    return;
  }
  if ([a, b, c, d].some((count) => count < 0)) {
    setStatus(poutStatusElement, '四个计数不能为负', 'error');
    return;
  }
  const dist = String(data.get('dist') ?? 'uniform');
  const rangeError = validateDistParams(dist, [
    { label: 'Se_Z1', a: seZ1Min, b: seZ1Max, kind: 'strict-unit' },
    { label: 'Sp_Z1', a: spZ1Min, b: spZ1Max, kind: 'strict-unit' },
    { label: 'Se_Z0', a: seZ0Min, b: seZ0Max, kind: 'strict-unit' },
    { label: 'Sp_Z0', a: spZ0Min, b: spZ0Max, kind: 'strict-unit' },
  ]);
  if (rangeError) {
    setStatus(poutStatusElement, rangeError, 'error');
    return;
  }
  if (!Number.isInteger(reps) || reps < 1 || reps > 10000) {
    setStatus(poutStatusElement, '模拟次数必须是 1 到 10000 之间的整数', 'error');
    return;
  }

  poutSubmitButton.disabled = true;
  setStatus(poutStatusElement, '计算中…', 'info');

  try {
    const result = await probsensMisclassOutcome(
      a, b, c, d,
      seZ1Min, seZ1Max, seZ0Min, seZ0Max,
      spZ1Min, spZ1Max, spZ0Min, spZ0Max,
      reps, dist,
    );
    poutMedianElement.textContent = result.median === null ? '—' : format(result.median);
    poutLowerElement.textContent = result.lower === null ? '—' : format(result.lower);
    poutUpperElement.textContent = result.upper === null ? '—' : format(result.upper);
    poutValidElement.textContent = String(result.validReps);
    poutResultElement.hidden = false;
    if (result.validReps === 0) {
      setStatus(poutStatusElement, '所有抽样均无效，无法给出分位数', 'error');
    } else {
      setStatus(poutStatusElement, `计算完成（有效 ${result.validReps} 次）`, 'ok');
    }
  } catch (error) {
    poutResultElement.hidden = true;
    setStatus(poutStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    poutSubmitButton.disabled = false;
  }
});

mucForm.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(mucForm);
  const rrObsRaw = String(data.get('rr_obs') ?? '').trim();
  const ref0Raw = String(data.get('p_ref0') ?? '').trim();
  const ref1Raw = String(data.get('p_ref1') ?? '').trim();

  if (!rrObsRaw || !ref0Raw || !ref1Raw) {
    setStatus(mucStatusElement, '请填写 RR_obs 与参考水平的两层流行率', 'error');
    return;
  }

  const rrObs = Number(rrObsRaw);
  const pRef0 = Number(ref0Raw);
  const pRef1 = Number(ref1Raw);
  if (![rrObs, pRef0, pRef1].every(Number.isFinite)) {
    setStatus(mucStatusElement, 'RR_obs 与参考水平的流行率都必须是有效数字', 'error');
    return;
  }
  if (!(rrObs > 0)) {
    setStatus(mucStatusElement, 'RR_obs 必须是正数', 'error');
    return;
  }
  if (![pRef0, pRef1].every((probability) => probability >= 0 && probability <= 1)) {
    setStatus(mucStatusElement, '参考水平的流行率必须落在 0 到 1 之间', 'error');
    return;
  }

  const pU0 = [];
  const pU1 = [];
  const rrUu = [];
  for (const key of ['u1', 'u2', 'u3']) {
    const raw = ['p0', 'p1', 'rr'].map((field) =>
      String(data.get(`${key}_${field}`) ?? '').trim(),
    );
    const filled = raw.filter((text) => text !== '').length;
    if (filled === 0) {
      continue;
    }
    if (filled < 3) {
      setStatus(mucStatusElement, `水平 ${key} 的三列请全部填写或全部留空`, 'error');
      return;
    }

    const [p0, p1, rr] = raw.map(Number);
    if (![p0, p1, rr].every(Number.isFinite)) {
      setStatus(mucStatusElement, `水平 ${key} 的输入必须是有效数字`, 'error');
      return;
    }
    if (![p0, p1].every((probability) => probability >= 0 && probability <= 1)) {
      setStatus(mucStatusElement, `水平 ${key} 的流行率必须落在 0 到 1 之间`, 'error');
      return;
    }
    if (!(rr > 0)) {
      setStatus(mucStatusElement, `水平 ${key} 的 RR_uu'Y|Z 必须是正数`, 'error');
      return;
    }

    pU0.push(p0);
    pU1.push(p1);
    rrUu.push(rr);
  }

  if (pU0.length === 0) {
    setStatus(mucStatusElement, '至少需要填写一个非参考水平', 'error');
    return;
  }

  const tol = 1e-9;
  const sum0 = pRef0 + pU0.reduce((total, value) => total + value, 0);
  const sum1 = pRef1 + pU1.reduce((total, value) => total + value, 0);
  if (sum0 > 1 + tol) {
    setStatus(mucStatusElement, 'Z=0 层内参考水平与其余水平流行率之和不能超过 1', 'error');
    return;
  }
  if (sum1 > 1 + tol) {
    setStatus(mucStatusElement, 'Z=1 层内参考水平与其余水平流行率之和不能超过 1', 'error');
    return;
  }

  mucSubmitButton.disabled = true;
  setStatus(mucStatusElement, '计算中…', 'info');

  try {
    const rrAdjusted = await unmeasuredConfoundingRrMulti(rrObs, pRef0, pRef1, pU0, pU1, rrUu);
    mucAdjustedElement.textContent = format(rrAdjusted);
    mucResultElement.hidden = false;
    setStatus(mucStatusElement, '计算完成', 'ok');
  } catch (error) {
    mucResultElement.hidden = true;
    setStatus(mucStatusElement, `计算失败：${error.message}`, 'error');
  } finally {
    mucSubmitButton.disabled = false;
  }
});

// 参数含义随分布变化：uniform/triangular 为区间端点，normal/lognormal 为均值与标准差，beta 为两个形状参数
const DIST_LABEL_SUFFIX = {
  uniform: ['下限', '上限'],
  triangular: ['下限', '上限'],
  normal: ['均值', '标准差'],
  lognormal: ['对数均值', '对数标准差'],
  beta: ['shape1', 'shape2'],
};

function syncDistLabels(form) {
  const select = form.querySelector('select[name="dist"]');
  if (!select) {
    return;
  }
  const [first, second] = DIST_LABEL_SUFFIX[select.value] ?? DIST_LABEL_SUFFIX.uniform;
  form.querySelectorAll('.field label').forEach((label) => {
    const input = label.htmlFor ? document.getElementById(label.htmlFor) : null;
    if (!input || !/_(min|max)$/.test(input.name)) {
      return;
    }
    // 只改后缀 span，保留参数名里的上下标排版
    const suffixElement = label.querySelector('.label__suffix');
    if (!suffixElement) {
      return;
    }
    suffixElement.textContent = input.name.endsWith('_max') ? second : first;
  });
}

[probsensForm, pselForm, pexpForm, poutForm].forEach((form) => {
  const select = form.querySelector('select[name="dist"]');
  if (!select) {
    return;
  }
  select.addEventListener('change', () => syncDistLabels(form));
  syncDistLabels(form);
});

// uniform / triangular 时两个输入是区间端点，按参数自身的合法域校验
function uniformRangeError({ label, a, b, kind }) {
  if (kind === 'positive') {
    return a > 0 && a <= b ? null : `${label} 的区间必须满足 0 < 下限 ≤ 上限`;
  }
  const lowerOk = kind === 'unit' ? a >= 0 : a > 0;
  const upperOk = kind === 'strict-unit' ? b < 1 : b <= 1;
  if (lowerOk && upperOk && a <= b) {
    return null;
  }
  const lowerSign = kind === 'unit' ? '0 ≤' : '0 <';
  const upperSign = kind === 'strict-unit' ? '< 1' : '≤ 1';
  return `${label} 的区间必须满足 ${lowerSign} 下限 ≤ 上限 ${upperSign}`;
}

function validateDistParams(dist, params) {
  for (const param of params) {
    if (dist === 'beta') {
      if (!(param.a > 0 && param.b > 0)) {
        return `${param.label} 的 beta 参数必须都大于 0`;
      }
    } else if (dist === 'normal' || dist === 'lognormal') {
      if (!(param.b > 0)) {
        return `${param.label} 的标准差必须大于 0`;
      }
    } else {
      const error = uniformRangeError(param);
      if (error) {
        return error;
      }
    }
  }
  return null;
}

function fillCountTable(cells, counts) {
  cells.a.textContent = format(counts.a);
  cells.b.textContent = format(counts.b);
  cells.c.textContent = format(counts.c);
  cells.d.textContent = format(counts.d);
}

function format(value) {
  return value.toFixed(3);
}
