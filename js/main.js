import { initWebR, evalueFromHr, selectionBiasOr } from './webr-client.js';

const form = document.getElementById('evalue-form');
const submitButton = document.getElementById('submit-btn');
const statusElement = document.getElementById('status');
const resultElement = document.getElementById('result');
const pointElement = document.getElementById('evalue-point');
const ciElement = document.getElementById('evalue-ci');

const biasForm = document.getElementById('bias-form');
const biasSubmitButton = document.getElementById('bias-submit');
const biasStatusElement = document.getElementById('bias-status');
const biasResultElement = document.getElementById('bias-result');
const biasOrAdjustedElement = document.getElementById('bias-or-adjusted');

let ready = false;

function setStatus(element, text, kind = 'info') {
  element.textContent = text;
  element.dataset.kind = kind;
}

initWebR()
  .then(() => {
    ready = true;
    submitButton.disabled = false;
    biasSubmitButton.disabled = false;
    setStatus(statusElement, 'R 环境已就绪', 'ok');
  })
  .catch((error) => {
    const message = `R 环境加载失败：${error.message}`;
    setStatus(statusElement, message, 'error');
    setStatus(biasStatusElement, message, 'error');
  });

form.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(form);
  const raw = ['hr', 'ci_lower', 'ci_upper'].map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus(statusElement, '请填写完整的三个数字', 'error');
    return;
  }

  const [hr, ciLower, ciUpper] = raw.map(Number);
  if (![hr, ciLower, ciUpper].every(Number.isFinite)) {
    setStatus(statusElement, '三个输入都必须是有效数字', 'error');
    return;
  }
  if (!(hr > 0 && ciLower > 0 && ciUpper > 0)) {
    setStatus(statusElement, '三个输入都必须是正数', 'error');
    return;
  }
  if (ciLower >= ciUpper) {
    setStatus(statusElement, 'CI 下限必须小于 CI 上限', 'error');
    return;
  }
  if (hr < ciLower || hr > ciUpper) {
    setStatus(statusElement, 'HR 应落在 CI 区间内', 'error');
    return;
  }

  submitButton.disabled = true;
  setStatus(statusElement, '计算中…', 'info');

  try {
    const { evaluePoint, evalueCi } = await evalueFromHr(hr, ciLower, ciUpper);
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

function format(value) {
  return value.toFixed(3);
}
