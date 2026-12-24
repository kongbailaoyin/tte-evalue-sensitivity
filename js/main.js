import { initWebR, evalueFromHr } from './webr-client.js';

const form = document.getElementById('evalue-form');
const submitButton = document.getElementById('submit-btn');
const statusElement = document.getElementById('status');
const resultElement = document.getElementById('result');
const pointElement = document.getElementById('evalue-point');
const ciElement = document.getElementById('evalue-ci');

let ready = false;

function setStatus(text, kind = 'info') {
  statusElement.textContent = text;
  statusElement.dataset.kind = kind;
}

initWebR()
  .then(() => {
    ready = true;
    submitButton.disabled = false;
    setStatus('R 环境已就绪', 'ok');
  })
  .catch((error) => {
    setStatus(`R 环境加载失败：${error.message}`, 'error');
  });

form.addEventListener('submit', async (event) => {
  event.preventDefault();
  if (!ready) {
    return;
  }

  const data = new FormData(form);
  const raw = ['hr', 'ci_lower', 'ci_upper'].map((name) => String(data.get(name) ?? '').trim());

  if (raw.some((text) => text === '')) {
    setStatus('请填写完整的三个数字', 'error');
    return;
  }

  const [hr, ciLower, ciUpper] = raw.map(Number);
  if (![hr, ciLower, ciUpper].every(Number.isFinite)) {
    setStatus('三个输入都必须是有效数字', 'error');
    return;
  }
  if (!(hr > 0 && ciLower > 0 && ciUpper > 0)) {
    setStatus('三个输入都必须是正数', 'error');
    return;
  }
  if (ciLower >= ciUpper) {
    setStatus('CI 下限必须小于 CI 上限', 'error');
    return;
  }
  if (hr < ciLower || hr > ciUpper) {
    setStatus('HR 应落在 CI 区间内', 'error');
    return;
  }

  submitButton.disabled = true;
  setStatus('计算中…', 'info');

  try {
    const { evaluePoint, evalueCi } = await evalueFromHr(hr, ciLower, ciUpper);
    pointElement.textContent = format(evaluePoint);
    ciElement.textContent = format(evalueCi);
    resultElement.hidden = false;
    setStatus('计算完成', 'ok');
  } catch (error) {
    resultElement.hidden = true;
    setStatus(`计算失败：${error.message}`, 'error');
  } finally {
    submitButton.disabled = false;
  }
});

function format(value) {
  return value.toFixed(3);
}
