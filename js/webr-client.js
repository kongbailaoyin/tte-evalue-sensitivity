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

export async function evalueFromHr(hr, ciLower, ciUpper) {
  const webR = await initWebR();
  const args = [hr, ciLower, ciUpper].map(toRNumber).join(', ');
  // 从 R 的 list 里按名取出两个字段，直接拿到数值向量，避免 toJs 的嵌套结构
  const values = await webR.evalRRaw(
    `with(evalue_from_hr(${args}), c(evalue_point, evalue_ci))`,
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
