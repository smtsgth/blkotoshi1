// AI を別の処理（ワーカー）で考えさせるための橋渡し。使えない環境では null を返し、画面側で考える
export const newWorker = () => {
  try {
    return new Worker(new URL('./aiworker.js' + new URL(import.meta.url).search, import.meta.url), { type: 'module' });
  } catch (e) {
    return null;
  }
};
export const postAsk = w => id => req => () => { w.postMessage({ id, req }); };
export const onAnswer = w => f => onErr => () => {
  w.onmessage = e => f(e.data.id)(e.data.res)();
  w.onerror = () => onErr();
};
export const terminate = w => () => { w.terminate(); };
