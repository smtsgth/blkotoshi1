// 学習用ワーカーの橋渡し（作れない環境では null）
export const newWorkerImpl = () => {
  try {
    return new Worker(new URL('./trainworker.js', import.meta.url), { type: 'module' });
  } catch (e) {
    return null;
  }
};
export const postMsg = w => m => () => { w.postMessage(m); };
export const onMsg = w => f => () => { w.onmessage = e => f(e.data)(); };
export const terminate = w => () => { w.terminate(); };
