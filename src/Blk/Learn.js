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
// 画面を消さない（Screen Wake Lock）。使えない環境では何もしない。画面が裏に回ると自動で外れるので、戻ったら取り直す
let wakeWanted = false;
let wakeLock = null;
const wakeTake = () => {
  if (!wakeWanted || wakeLock || !navigator.wakeLock) return;
  navigator.wakeLock.request('screen').then(l => {
    wakeLock = l;
    l.addEventListener('release', () => { wakeLock = null; });
    if (!wakeWanted) { l.release(); }
  }).catch(() => {});
};
document.addEventListener('visibilitychange', () => { if (document.visibilityState === 'visible') wakeTake(); });
export const setWake = on => () => {
  wakeWanted = on;
  if (on) wakeTake(); else if (wakeLock) { wakeLock.release(); }
};
// 使える処理の数（分からなければ 2）
export const cores = () => navigator.hardwareConcurrency || 2;
