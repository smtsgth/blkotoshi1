// 学習用ワーカーの橋渡し（作れない環境では null）
export const newWorkerImpl = () => {
  try {
    return new Worker(new URL('./trainworker.js' + new URL(import.meta.url).search, import.meta.url), { type: 'module' });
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
// ファイルに書き出す（ダウンロードさせる）
export const downloadText = name => text => () => {
  const url = URL.createObjectURL(new Blob([text], { type: 'application/json' }));
  const a = document.createElement('a');
  a.href = url; a.download = name;
  document.body.appendChild(a); a.click(); a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
};
// バイト列をファイルに書き出す
export const downloadBytes = name => bytes => () => {
  const url = URL.createObjectURL(new Blob([bytes], { type: 'application/octet-stream' }));
  const a = document.createElement('a');
  a.href = url; a.download = name;
  document.body.appendChild(a); a.click(); a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
};
// ファイルを選んで、名前と中身（バイト列）を渡す
export const pickBytes = cb => () => {
  const input = document.createElement('input');
  input.type = 'file'; input.accept = '.json,.safetensors,application/json';
  input.onchange = () => {
    const f = input.files && input.files[0];
    if (f) f.arrayBuffer().then(b => cb(f.name)(new Uint8Array(b))());
  };
  input.click();
};
// 文字をクリップボードにコピーする（使えなければ false）
export const copyText = text => () => {
  try {
    if (navigator.clipboard && navigator.clipboard.writeText) { navigator.clipboard.writeText(text).catch(() => {}); return true; }
    const t = document.createElement('textarea'); t.value = text; document.body.appendChild(t); t.select();
    const ok = document.execCommand('copy'); t.remove(); return ok;
  } catch (e) { return false; }
};
