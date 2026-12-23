// 学習用ワーカーの橋渡し：メッセージの受け取り・送り、少しあとにもう一度呼ぶ、時刻
export const onMsg = f => () => { self.onmessage = e => f(e.data)(); };
export const post = m => () => { self.postMessage(m); };
// setTimeout はタブが裏に回ると、1秒に1回ほどにまで間引かれる。MessageChannel なら間引かれず、裏でも学習が進む
const ch = new MessageChannel();
let next = null;
ch.port1.onmessage = () => { const f = next; next = null; if (f) f(); };
export const later = f => () => { next = f; ch.port2.postMessage(0); };
export const now = () => performance.now();
