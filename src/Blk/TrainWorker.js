// 学習用ワーカーの橋渡し：メッセージの受け取り・送り、少しあとにもう一度呼ぶ、時刻
export const onMsg = f => () => { self.onmessage = e => f(e.data)(); };
export const post = m => () => { self.postMessage(m); };
export const later = f => () => { setTimeout(f, 0); };
export const now = () => performance.now();
