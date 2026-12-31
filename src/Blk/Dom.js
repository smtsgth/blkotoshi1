// ブラウザを使うための薄い橋渡し（ページ・イベント・タイマー・保存・キャンバス・ワーカー・ファイル・タブの間の鍵など）。
// 何をするかは PureScript で決め、ここはブラウザの呼び出しだけ。
// ワーカーと tools/ の Node からも読むので、読み込んだだけでは document などに触らない

// ===== ページ =====
// 要素を探す・中身や属性を読み書きする・大きさを測る。名前はブラウザの命令とほぼ同じ（型と使い方の説明は Dom.purs）
export const byId = id => () => document.getElementById(id);
export const body = () => document.body;
export const queryAll = sel => () => Array.from(document.querySelectorAll(sel));
export const queryIn = el => sel => () => el.querySelector(sel);
export const closest = el => sel => () => (el && el.closest ? el.closest(sel) : null);
export const matches = el => sel => () => !!(el && el.matches && el.matches(sel));
export const parent = el => () => el.parentElement;
export const setText = el => s => () => { el.textContent = s; };
export const getText = el => () => el.textContent;
export const setHtml = el => s => () => { el.innerHTML = s; };
export const appendHtml = el => s => () => { el.insertAdjacentHTML('beforeend', s); };
export const remove = el => () => { el.remove(); };
export const setHidden = el => b => () => { el.hidden = b; };
export const getHidden = el => () => el.hidden;
export const toggleClass = el => c => b => () => { el.classList.toggle(c, b); };
export const hasClass = el => c => () => el.classList.contains(c);
export const getData = el => k => () => { const v = el.dataset[k]; return v === undefined ? null : v; };
export const setData = el => k => v => () => { el.dataset[k] = v; };
export const setAttr = el => k => v => () => { el.setAttribute(k, v); };
export const setStyle = el => k => v => () => { el.style[k] = v; };
export const setVar = el => k => v => () => { el.style.setProperty(k, v); };
export const rootVar = k => v => () => { document.documentElement.style.setProperty(k, v); };
export const setThemeColor = v => () => { const m = document.querySelector('meta[name=theme-color]'); if (m) m.content = v; };
// 大きさと位置。client：枠線を除いた内側、offset：枠線を含む（offsetLeft・Top は親の中の位置）、scroll：はみ出した分も含む中身
export const clientWidth = el => () => el.clientWidth;
export const clientHeight = el => () => el.clientHeight;
export const offsetWidth = el => () => el.offsetWidth;
export const offsetHeight = el => () => el.offsetHeight;
export const offsetLeft = el => () => el.offsetLeft;
export const offsetTop = el => () => el.offsetTop;
export const scrollWidth = el => () => el.scrollWidth;
export const getScrollLeft = el => () => el.scrollLeft;
export const setScrollLeft = el => v => () => { el.scrollLeft = v; };
export const setScrollTop = el => v => () => { el.scrollTop = v; };
export const scrollToLeft = el => left => smooth => () => { el.scrollTo({ left, behavior: smooth ? 'smooth' : 'auto' }); };
// 画面の中の位置（スクロールや拡大も入った、見えているとおりの値）
export const rect = el => () => { const r = el.getBoundingClientRect(); return { left: r.left, top: r.top, width: r.width, height: r.height }; };
export const getValue = el => () => el.value;
export const setValue = el => v => () => { el.value = v; };
export const getChecked = el => () => el.checked;
export const setDisabled = el => b => () => { el.disabled = b; };
export const isOpen = el => () => !!el.open;
// 中身が前と同じなら書き換えない（数字の欄は毎フレーム描き直すため）。書き換えたら true
export const setHtmlCached = el => s => () => { if (el._html === s) return false; el._html = s; el.innerHTML = s; return true; };
export const clearCache = el => () => { el._html = null; };
export const toCanvas = el => el;

// ===== イベント =====
// どれも、PureScript の関数 f(e) が返す「すること」を、その場で行う
export const on = el => ev => f => () => { el.addEventListener(ev, e => f(e)()); };
export const onPassive = el => ev => f => () => { el.addEventListener(ev, e => f(e)(), { passive: true }); };
export const onDoc = ev => f => () => { document.addEventListener(ev, e => f(e)()); };
// f が true を返すまで、起きるたびに呼ぶ（true が返ったら外す）。捕捉の段階で受け取る
export const onDocCaptureUntil = ev => f => () => {
  const h = e => { if (f(e)()) document.removeEventListener(ev, h, true); };
  document.addEventListener(ev, h, true);
};
export const onWindow = ev => f => () => { window.addEventListener(ev, () => f()); };
// 知らせの中身を取り出すだけ
export const target = e => e.target;
export const clientX = e => e.clientX;
export const clientY = e => e.clientY;
export const key = e => e.key;
export const code = e => e.code;
export const clickCount = e => e.detail;
export const keyRepeat = e => e.repeat;
export const pointerId = e => e.pointerId;
// この指（マウス）の動きを、el の外に出ても el に届ける
export const capturePointer = el => e => () => { try { el.setPointerCapture(e.pointerId); } catch { /* もう離れている指など */ } };
export const pointerType = e => e.pointerType;
export const buttons = e => e.buttons;
// 押したのが主のボタン（指か左クリック）か、一緒に押しているキーがあるか
export const mainButton = e => e.button === 0;
export const withModifier = e => e.ctrlKey || e.metaKey || e.altKey;
export const fireInput = el => () => { el.dispatchEvent(new Event('input', { bubbles: true })); };
export const preventDefault = e => () => { e.preventDefault(); };
export const stopImmediate = e => () => { e.stopImmediatePropagation(); };
export const docHidden = () => document.hidden;

// ===== 時間 =====
// タイマーと時計（説明は Dom.purs）
export const setTimeout_ = ms => f => () => setTimeout(f, ms);
export const clearTimeout_ = t => () => { clearTimeout(t); };
export const setInterval_ = ms => f => () => setInterval(f, ms);
export const clearInterval_ = t => () => { clearInterval(t); };
export const raf = f => () => { requestAnimationFrame(t => f(t)()); };
export const perfNow = () => performance.now();
export const dateNow = () => Date.now();

// ===== 端末 =====
// 使えない・分からないときは false
export const reducedMotion = () => { try { return matchMedia('(prefers-reduced-motion: reduce)').matches; } catch (e) { return false; } };
export const vibrate = p => () => { try { navigator.vibrate && navigator.vibrate(p.length === 1 ? p[0] : p); } catch (e) { /* 非対応なら何もしない */ } };
// 文字を打つキーボードや拡大で変わる、実際に見えている高さ（分からなければ窓の高さ）
export const viewportHeight = () => (window.visualViewport && window.visualViewport.height) || window.innerHeight;
export const onViewportResize = f => () => { window.visualViewport && window.visualViewport.addEventListener('resize', () => f()); };
// 高さが画面いっぱいの、見えない目印（幅 1px）を置き、画面に実際に映っている部分（上端と高さ）を知らせる。
// 見えている割合が 1/steps 変わるごとに知らせる
export const watchVisible = steps => f => () => {
  const m = document.createElement('div');
  m.setAttribute('aria-hidden', 'true');
  m.style.cssText = 'position:fixed;left:0;top:0;width:1px;height:100%;opacity:0;pointer-events:none;z-index:-1';
  document.body.appendChild(m);
  if (!('IntersectionObserver' in window)) return;
  new IntersectionObserver(es => {
    const r = es[es.length - 1].intersectionRect;
    if (r && r.height > 0) f(r.top)(r.height)();
  }, { threshold: Array.from({ length: steps + 1 }, (_, i) => i / steps) }).observe(m);
};
// 要素の大きさが変わったら知らせる（古いブラウザでは知らせない）
export const onResizeObs = el => f => () => { if ('ResizeObserver' in window) new ResizeObserver(() => f()).observe(el); };
// 画面の画素の倍率が変わるたびに呼ぶ（変わるたびに、新しい倍率で見張り直す）
export const onPixelRatio = f => () => {
  const watch = () => matchMedia(`(resolution: ${window.devicePixelRatio}dppx)`).addEventListener('change', () => { f(); watch(); }, { once: true });
  watch();
};
// 中を押せなくする・画面を動かさずにキーの選択を移す・文字の読み込みを待つ
export const setInert = el => on => () => { el.inert = on; };
export const focus = el => () => { el.focus({ preventScroll: true }); };
export const fontsReady = f => () => { document.fonts && document.fonts.ready.then(() => f()); };

// ===== 端末への保存（blk- で始まるキー。使えない環境でも動くように） =====
// 読む・書く・書けたかを返す・消す・その名前で始まるキーの一覧（blk- は除いて返す）
export const storeGetImpl = k => () => { try { const v = localStorage.getItem('blk-' + k); return v === null ? null : JSON.parse(v); } catch (e) { return null; } };
export const storeSet = k => v => () => { try { localStorage.setItem('blk-' + k, JSON.stringify(v)); } catch (e) { /* 保存できなくても続行 */ } };
export const storeTry = k => v => () => { try { localStorage.setItem('blk-' + k, JSON.stringify(v)); return true; } catch (e) { return false; } };
export const storeRemove = k => () => { try { localStorage.removeItem('blk-' + k); } catch (e) { /* 消せなくても続行 */ } };
export const storeKeys = prefix => () => { try { return Object.keys(localStorage).filter(k => k.startsWith('blk-' + prefix)).map(k => k.slice(4)); } catch (e) { return []; } };
// 要素の上端が見えるところまでスクロールする
export const scrollIntoView = el => () => { el.scrollIntoView({ block: 'start' }); };

// ===== そのほか =====
// 無いかもしれない要素（無ければ null）
export const byIdN = id => () => document.getElementById(id);
// 同じもの（同じ参照）か。描き直しが要るかを見るのに使う
export const same = a => b => a === b;
// ブラウザの名前など（Firefox かどうかを見るのに使う）
export const userAgent = () => navigator.userAgent;
// Node など、アドレスのない環境では空
export const locationSearch = () => (typeof location === 'undefined' ? '' : location.search);
// 子の div を足して返す（演出の小さな部品を作るため）
export const appendDiv = parent => cls => () => {
  const e = document.createElement('div');
  e.className = cls;
  parent.appendChild(e);
  return e;
};

// ===== キャンバス =====
// Canvas 2D の命令をそのまま呼ぶだけ（まとまりごとの説明は Dom.purs）
export const fillStyleImpl = (c, s) => { c.fillStyle = s; };
export const fillGradientImpl = (c, g) => { c.fillStyle = g; };
export const strokeStyleImpl = (c, s) => { c.strokeStyle = s; };
export const lineWidthImpl = (c, w) => { c.lineWidth = w; };
export const lineJoinImpl = (c, s) => { c.lineJoin = s; };
export const alphaImpl = (c, a) => { c.globalAlpha = a; };
export const getAlphaImpl = c => c.globalAlpha;
export const fillRectImpl = (c, x, y, w, h) => c.fillRect(x, y, w, h);
export const strokeRectImpl = (c, x, y, w, h) => c.strokeRect(x, y, w, h);
export const clearRectImpl = (c, x, y, w, h) => c.clearRect(x, y, w, h);
export const beginPathImpl = c => c.beginPath();
export const moveToImpl = (c, x, y) => c.moveTo(x, y);
export const lineToImpl = (c, x, y) => c.lineTo(x, y);
export const quadImpl = (c, cx, cy, x, y) => c.quadraticCurveTo(cx, cy, x, y);
// 丸と楕円は、いつも1周ぶん
export const arcImpl = (c, x, y, r) => c.arc(x, y, r, 0, Math.PI * 2);
export const ellipseImpl = (c, x, y, rx, ry, rot) => c.ellipse(x, y, rx, ry, rot, 0, Math.PI * 2);
// 角の丸い四角（古いブラウザでは角なし）
export const roundRectImpl = (c, x, y, w, h, r) => { if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); };
export const fillImpl = c => c.fill();
export const strokeImpl = c => c.stroke();
export const saveImpl = c => c.save();
export const restoreImpl = c => c.restore();
export const translateImpl = (c, x, y) => c.translate(x, y);
export const scaleImpl = (c, x, y) => c.scale(x, y);
export const rotateImpl = (c, a) => c.rotate(a);
export const drawImageImpl = (c, img, x, y, w, h) => c.drawImage(img, x, y, w, h);
export const radialImpl = (c, x0, y0, r0, x1, y1, r1) => c.createRadialGradient(x0, y0, r0, x1, y1, r1);
export const linearImpl = (c, x0, y0, x1, y1) => c.createLinearGradient(x0, y0, x1, y1);
export const addStopImpl = (g, o, s) => g.addColorStop(o, s);
// 書体・大きさと、速さより字の形の正確さを優先する指定（CSS の text-rendering と同じ）
export const fontImpl = (c, f) => { c.font = f; c.textRendering = 'geometricPrecision'; };
export const measureImpl = (c, t) => c.measureText(t).width;
export const fillTextImpl = (c, t, x, y) => c.fillText(t, x, y);
export const strokeTextImpl = (c, t, x, y) => c.strokeText(t, x, y);
export const textAlignImpl = (c, s) => { c.textAlign = s; };
export const textBaselineImpl = (c, s) => { c.textBaseline = s; };
// 画面の画素の倍率（分からなければ 1）
export const devicePixelRatio = () => window.devicePixelRatio || 1;

// キャンバスを表示サイズに合わせ、高解像度画面でもくっきり描けるようにする
// opaque：毎回全体を塗る盤面は不透明にする（後ろと重ね合わせずにすみ、Firefox などで軽くなる）。最初に呼んだときだけ効く
export const sizeCanvasImpl = (cv, w, h, opaque, d) => {
  // 表示サイズは、画素の数をちょうど画素の倍率で割った大きさにする（50.6px のような半端な大きさだと、ブラウザが絵を拡大縮小して、小さい文字がぼやけたりギザギザになったりする）
  const pw = Math.max(1, Math.round(w * d)), ph = Math.max(1, Math.round(h * d));
  cv.style.width = pw / d + 'px';
  cv.style.height = ph / d + 'px';
  cv.width = pw;
  cv.height = ph;
  const ctx = cv.getContext('2d', { alpha: !opaque });
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return ctx;
};

// 画面に出さない小さなキャンバス（ブロック1マスの絵を作り置きするため）。s は表示の大きさ、d は画素の倍率
export const spriteImpl = (s, d) => {
  const img = document.createElement('canvas');
  img.width = img.height = Math.max(1, Math.ceil(s * d));
  const ctx = img.getContext('2d');
  ctx.scale(img.width / s, img.height / s);
  return { img, ctx };
};
// 画面に出さないキャンバス（盤面の止まっている部分を作り置きするため）。sizeCanvas と同じ画素の並びにする
export const layerImpl = (w, h, d) => {
  const img = document.createElement('canvas');
  img.width = Math.round(w * d);
  img.height = Math.round(h * d);
  const ctx = img.getContext('2d');
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return { img, ctx };
};
// 作り置きを、今の位置に画素をそろえてそのまま写す（拡大・縮小しないので、直接描いたのと同じ絵になる）
export const pasteImpl = (c, img) => {
  const t = c.getTransform();
  c.save();
  c.setTransform(1, 0, 0, 1, t.e, t.f);
  c.drawImage(img, 0, 0);
  c.restore();
};
// 画面に出さないキャンバスの絵を ImageBitmap にする（できたら k に渡す。使えないブラウザでは何もしない）
export const toBitmapImpl = (img, k) => { if (window.createImageBitmap) createImageBitmap(img).then(b => k(b)(), () => {}); };

// 日時の表示 12/05 09:03（端末の時刻で）
export const fmtDate = t => {
  const d = new Date(t), p = n => String(n).padStart(2, '0');
  return `${d.getMonth() + 1}/${p(d.getDate())} ${p(d.getHours())}:${p(d.getMinutes())}`;
};

// ===== ワーカー（画面側）。作れない環境では null =====
// ワーカーのファイルは、app.js と同じ場所の、同じ ?v= の印で読む（新しい画面と古いワーカーが混ざらないように）
export const newWorker = file => () => {
  try {
    return new Worker(new URL('./' + file + new URL(import.meta.url).search, import.meta.url), { type: 'module' });
  } catch (e) {
    return null;
  }
};
// AI のワーカー：問い合わせを送る・答えを受け取る（id は、どの問い合わせの答えかの番号。読み込めないなどの失敗は onErr）
export const postAsk = w => id => req => () => { w.postMessage({ id, req }); };
export const onAnswer = w => f => onErr => () => {
  w.onmessage = e => f(e.data.id)(e.data.res)();
  w.onerror = () => onErr();
};
// ワーカーを終わらせる・学習のワーカーとのやりとり
export const terminate = w => () => { w.terminate(); };
export const postMsg = w => m => () => { w.postMessage(m); };
export const onMsg = w => f => onErr => () => {
  w.onmessage = e => f(e.data)();
  w.onerror = () => onErr();
};

// ===== ワーカー（中の側） =====
// AI のワーカー：問い合わせを受け取り、答えを返す
export const onAsk = f => () => { self.onmessage = e => f(e.data.id)(e.data.req)(); };
export const answer = id => res => () => { self.postMessage({ id, res }); };
// 学習のワーカー：命令を受け取り、知らせを送り、少しあとにもう一度呼ぶ
export const onCommand = f => () => { self.onmessage = e => f(e.data)(); };
export const postToPage = m => () => { self.postMessage(m); };
// setTimeout はタブが裏に回ると、1秒に1回ほどにまで間引かれる。MessageChannel なら間引かれず、裏でも学習が進む
// （このファイルは Node の道具からも読まれるので、MessageChannel は使うときに作る）
let ch = null, next = null;
export const later = f => () => {
  if (!ch) {
    ch = new MessageChannel();
    ch.port1.onmessage = () => { const g = next; next = null; if (g) g(); };
  }
  next = f;
  ch.port2.postMessage(0);
};

// ===== 画面の点灯・ファイル・クリップボード =====
// 画面を消さない（Screen Wake Lock）。使えない環境では何もしない。画面が裏に回ると自動で外れるので、戻ったら取り直す
let wakeWanted = false;
let wakeLock = null;
// 点灯を頼む（頼んでいない・もう取ってある・使えないときは何もしない）。取れるまでの間に要らなくなっていたら、すぐ外す
const wakeTake = () => {
  if (!wakeWanted || wakeLock || !navigator.wakeLock) return;
  navigator.wakeLock.request('screen').then(l => {
    wakeLock = l;
    l.addEventListener('release', () => { wakeLock = null; });
    if (!wakeWanted) { l.release(); }
  }).catch(() => {});
};
// 読み込んだだけでは document に触らない（このファイルは Node の道具からも読まれるため）
let wakeBound = false;
export const setWake = on => () => {
  if (!wakeBound) {
    wakeBound = true;
    document.addEventListener('visibilitychange', () => { if (document.visibilityState === 'visible') wakeTake(); });
  }
  wakeWanted = on;
  if (on) wakeTake(); else if (wakeLock) { wakeLock.release(); }
};
// 使える処理の数（分からなければ 0）
export const cores = () => navigator.hardwareConcurrency || 0;
// JSON の文字との変換（読めなければ null）
export const stringify = v => JSON.stringify(v);
export const parseJson = s => { try { return JSON.parse(s); } catch (e) { return null; } };
// 同じ中身かを比べるための文字（名前の順をそろえる）
export const canon = v => JSON.stringify(v, (k, x) => x && typeof x === 'object' && !Array.isArray(x) ? Object.fromEntries(Object.entries(x).sort()) : x);
// 鍵を取って k を呼ぶ。ほかが持っているとき、wait なら返るまで待ち、そうでなければ何もしない。k に渡した関数を呼ぶと返す
export const withLock = name => wait => k => () => {
  if (!navigator.locks) return k(() => {})();
  navigator.locks.request(name, { ifAvailable: !wait }, lock => lock && new Promise(done => k(() => done())()));
};
// ファイルの中身（バイト列）を、文字にする
export const decodeText = bytes => new TextDecoder().decode(bytes);
// 通信する（ms たっても終わらなければ打ち切る）。返事の番号と文字を cb に渡す（つながらなければ 0 と空）。ブラウザの覚え書きは使わない
export const request = o => cb => () => {
  fetch(o.url, { method: o.method, headers: o.headers, body: o.body === '' ? undefined : o.body, cache: 'no-store', signal: AbortSignal.timeout(o.ms) })
    .then(r => r.text().then(t => [r.status, t]))
    .then(([s, t]) => cb(s)(t)(), () => cb(0)('')());
};
// ページを読み込み直す
export const reload = () => { location.reload(); };
// ファイルに書き出す（ダウンロードさせる）。ダウンロードが始まるのを revokeMs(ms) 待ってから、作った URL を片づける
const download = (revokeMs, name, data, type) => {
  const url = URL.createObjectURL(new Blob([data], { type }));
  const a = document.createElement('a');
  a.href = url; a.download = name;
  document.body.appendChild(a); a.click(); a.remove();
  setTimeout(() => URL.revokeObjectURL(url), revokeMs);
};
export const downloadText = revokeMs => name => text => () => { download(revokeMs, name, text, 'application/json'); };
// バイト列をファイルに書き出す
export const downloadBytes = revokeMs => name => bytes => () => { download(revokeMs, name, bytes, 'application/octet-stream'); };
// ファイルを選んで、名前と中身（バイト列）を渡す（accept：選べるものの一覧）
export const pickBytes = accept => cb => () => {
  const input = document.createElement('input');
  input.type = 'file'; input.accept = accept;
  input.onchange = () => {
    const f = input.files && input.files[0];
    if (f) f.arrayBuffer().then(b => cb(f.name)(new Uint8Array(b))());
  };
  input.click();
};
// 文字をクリップボードにコピーして、できたかを cb に渡す（新しい方法が無いか断られたら、昔の方法でやってみる）
export const copyText = text => cb => () => {
  const old = () => {
    try {
      const t = document.createElement('textarea'); t.value = text; document.body.appendChild(t); t.select();
      const ok = document.execCommand('copy'); t.remove(); return ok;
    } catch (e) { return false; }
  };
  const clip = navigator.clipboard;
  if (clip && clip.writeText) clip.writeText(text).then(() => cb(true)(), () => cb(old())());
  else cb(old())();
};
