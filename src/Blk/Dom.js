// ページ（DOM）・イベント・タイマー・端末への保存を PureScript から使うための薄い橋渡し。
// 何をするかは PureScript（Main.purs など）で決め、ここはブラウザの呼び出しだけ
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
export const setStyle = el => k => v => () => { el.style[k] = v; };
export const setVar = el => k => v => () => { el.style.setProperty(k, v); };
export const rootVar = k => v => () => { document.documentElement.style.setProperty(k, v); };
export const setThemeColor = v => () => { const m = document.querySelector('meta[name=theme-color]'); if (m) m.content = v; };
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
export const rect = el => () => { const r = el.getBoundingClientRect(); return { left: r.left, top: r.top, width: r.width, height: r.height }; };
export const getValue = el => () => el.value;
export const setValue = el => v => () => { el.value = v; };
export const getChecked = el => () => el.checked;
export const setDisabled = el => b => () => { el.disabled = b; };
export const isOpen = el => () => !!el.open;
// アニメーションを最初からやり直すために、いまの見た目を計算させる
export const reflow = el => () => { void el.offsetWidth; };
// 中身が前と同じなら書き換えない（数字の欄は毎フレーム描き直すため）。書き換えたら true
export const setHtmlCached = el => s => () => { if (el._html === s) return false; el._html = s; el.innerHTML = s; return true; };
export const clearCache = el => () => { el._html = null; };
export const toCanvas = el => el;

// ===== イベント =====
export const on = el => ev => f => () => { el.addEventListener(ev, e => f(e)()); };
export const onPassive = el => ev => f => () => { el.addEventListener(ev, e => f(e)(), { passive: true }); };
export const onDoc = ev => f => () => { document.addEventListener(ev, e => f(e)()); };
// 一度だけ（f が true を返したら外す）。捕捉の段階で受け取る
export const onDocCaptureUntil = ev => f => () => {
  const h = e => { if (f(e)()) document.removeEventListener(ev, h, true); };
  document.addEventListener(ev, h, true);
};
export const onWindow = ev => f => () => { window.addEventListener(ev, () => f()); };
export const target = e => e.target;
export const clientX = e => e.clientX;
export const clientY = e => e.clientY;
export const key = e => e.key;
export const preventDefault = e => () => { e.preventDefault(); };
export const stopImmediate = e => () => { e.stopImmediatePropagation(); };
export const docHidden = () => document.hidden;

// ===== 時間 =====
export const setTimeout_ = ms => f => () => setTimeout(f, ms);
export const clearTimeout_ = t => () => { clearTimeout(t); };
export const setInterval_ = ms => f => () => setInterval(f, ms);
export const clearInterval_ = t => () => { clearInterval(t); };
export const raf = f => () => { requestAnimationFrame(t => f(t)()); };
export const perfNow = () => performance.now();
export const dateNow = () => Date.now();

// ===== 端末 =====
export const reducedMotion = () => { try { return matchMedia('(prefers-reduced-motion: reduce)').matches; } catch (e) { return false; } };
export const vibrate = p => () => { try { navigator.vibrate && navigator.vibrate(p.length === 1 ? p[0] : p); } catch (e) { /* 非対応なら何もしない */ } };
export const viewportHeight = () => (window.visualViewport && window.visualViewport.height) || window.innerHeight;
export const onViewportResize = f => () => { window.visualViewport && window.visualViewport.addEventListener('resize', () => f()); };
// ページ全体を覆う見えない目印を置き、画面に実際に映っている部分（上端と高さ）を知らせる
export const watchVisible = f => () => {
  const m = document.createElement('div');
  m.setAttribute('aria-hidden', 'true');
  m.style.cssText = 'position:fixed;left:0;top:0;width:1px;height:100%;opacity:0;pointer-events:none;z-index:-1';
  document.body.appendChild(m);
  if (!('IntersectionObserver' in window)) return;
  const steps = Array.from({ length: 101 }, (_, i) => i / 100);
  new IntersectionObserver(es => {
    const r = es[es.length - 1].intersectionRect;
    if (r && r.height > 0) f(r.top)(r.height)();
  }, { threshold: steps }).observe(m);
};
export const onResizeObs = el => f => () => { if ('ResizeObserver' in window) new ResizeObserver(() => f()).observe(el); };
export const fontsReady = f => () => { document.fonts && document.fonts.ready.then(() => f()); };

// ===== 端末への保存（blk- で始まるキー。使えない環境でも動くように） =====
export const storeGetImpl = k => () => { try { const v = localStorage.getItem('blk-' + k); return v === null ? null : JSON.parse(v); } catch (e) { return null; } };
export const storeSet = k => v => () => { try { localStorage.setItem('blk-' + k, JSON.stringify(v)); } catch (e) { /* 保存できなくても続行 */ } };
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
