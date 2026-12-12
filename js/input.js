// 入力だけを扱う：ボタン・盤面のタッチ・キーボードを「操作名」に変えて act() に渡す
const REPEATS = new Set(['left', 'right', 'down']);
const KEYS = { ArrowLeft: 'left', ArrowRight: 'right', ArrowDown: 'down', ArrowUp: 'rotate', x: 'rotate', ' ': 'drop', c: 'hold', Shift: 'hold' };

export function bindControls({ buttons, surface, cellSize, act, pause, active = () => true }) {
  // ボタン：押しっぱなしで連続入力
  for (const b of buttons) {
    const a = b.dataset.act;
    let t1, t2;
    const stop = () => { clearTimeout(t1); clearInterval(t2); b.classList.remove('hold'); };
    b.addEventListener('pointerdown', e => {
      e.preventDefault();
      b.classList.add('hold');
      act(a);
      if (REPEATS.has(a)) t1 = setTimeout(() => { t2 = setInterval(() => act(a), 55); }, 170);
    });
    ['pointerup', 'pointerleave', 'pointercancel'].forEach(ev => b.addEventListener(ev, stop));
    b.addEventListener('contextmenu', e => e.preventDefault());
  }

  // 盤面：タップで回転、左右スワイプで移動、下スワイプで落下、素早く下へはらうと一気に落下、上スワイプでHOLD
  let sx = null, sy = 0, moved = false, held = false, t0 = 0;
  surface.addEventListener('pointerdown', e => { sx = e.clientX; sy = e.clientY; moved = false; held = false; t0 = Date.now(); });
  surface.addEventListener('pointermove', e => {
    if (sx === null) return;
    const dx = e.clientX - sx, dy = e.clientY - sy, step = Math.max(cellSize(), 18);
    if (Math.abs(dx) >= step) { act(dx > 0 ? 'right' : 'left'); sx = e.clientX; moved = true; }
    else if (dy >= step * 1.2 && Math.abs(dy) > Math.abs(dx)) { act('down'); sy = e.clientY; moved = true; }
    else if (dy <= -step * 1.5 && Math.abs(dy) > Math.abs(dx) && !held) { act('hold'); held = true; moved = true; }
  });
  surface.addEventListener('pointerup', e => {
    if (sx === null) return;
    const fast = Date.now() - t0 < 220;
    if (!moved) act('rotate');
    else if (fast && e.clientY - sy > 40) act('drop');
    sx = null;
  });
  surface.addEventListener('pointercancel', () => { sx = null; });

  // キーボード（PCで確認するとき用）
  document.addEventListener('keydown', e => {
    if (KEYS[e.key] && active()) { e.preventDefault(); act(KEYS[e.key]); }
    else if (e.key === 'p' || e.key === 'Escape') pause();
  });
}
