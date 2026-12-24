// Web Audio を PureScript から使うための薄い橋渡し（音の組み立ては Sound.purs）
export const newContextImpl = () => {
  const AC = window.AudioContext || window.webkitAudioContext;
  return AC ? new AC() : null;
};
export const stateImpl = ac => ac.state;
export const nowImpl = ac => ac.currentTime;
export const resumeImpl = ac => { ac.resume(); };
export const suspendImpl = ac => { ac.suspend(); };
export const sampleRate = ac => ac.sampleRate;
export const destination = ac => ac.destination;
export const compressorImpl = ac => ac.createDynamicsCompressor();
export const gainImpl = ac => ac.createGain();
export const oscImpl = (ac, type) => { const o = ac.createOscillator(); o.type = type; return o; };
export const filterImpl = (ac, type, freq, q) => { const f = ac.createBiquadFilter(); f.type = type; f.frequency.value = freq; f.Q.value = q; return f; };
export const sourceImpl = (ac, buf) => { const s = ac.createBufferSource(); s.buffer = buf; return s; };
export const convolverImpl = (ac, buf) => { const c = ac.createConvolver(); c.buffer = buf; return c; };
export const connectImpl = (a, b) => { a.connect(b); };
export const gainParam = n => n.gain;
export const freqParam = n => n.frequency;
export const detuneParam = n => n.detune;
export const setValueImpl = (p, v) => { p.value = v; };
export const setAtImpl = (p, v, t) => { p.setValueAtTime(v, t); };
export const linearToImpl = (p, v, t) => { p.linearRampToValueAtTime(v, t); };
export const expToImpl = (p, v, t) => { p.exponentialRampToValueAtTime(v, t); };
export const targetAtImpl = (p, v, t, tc) => { p.setTargetAtTime(v, t, tc); };
export const startStopImpl = (n, a, b) => { n.start(a); n.stop(b); };
// 残響の響き（だんだん小さくなる雑音。falloff が大きいほど早く小さくなる）と、雑音1秒ぶん。数が多いのでここで作る
export const impulseImpl = (ac, sec, falloff) => {
  const len = Math.floor(ac.sampleRate * sec), buf = ac.createBuffer(2, len, ac.sampleRate);
  for (let ch = 0; ch < 2; ch++) {
    const d = buf.getChannelData(ch);
    for (let i = 0; i < len; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / len) ** falloff;
  }
  return buf;
};
export const noiseImpl = ac => {
  const buf = ac.createBuffer(1, ac.sampleRate, ac.sampleRate), d = buf.getChannelData(0);
  for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1;
  return buf;
};
export const setIntervalImpl = (ms, f) => setInterval(f, ms);
export const clearIntervalImpl = id => { clearInterval(id); };
export const imul = a => b => Math.imul(a, b);
