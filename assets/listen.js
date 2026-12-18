// Keep both takes on one audio clock. Change the mix, not the playhead.
let active, context;
async function compare(figure) {
  const fallback = figure.querySelector('.takes');
  const controls = figure.querySelector('.compare');
  const play = controls.querySelector('.play');
  const buttons = [...controls.querySelectorAll('.switch button')];
  const seek = controls.querySelector('input');
  const clock = controls.querySelector('.elapsed');
  const wave = controls.querySelector('.wave');
  const path = wave.querySelector('path');
  context ??= new AudioContext();
  const buffers = await Promise.all([...fallback.querySelectorAll('audio')].map(async audio => {
    const response = await fetch(audio.src);
    if (!response.ok) throw new Error(response.status);
    return context.decodeAudioData(await response.arrayBuffer());
  }));
  const duration = buffers[0].duration;
  seek.max = duration;

  // Draw the peak envelope of each take, using the same amplitude scale.
  const shapes = buffers.map(buffer => {
    const data = buffer.getChannelData(0);
    let d = '';
    for (let x = 0; x < 800; x += 4) {
      const start = Math.floor(x * data.length / 800);
      const end = Math.floor((x + 4) * data.length / 800);
      let peak = 0;
      for (let i = start; i < end; i++) peak = Math.max(peak, Math.abs(data[i]));
      const h = Math.min(40, Math.round(peak * 72) + 1);
      d += `M${x + 2} ${40 - h}v${2 * h}`;
    }
    return d;
  });
  const gains = buffers.map((_, i) => {
    const gain = context.createGain();
    gain.gain.value = i === 0 ? 1 : 0;
    gain.connect(context.destination);
    return gain;
  });
  buttons.forEach((button, index) => button.addEventListener('click', () => {
    const now = context.currentTime;
    gains.forEach(({gain}, i) => {
      gain.setTargetAtTime(i === index ? 1 : 0, now, 0.008);
      buttons[i].setAttribute('aria-pressed', i === index);
    });
    path.setAttribute('d', shapes[index]);
  }));
  path.setAttribute('d', shapes[0]);

  let sources = [], startTime, offset = 0, frame;
  function position() {
    return sources.length ? Math.max(0, Math.min(context.currentTime - startTime, duration)) : offset;
  }
  function draw() {
    const t = position();
    seek.value = t;
    seek.setAttribute('aria-valuetext', `${t.toFixed(1)} seconds`);
    wave.style.setProperty('--played', `${t / duration * 100}%`);
    clock.textContent = `0:${String(Math.floor(t)).padStart(2, '0')}`;
    if (sources.length) frame = requestAnimationFrame(draw);
  }
  function stop(at) {
    cancelAnimationFrame(frame);
    for (const source of sources) {
      source.onended = null;
      source.stop();
    }
    sources = [];
    if (active === pause) active = null;
    offset = at;
    play.title = 'Play';
    play.setAttribute('aria-label', play.title);
    draw();
  }
  function pause() {
    stop(position());
  }
  function start() {
    if (active) active();
    active = pause;
    const when = context.currentTime + 0.015;
    startTime = when - offset;
    sources = buffers.map((buffer, i) => {
      const source = context.createBufferSource();
      source.buffer = buffer;
      source.connect(gains[i]);
      source.start(when, offset);
      return source;
    });
    sources[0].onended = () => stop(0);
    play.title = 'Pause';
    play.setAttribute('aria-label', play.title);
    draw();
  }
  play.addEventListener('click', async () => {
    if (sources.length) return pause();
    try {
      await context.resume();
      if (offset >= duration) offset = 0;
      if (!sources.length) start();
    } catch {
      controls.hidden = true;
      fallback.hidden = false;
    }
  });
  seek.addEventListener('input', () => {
    const playing = sources.length > 0;
    stop(seek.valueAsNumber);
    if (playing && offset < duration) start();
  });
  window.addEventListener('pagehide', pause);
  if (fallback.querySelector('audio:focus') || [...fallback.querySelectorAll('audio')].some(a => !a.paused)) return;
  draw();
  fallback.hidden = true;
  controls.hidden = false;
}

for (const figure of document.querySelectorAll('.listen')) {
  // The native players remain usable without Web Audio or if a file fails to load.
  if (window.AudioContext) compare(figure).catch(() => {});
}
