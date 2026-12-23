// Keep both takes on one audio clock. Change the mix, not the playhead.
let active, context;

// Keep native players and the A/B transport from playing over one another.
const players = document.querySelectorAll('.post-content audio, .post-content video');
function pauseOthers(current) {
  if (active) active();
  for (const player of players) {
    if (player !== current && !player.paused) player.pause();
  }
}
for (const player of players) {
  player.addEventListener('play', () => pauseOthers(player));
}

for (const link of document.querySelectorAll('.relay a[data-at]')) {
  link.addEventListener('click', event => {
    if (event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
    const player = link.closest('.relay').querySelector('video, audio');
    event.preventDefault();
    player.currentTime = Number(link.dataset.at);
    player.play().catch(() => player.focus());
    player.scrollIntoView({ block: 'nearest' });
  });
}

// Heights drawn from each recording while the site was built (_plugins/waveform.rb).
const SCALE = '0123456789abcdefghijklmnopqrstuvwxyzABCDE';
const outline = wave => [...wave].map((bar, i) => {
  const h = SCALE.indexOf(bar);
  return `M${i * 4 + 2} ${40 - h}v${2 * h}`;
}).join('');

function compare(figure) {
  const fallback = figure.querySelector('.takes');
  const takes = [...fallback.querySelectorAll('audio')];
  const controls = figure.querySelector('.compare');
  const play = controls.querySelector('.play');
  const buttons = [...controls.querySelectorAll('.switch button')];
  const seek = controls.querySelector('input');
  const clock = controls.querySelector('.elapsed');
  const wave = controls.querySelector('.wave');
  const path = wave.querySelector('path');
  const shapes = takes.map(take => outline(take.dataset.wave));
  const buffers = [], loads = [], gains = [], sources = [];
  let duration = Number(seek.max), take = 0, playing = false, startTime, offset = 0, frame;

  // Nothing is downloaded until someone presses Play. The take they are on comes
  // first; the other joins it on the same clock as soon as it arrives.
  function load(i) {
    return loads[i] ??= fetch(takes[i].src).then(async response => {
      if (!response.ok) throw new Error(response.status);
      buffers[i] = await context.decodeAudioData(await response.arrayBuffer());
      gains[i] = context.createGain();
      gains[i].gain.value = 0;
      gains[i].connect(context.destination);
      if (playing) join(i);
    });
  }
  function position() {
    return playing && startTime !== undefined
      ? Math.max(0, Math.min(context.currentTime - startTime, duration)) : offset;
  }
  function draw() {
    const t = position();
    seek.value = t;
    seek.setAttribute('aria-valuetext', `${t.toFixed(1)} seconds`);
    wave.style.setProperty('--played', `${t / duration * 100}%`);
    clock.textContent = `0:${String(Math.floor(t)).padStart(2, '0')}`;
    if (playing) frame = requestAnimationFrame(draw);
  }
  // Hear the chosen take. Until it has arrived, keep hearing the other one.
  function mix() {
    const heard = sources[take] ? take : 1 - take;
    gains.forEach(({gain}, i) => gain.setTargetAtTime(i === heard ? 1 : 0, context.currentTime, 0.008));
  }
  function join(i) {
    const when = context.currentTime + 0.015;
    startTime ??= when - offset;
    if (when - startTime >= buffers[i].duration) return;
    const source = sources[i] = context.createBufferSource();
    source.buffer = buffers[i];
    source.connect(gains[i]);
    source.onended = () => stop(0);
    source.start(when, when - startTime);
    mix();
  }
  function stop(at) {
    cancelAnimationFrame(frame);
    for (const source of sources.splice(0)) {
      if (!source) continue;
      source.onended = null;
      source.stop();
    }
    for (const {gain} of gains.filter(Boolean)) {
      gain.cancelScheduledValues(0);
      gain.value = 0;
    }
    playing = false;
    startTime = undefined;
    if (active === pause) active = null;
    offset = at;
    play.removeAttribute('aria-busy');
    play.title = 'Play';
    play.setAttribute('aria-label', play.title);
    draw();
  }
  function pause() {
    stop(position());
  }
  function start() {
    pauseOthers();
    active = pause;
    playing = true;
    play.title = 'Pause';
    play.setAttribute('aria-label', play.title);
    takes.forEach((_, i) => buffers[i] && join(i));
    draw();
  }
  function giveUp() {
    if (playing) pause();
    controls.hidden = true;
    fallback.hidden = false;
  }
  play.addEventListener('click', async () => {
    if (playing) return pause();
    try {
      context ??= new AudioContext();
      const awake = context.resume();
      if (offset >= duration) offset = 0;
      start();
      if (!buffers[take]) play.setAttribute('aria-busy', 'true');
      await Promise.all([awake, load(take)]);
      play.removeAttribute('aria-busy');
      await load(1 - take);
    } catch {
      giveUp();
    }
  });
  buttons.forEach((button, index) => button.addEventListener('click', () => {
    take = index;
    buttons.forEach((b, i) => b.setAttribute('aria-pressed', i === index));
    path.setAttribute('d', shapes[index]);
    if (playing) {
      mix();
      load(index).catch(giveUp);
    }
  }));
  seek.addEventListener('input', () => {
    const wasPlaying = playing;
    stop(seek.valueAsNumber);
    if (wasPlaying && offset < duration) start();
  });
  window.addEventListener('pagehide', pause);
  if (takes.some(audio => audio.matches(':focus') || !audio.paused)) return;
  path.setAttribute('d', shapes[0]);
  draw();
  fallback.hidden = true;
  controls.hidden = false;
}

for (const figure of document.querySelectorAll('.listen')) {
  // The native players remain usable without Web Audio or if a file fails to load.
  if (window.AudioContext) compare(figure);
}
