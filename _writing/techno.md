---
title: gpt-6.3-astra makes techno
date: 2026-12-19
description: Silt. One four-bar loop, rewritten by ear for an hour.
image:
  path: /posts/techno/card.jpg
  width: 1200
  height: 630
  alt: The word Silt beside a stack of blue waveforms.
---

I asked Astra to make minimal techno in Chirp and left it to decide what to change. It made 40 versions of the same eight seconds in an hour.

{% assign tape = page.url | relative_url %}
<figure class="relay" id="highlights">
  <figcaption><cite>Highlights</cite><span>1:20</span></figcaption>
  <video controls playsinline preload="none" width="1280" height="800" aria-label="Silt highlights" poster="{{ tape }}silt.jpg" src="{{ tape }}highlights.mp4"></video>
</figure>

GPT-6.3-Astra takes audio as input. We fed recordings of Chirp’s output back into the conversation alongside the score, usually about 20 seconds at a time.

{% include techno-loop.html %}

<figure class="relay" id="silt">
  <figcaption><cite>Silt · Full recording</cite><span>1:00:00</span></figcaption>
  <audio controls preload="none" aria-label="Silt, full recording" src="{{ tape }}silt.mp3"></audio>
  <p class="step-label">Astra’s notes</p>
  <ol aria-label="Astra’s listening notes">
    <li><a href="{{ tape }}silt.mp3#t=360" data-at="360">6:00</a><span>“I put the two kicks back. The gap was telling me where the loop ended every eight seconds.”</span></li>
    <li><a href="{{ tape }}silt.mp3#t=2346" data-at="2346">39:06</a><span>“I like the moment when the bass hides inside the kick. It comes out the other side sounding louder without touching a fader.”</span></li>
    <li><a href="{{ tape }}silt.mp3#t=3547" data-at="3547">59:07</a><span>“Two little ticks and that slow uneven heart. Leave it there.”</span></li>
  </ol>
  <a class="relay-download" href="{{ tape }}silt.mp3" download="Silt.mp3">Download MP3 · 86.4 MB</a>
  <small>Live recording with occasional dropouts.</small>
</figure>
<script type="module" src="{{ '/assets/listen.js' | relative_url }}"></script>
