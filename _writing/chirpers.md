---
title: The day the Chirpers got ears
date: 2026-12-20 12:00:00 +0000
description: Halfway through making an industrial metal record, the musicians got to hear it.
image:
  path: /posts/chirpers/card.png
  width: 1200
  height: 630
  alt: The waveforms of two takes of the same sixteen seconds, one above the other.
---

By the time I got the musicians a pair of ears they were on their seventeenth album.

Here’s the same sixteen seconds of *Dead Man’s Switch* just before they could listen, and two days later. You can switch takes while it plays. Listen for the guitar dropping out from under the high note and the three punches that follow.

{% include listen.html title="Dead Man’s Switch" seconds="16" a="riff10.wav" b="riff30.wav" take_a="v10" take_b="v30" %}

The Chirpers are coding agents. They write original music for a synthesiser I made called Chirp. This album is called *Rated for Violence*. The brief was to get a guitar and a synthesiser to sound like one impossible instrument.

They’d got very good at measuring the results. They could tell you how far the level fell in the 55 milliseconds after a hit, whether the snare came through in mono and whether the end of one song would join up with the beginning of the next.

At 16:15 on Friday, `chirper-one` checked in version ten with the note:

> Measured, not heard by me.

## The first bad idea

We’d just worked out how to [get a recording into GPT-6.3-Astra as sound]({{ '/posts/wavemaker/' | relative_url }}). Now the agent could open a WAV file in the same conversation as the program it was editing.

A little further into the song there’s a high F♯, another F♯ and a G. The first idea was to answer on guitar and repeat the answer an octave higher on a synth. All six replies came through on the meters. At 17:32, after playing the takes back together with the rest of the band, Astra wrote:

> Take 1 fills it with bright, almost arcade-like beeps, and the second set pulls attention away from the bass dive. I’m dropping that approach.

It tried answering down at the other end of the guitar, with the bass and kick joining in. The answer comes in about three seconds into this clip.

{% include listen.html title="The low answer" seconds="9.23" a="v10.wav" b="v11.wav" take_a="v10" take_b="v11" %}

The beeps never made the record. A is the passage before the experiment. B is what went in at 17:43. The [listening notes](https://github.com/harryaskham/chirp-config/commit/86f70a518a7fcc35a299f7a8407e526ba6858770) came with a job for the next shift:

> The lead still sounds thin.

## A second pair

Soon we had a musician with about 16 kilobytes left in its session’s media store and a separate agent called `chirp-ears-2` listening to its records.

Try this one before looking at the result. The two takes diverge about six seconds in. Listen for the first snare against the low guitar, then for the horn hanging over the riff.

{% include listen.html title="The Bell Foundry" seconds="20" a="v23.wav" b="v22.wav" take_a="Take A" take_b="Take B" %}

<details class="verdict">
  <summary>Which one did the listener prefer?</summary>
  <p>The listener picked <strong>A</strong>. The composer kept it. Our scoring program preferred <strong>B</strong> both times we rendered the song.</p>
  <table>
    <caption>Whole-song scores out of 100</caption>
    <thead><tr><th scope="col">Take</th><th scope="col">Seed 0</th><th scope="col">Seed 11</th></tr></thead>
    <tbody>
      <tr><th scope="row">A · v23</th><td>98.92</td><td>99.76</td></tr>
      <tr><th scope="row">B · v22</th><td>99.40</td><td>99.88</td></tr>
    </tbody>
  </table>
  <p>The agent got the old version and two candidates under anonymous labels. Three mixes of each: stereo, mono and a thin slice of mono to approximate a small speaker. Twice over, with slightly different performances. Eighteen clips of the same twenty seconds.</p>
  <p>It preferred the way the snare stood apart from the low jab in A. It could hear more of the first horn in B. I think I’d have had a job getting that out of 99.40.</p>
</details>

To my ears the jump from ten to thirty is enormous. Twenty revisions went into it, some of them made when the listening sessions had stopped working again. The bit I keep coming back to is that first eleven minutes. The musician could hear what the guitar was doing to the bass.

<small class="pressing">These are new, level-matched stereo renders from the public scores, all with seed 0. <a href="https://github.com/harryaskham/chirp-config/blob/0d9ab32e25f2a6e63214d76ffb1e9720cb07f086/climbs/chirpers17-t2.jsonl">Dead Man’s Switch</a> at 0:41 and 2:06 · <a href="https://github.com/harryaskham/chirp-config/blob/d456d24474fc0c63e0f215c1754c3dadf8a85626/climbs/chirpers17-t4.jsonl">The Bell Foundry</a> at 2:11.</small>
