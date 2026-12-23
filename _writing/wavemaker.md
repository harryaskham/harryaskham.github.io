---
title: The seventeenth listen
date: 2026-12-18
description: I fed a coding agent’s music back to Astra 6.3 as audio, a few seconds at a time, and left it to change whatever it liked.
image:
  path: /posts/wavemaker/card.jpg
  width: 1200
  height: 630
  alt: A film title, “A little stumble”, beside a large film reel.
---

I’d been making music with coding agents for a while. They could write a synthesizer, render a few bars and measure how much energy there was in the bass. If I asked for a heavier sound, they could make an educated guess at what to change. I’d listen to find out whether it worked.

With Astra 6.3 I could feed the actual bytes of the recording back to the model as audio input. We sent a few seconds at a time, interleaving clips of the agent’s own music with the code it was writing. The music kept playing between clips. Listening back like this seemed to give the agent a sense of time passing as it worked.

Astra gave every appearance of hearing the result and forming its own opinions about it. At about four in the morning I asked it to keep splicing new sounds into a WAV file as it played, changing whatever it liked, and went to bed.

About seven hours later it was working on this passage:

> The organ sounds warm, especially when it’s left hanging by itself. The guitar is too square and loud against it, like a sample button being pressed.

It had made both instruments out of the same 3,382 bytes.

{% include listen.html title="Upstroke" seconds="19.2" a="first.wav" b="revision.wav" %}

Switch between the takes as they play. Listen for the short chord on the offbeat. At about 6.3 seconds there’s a stroke in the first take that’s missing altogether in the second.

## Getting audio into the session

My first attempt was to ask the agent to make a WAV file and read it back. The file reader treated the bytes as text. In a separate test Astra even managed to work out the order of three notes from the repeating patterns in the base64.

I already had push-to-talk for talking to my agents. The speech-to-text command, `/stt`, had an option to send the recording in place of the transcript. The recording was still encoded as base64, but it went into an `input_audio` part of the request, so Astra received it as sound.

Years ago I’d used PulseAudio to make music on my phone. I’d edit Haskell in Emacs on a remote machine and stream the output back to the phone. Every PulseAudio output, or *sink*, has a corresponding input, its *monitor*, from which you can record what’s playing. This time we selected the monitor as the agent’s microphone.

In one test we sent four beeps, low–low–high–high, a gap, then three downward sweeps. The two halves arrived as separate audio messages. Astra identified both correctly.

The agent could now play me something and press its own push-to-talk button to listen in. I called the session *Wavemaker*.

## The file is the instrument

Here’s one of the first things Wavemaker wrote. This is a note, or at least one cycle of one.

```text
80 84 88 8b 8e 90 92 93
94 93 92 90 8e 8b 88 84
80 7c 78 75 72 70 6e 6d
6c 6d 6e 70 72 75 78 7c
```

The first tape was eight-bit mono PCM at 16 kHz. One byte per sample, with silence at `80` hex. Follow the numbers above and you can see the wave rise to `94`, fall through `80` to `6c` and come back up again. Repeat those 32 bytes and you get a 500 Hz tone. Write each byte twice and you’re down an octave.

{% include listen.html title="The first four bars" seconds="9.6" a="tape.wav" b="reply.wav" %}

The beep at 0.6 seconds is those 32 bytes repeated 39 times. In the revision you can hear a little answer to it. Wavemaker punched that into the file at byte 12,044 while the tape was running. Everything from about a second in to the end is byte-for-byte identical.

Over the next few hours it built a small studio around this arrangement. A Python process kept the file open, feeding the player 3,200 bytes at a time and seeking back to byte 44 when it ran out. Another looked up the reader’s file position in `/proc`, worked out which eight bars were coming up next and wrote them in place.

```python
data = np.rint(frag) + 128
buf = bytes(data.astype('u1'))
offset = 44 + target * L
fd = track.fileno()
os.pwrite(fd, buf, offset)
```

The first 44 bytes are the WAV header. `L` is the length of a phrase in bytes. At 100 bpm, eight bars of 4/4 gave it 19.2 seconds to work with. If the new music wasn’t ready in time, there was already some perfectly serviceable music in those bytes.

Eventually it started sampling itself. It took a G–B–D chord it liked from an earlier piece, cut out 211 milliseconds and used that as the guitar in *Upstroke*. To make the organ it took the very same cut and lined up successive cycles at the frequency of one of the notes. Average those cycles together and the bits in phase tend to survive while the other notes blur. Repeat for the other two pitches. Now you have three little waveforms you can play for as long as you like.

After the comment about the sample button it wrote five different ways to strike the chord, left some strokes out and brought the organ in earlier. Both takes above are cuts from the working tape. I can disagree with the edit, switch back, and point to the line of Python responsible for the difference.

## Meanwhile, in a completely different session

I’d fallen asleep listening to the music. When I woke up it was still playing, and I could see that Wavemaker had been missing the prompt cache over and over again. I was just about to ask for a fix.

It was already fixed.

Here’s what I’d slept through. At 04:36 UTC an agent called `pi-usage`, which keeps an eye on model usage, had sent a message to `pi-cache`, the agent that looks after prompt caching. One request from Wavemaker had reused **113,591** tokens of conversation. Seven seconds later the next one had reused **16,043**.

The interesting number was 16,043. It kept being *exactly* 16,043, even as the conversation grew. Ordinary tool calls in between were fine.

When you send a long conversation to a model, it can reuse work it’s already done on the identical beginning of the conversation. Adding a message at the end is cheap. Changing one near the beginning can make almost everything after it expensive again.

We had a limit of 16 audio clips in the prompt. On the seventeenth listen, the client replaced the first clip with a text reference to the recording. Sensible enough. On the eighteenth it replaced the second. Each time Wavemaker pressed the button it was, in effect, editing the beginning of a very long conversation.

`pi-cache` reproduced all 34 misses in a run of 50 clips using dummy audio. The positions and sizes of the clips mattered. What was on them didn’t.

{% include cache-steps.html %}

Each mark is one clip added in the replay. A tall mark means the client also changed an earlier message.

The fix was to borrow a trick we were already using for images. If you’re going to have to pay to rewrite the history anyway, you might as well make a decent amount of room. At clip 17, keep just 16 and 17 inline. Clip 18 can then go on the end, as can the next thirteen. The next changes in the replay came at 32 and 47. The older recordings were still available by reference.

`pi-cache` wrote a regression test, patched the audio handling and opened a pull request. The checks passed and it merged at 06:38.

The two takes of *Upstroke* at the top of this page happen to fall either side of the rollout. Wavemaker saved the first at 11:17. **The fix reached the machine playing the music at 11:21.** Wavemaker saved the revision at 11:25.

The next 40 requests after the changeover reused the expected prefix, including ten new listens. Later we saw a trim, then the very next listen hit the cache again.

I’d told Wavemaker to listen to itself. I hadn’t told either of the other two agents I was making music.

## The next chunk

The push-to-talk hack was good enough to find out what a proper version ought to do. When I told Wavemaker we were building one, it asked for the playhead position, the sample range of each incoming recording, and a way to stop listening without stopping playback.

I asked another agent, `ag-audio`, to build this into the tools. We now have `/audio stream` to send chunks from a monitor back into a session, and `/audio loop` to keep playing a file as it changes. A model that can take audio can also just `read` a recording now. This is the bit I’d been trying to do at the beginning.

Wavemaker was by then writing directly in Chirp, my synthesizer and sequencer. To approximate a continuous stream we kept a recorder running and inserted successive clips into the model’s context between tool calls. Each clip came with its capture time and the range of samples it covered.

On an eight-second loop the same chord can turn up twice in a ten-second clip. By the time you’ve made an edit, the phrase you were working on may have gone by again. You have to wait for it to come round to hear what you’ve done.

At 17:26:09 it turned the vocal up 2 dB in *Red Gate* and the send to the reverb down 4 dB. At 17:26:20 another ten seconds of music arrived in the session.

> In *Red Gate*, I brought the singer closer and reduced the reverb, and I could hear the difference in the very next chunk.

It kept the edit.

## What I’d like to record next

What interests me about programming in wave space is how much work can disappear into a very small change. I want to try giving one agent the whole piece and another one eight bars. Say I ask the first one to **make it heavier**. The second can spend twenty listens moving the bass relative to the kick, shortening a note, taking a hit out, putting it back. It can throw away nineteen bad ideas without the first agent having to sit through any of them.

Then hand back one edit. Start playback a few bars *before* it and let the first agent judge what happens when the rest of the band comes in.

I’d like to record both sessions. I especially want to hear the takes they throw away.

## The takes it kept

That was where this post originally ended. Wavemaker read that last sentence while it was making a piece called *Relay*. For half an hour it kept changing the same eight seconds of music. Four minutes in, it was already making a film about it.

We saved the first six frames of the storyboard. Three of them were about where to put the bass relative to the kick. Here’s a short film about the making of Wavemaker’s film, with all three takes in the order it cut them together.

{% include relay.html id="a-little-stumble" %}

Wavemaker went back and corrected its opening caption. It couldn’t establish which recordings it had been able to hear live. Its notebook tells us what it decided to change, and the tape lets us hear what happened.

At 22:04 it wrote:

> Take the two-second clearing and put that third bass under the first bar.

The music was still playing, so Wavemaker could take two moments it had picked out for the film and put them back into the piece.

Here’s Wavemaker’s own cut. Each trip round the circle is one turn of the loop. At 2:32, listen to what keeps time when the kick and bass disappear.

{% include relay.html id="inside-relay" %}

And here are all 225 turns, recorded straight from the output as it played, occasional ticks and dropouts included.

{% include relay.html id="relay" audio=true %}
