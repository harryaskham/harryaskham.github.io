# Draw a recording's waveform while the site is built, so a page can show it
# without downloading the recording: {{ "/posts/chirpers/v10.wav" | waveform }}
# Each of the 200 characters is one bar; its place in SCALE is the bar's height,
# from 1 to 40. listen.js reads them with the same scale. PCM WAV only, 8 or 16
# bit; the first channel is drawn.
module Waveform
  BARS = 200
  SCALE = [*'0'..'9', *'a'..'z', *'A'..'E'].freeze
  Clip = Struct.new(:seconds, :bars)

  def self.read(path)
    data = ::File.binread(path)
    raise Jekyll::Errors::FatalException, "Not a WAV file: #{path}" unless data[0, 4] == 'RIFF' && data[8, 4] == 'WAVE'

    at = 12
    channels = rate = bits = pcm = nil
    while at + 8 <= data.bytesize
      name, size = data[at, 8].unpack('a4V')
      case name
      when 'fmt ' then _, channels, rate, _, _, bits = data[at + 8, 16].unpack('vvVVvv')
      when 'data' then pcm = data[at + 8, size]
      end
      at += 8 + size + (size & 1)
    end
    raise Jekyll::Errors::FatalException, "Only 8 or 16 bit PCM: #{path}" unless pcm && [8, 16].include?(bits)

    samples = bits == 8 ? pcm.unpack('C*').map { |s| (s - 128) * 256 } : pcm.unpack('s<*')
    frames = samples.length / channels
    bars = Array.new(BARS) do |i|
      from = i * frames / BARS
      to = (i + 1) * frames / BARS
      peak = 0
      (from * channels).step(to * channels - 1, channels) { |k| peak = [peak, samples[k].abs].max }
      # Quiet music still shows, and loud takes meet the edge.
      SCALE[[(peak / 32_768.0 * 72).round + 1, SCALE.length - 1].min]
    end
    Clip.new((frames.to_f / rate).round(3), bars.join)
  end

  def self.clip(path)
    @clips ||= {}
    @clips[[path, ::File.mtime(path)]] ||= read(path)
  end

  module Filters
    def waveform(url)
      Waveform.clip(waveform_source(url)).bars
    end

    def seconds(url)
      Waveform.clip(waveform_source(url)).seconds
    end

    private

    def waveform_source(url)
      ::File.join(@context.registers[:site].source, url)
    end
  end
end

Liquid::Template.register_filter(Waveform::Filters)
