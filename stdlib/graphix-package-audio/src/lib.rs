#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]

mod assets;
mod clock;
mod custom;
mod effects;
mod engine;
mod playback;
mod ref_watch;
mod types;

use assets::{
    audio_amp_to_db, audio_db_to_amp, audio_decode, audio_duration, audio_from_pcm,
    audio_load, audio_sample_rate, audio_slice,
};
use clock::{ClockNode, ClockTicksNode, ClockTimeNode};
use custom::CustomEffectNode;
use engine::{MockRender, Open, SendNode, TrackNode};
use playback::{Play, Player};

#[cfg(test)]
mod test;

graphix_derive::defpackage! {
    builtins => [
        Open,
        TrackNode,
        SendNode,
        CustomEffectNode,
        ClockNode,
        ClockTimeNode,
        ClockTicksNode,
        audio_load,
        audio_decode,
        audio_from_pcm,
        audio_slice,
        audio_duration,
        audio_sample_rate,
        audio_db_to_amp,
        audio_amp_to_db,
        Play,
        Player,
        MockRender,
    ],
}
