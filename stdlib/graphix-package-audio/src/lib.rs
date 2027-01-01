#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]

mod assets;
mod engine;
mod playback;
mod types;

use assets::{
    audio_db, audio_decode, audio_duration, audio_from_pcm, audio_load,
    audio_sample_rate, audio_slice,
};
use engine::{MockRender, Open, TrackNode};
use playback::{Play, Player};

#[cfg(test)]
mod test;

graphix_derive::defpackage! {
    builtins => [
        Open,
        TrackNode,
        audio_load,
        audio_decode,
        audio_from_pcm,
        audio_slice,
        audio_duration,
        audio_sample_rate,
        audio_db,
        Play,
        Player,
        MockRender,
    ],
}
