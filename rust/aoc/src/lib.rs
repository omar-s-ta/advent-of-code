use std::{
    fs, io,
    path::{Path, PathBuf},
};

pub fn input_path(year: u16, day: u8) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../resources")
        .join(format!("year{year}/day{day:02}.txt"))
}

pub fn open_input(year: u16, day: u8) -> io::Result<fs::File> {
    fs::File::open(input_path(year, day))
}

pub fn read_input(year: u16, day: u8) -> io::Result<String> {
    fs::read_to_string(input_path(year, day))
}

#[macro_export]
macro_rules! days {
    ($($day:ident),+ $(,)?) => {
        $(mod $day;)+

        fn main() -> ::std::io::Result<()> {
            let arg = ::std::env::args().nth(1);
            let target = arg
                .as_deref()
                .and_then(|s| s.strip_prefix("day").or(Some(s)))
                .and_then(|s| s.parse::<u8>().ok());

            match target {
                $(
                    Some(d) if Some(d) == stringify!($day).strip_prefix("day").and_then(|s| s.parse::<u8>().ok()) => $day::run(),
                )+
                _ => Err(::std::io::Error::other(format!("usage: cargo run -- <day> (got {arg:?})"))),
            }
        }
    };
}
