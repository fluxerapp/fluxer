// SPDX-License-Identifier: AGPL-3.0-or-later

#[derive(Default)]
pub struct FfmpegLinks {
    pub search: Vec<String>,
    pub libraries: Vec<String>,
    pub frameworks: Vec<String>,
    pub threads: bool,
}

impl FfmpegLinks {
    fn push_unique(list: &mut Vec<String>, value: &str) {
        if !list.iter().any(|known| known == value) {
            list.push(value.to_owned());
        }
    }

    pub fn read_libs(&mut self, libs: &str, package: &str) {
        let mut words = libs.split_whitespace();
        while let Some(word) = words.next() {
            if word == "-framework" {
                let framework = words
                    .next()
                    .unwrap_or_else(|| panic!("{package} ends after -framework"));
                Self::push_unique(&mut self.frameworks, framework);
            } else if word == "-pthread" {
                self.threads = true;
            } else if let Some(directory) = msvc_library_path(word) {
                Self::push_unique(&mut self.search, directory);
            } else if let Some((directory, library)) = msvc_library(word) {
                if let Some(directory) = directory {
                    Self::push_unique(&mut self.search, directory);
                }
                Self::push_unique(&mut self.libraries, library);
            } else if let Some(directory) = word.strip_prefix("-L") {
                Self::push_unique(&mut self.search, directory);
            } else if let Some(library) = word.strip_prefix("-l") {
                Self::push_unique(&mut self.libraries, library);
            }
        }
    }
}

fn strip_prefix_ignore_case<'a>(word: &'a str, prefix: &str) -> Option<&'a str> {
    let head = word.get(..prefix.len())?;
    head.eq_ignore_ascii_case(prefix)
        .then(|| &word[prefix.len()..])
}

fn msvc_library_path(word: &str) -> Option<&str> {
    ["-libpath:", "/libpath:"]
        .iter()
        .find_map(|prefix| strip_prefix_ignore_case(word, prefix))
}

fn msvc_library(word: &str) -> Option<(Option<&str>, &str)> {
    if word.starts_with(['-', '/']) {
        return None;
    }
    let stem_end = word.len().checked_sub(".lib".len())?;
    let extension = word.get(stem_end..)?;
    if !extension.eq_ignore_ascii_case(".lib") {
        return None;
    }
    let path = &word[..stem_end];
    let (directory, library) = match path.rfind(['/', '\\']) {
        Some(at) => (Some(&path[..at]), &path[at + 1..]),
        None => (None, path),
    };
    if library.is_empty() || directory.is_some_and(str::is_empty) {
        return None;
    }
    Some((directory, library))
}
