//! Portable Carmen entry files and their local source dependencies.

use crate::errors::{AddSpan, CarmenError, ErrorSource, Position, Span};
use crate::lexer::TokenType;
use std::collections::{BTreeMap, HashMap};
use std::fmt;
use std::fs;
use std::io::{self, Read};
use std::path::{Path, PathBuf};

const MAX_EXPANDED_BYTES: usize = 16 * 1024 * 1024;
const MAX_INCLUDE_DEPTH: usize = 32;

#[derive(Clone, Copy, PartialEq, Eq)]
enum IncludeMode {
    Strict,
    Navigation,
}

#[derive(Debug)]
pub struct ProjectError {
    pub path: PathBuf,
    pub error: CarmenError,
}

impl fmt::Display for ProjectError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{}:{}: {}",
            self.path.display(),
            self.error.span.start,
            self.error.source
        )
    }
}

impl std::error::Error for ProjectError {}

struct SourceFile {
    path: PathBuf,
    text: String,
}

struct SourceLine {
    file: usize,
    line: usize,
    utf16_start: usize,
}

/// One source file in a project's include graph.
#[derive(Debug)]
pub struct ProjectOutlineFile {
    pub path: PathBuf,
    pub includes: Vec<ProjectOutlineInclude>,
    pub issue: Option<ProjectError>,
}

/// One include as written in its containing file, with a resolved target or diagnostic.
#[derive(Debug)]
pub struct ProjectOutlineInclude {
    pub reference: PathBuf,
    pub target: Result<PathBuf, ProjectError>,
}

/// A deterministic source snapshot with a mapping back to the entry and included files.
pub struct ProjectSource {
    pub source: String,
    files: Vec<SourceFile>,
    lines: Vec<SourceLine>,
}

pub struct ProjectDiagnostic<'a> {
    pub path: &'a Path,
    pub source: &'a str,
    pub error: CarmenError,
    pub in_entry: bool,
}

impl ProjectSource {
    /// Read and expand an entry from disk.
    ///
    /// # Errors
    /// Reports I/O, invalid include syntax, cycles and dependencies outside the entry folder.
    pub fn load(entry: &Path) -> Result<Self, ProjectError> {
        let source = read_source(entry, MAX_EXPANDED_BYTES)
            .map_err(|error| problem(entry, start(), error.to_string()))?;
        Self::expand(entry, source)
    }

    /// Expand the current editor text using its entry file as the dependency root.
    ///
    /// # Errors
    /// Reports I/O errors and invalid local include directives.
    pub fn expand(entry: &Path, source: String) -> Result<Self, ProjectError> {
        Self::expand_with_drafts(entry, source, &HashMap::new())
    }

    /// Expand an entry with unsaved text for canonically named included files.
    /// Paths still resolve against the on-disk project and obey the usual include rules.
    ///
    /// # Errors
    /// Reports invalid paths, include syntax and cycles.
    pub fn expand_with_drafts(
        entry: &Path,
        source: String,
        drafts: &HashMap<PathBuf, String>,
    ) -> Result<Self, ProjectError> {
        if source.len() > MAX_EXPANDED_BYTES {
            return Err(problem(
                entry,
                start(),
                "Project source exceeds 16 MiB".into(),
            ));
        }
        if !source.contains("include") {
            let mut project = Self::entry(entry, source);
            project.source = project.files[0].text.clone();
            return Ok(project);
        }
        let mut loader = Loader::new(entry, source, drafts)?;
        loader.file(0, IncludeMode::Strict)?;
        Ok(loader.expanded)
    }

    /// Keep the usual include order, origin map and path checks even when part
    /// of the draft is unavailable. Never use this partial source for execution.
    pub(crate) fn for_navigation(
        entry: &Path,
        source: String,
        drafts: &HashMap<PathBuf, String>,
    ) -> Option<Self> {
        let mut loader = Loader::new(entry, source, drafts).ok()?;
        loader.file(0, IncludeMode::Navigation).ok()?;
        Some(loader.expanded)
    }

    /// Discover nested includes without evaluating music. Missing or invalid links
    /// are retained so the other files can still be browsed.
    ///
    /// # Errors
    /// Reports an invalid entry path or root folder.
    pub fn outline(
        entry: &Path,
        source: String,
        drafts: &HashMap<PathBuf, String>,
    ) -> Result<Vec<ProjectOutlineFile>, ProjectError> {
        Self::outline_with_sources(entry, source, drafts, |_, _| {})
    }

    /// Discover includes and visit the same bounded source files used in the outline.
    pub fn outline_with_sources(
        entry: &Path,
        source: String,
        drafts: &HashMap<PathBuf, String>,
        mut visit: impl FnMut(&Path, &str),
    ) -> Result<Vec<ProjectOutlineFile>, ProjectError> {
        let mut loader = Loader::new(entry, source, drafts)?;
        let mut files = BTreeMap::new();
        loader.outline_file(0, &mut files);
        for file in &loader.expanded.files {
            visit(&file.path, &file.text);
        }
        Ok(files.into_values().collect())
    }

    fn entry(entry: &Path, text: String) -> Self {
        Self {
            source: String::new(),
            files: vec![SourceFile {
                path: entry.into(),
                text,
            }],
            lines: Vec::new(),
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn contains_file(&self, path: &Path) -> io::Result<bool> {
        let target = match path.canonicalize() {
            Ok(target) => target,
            Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(false),
            Err(err) => return Err(err),
        };
        #[cfg(unix)]
        let metadata = target.metadata()?;
        for file in &self.files {
            if file.path.canonicalize()? == target {
                return Ok(true);
            }
            #[cfg(unix)]
            {
                use std::os::unix::fs::MetadataExt;
                let source = file.path.metadata()?;
                if source.dev() == metadata.dev() && source.ino() == metadata.ino() {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    pub fn diagnose(&self, mut error: CarmenError) -> ProjectDiagnostic<'_> {
        let (path, source, line, in_entry) = self.line_origin(error.span.start.line);
        error.span.start.line = line;
        error.span.end.line = line;
        ProjectDiagnostic {
            path,
            source,
            error,
            in_entry,
        }
    }

    /// Resolve an expanded line to its file, original draft, line number and entry status.
    pub(crate) fn line_origin(&self, expanded_line: usize) -> (&Path, &str, usize, bool) {
        let (file, line) = self
            .lines
            .get(expanded_line.saturating_sub(1))
            .map(|origin| (origin.file, origin.line))
            .or_else(|| {
                self.lines
                    .last()
                    .map(|origin| (origin.file, origin.line + 1))
            })
            .unwrap_or((0, expanded_line));
        let original = &self.files[file];
        (&original.path, &original.text, line, file == 0)
    }

    /// Find the original file and UTF-16 line start for one line of expanded source.
    /// Returns whether the line belongs to the entry file.
    pub fn utf16_line_origin(&self, expanded_line: usize) -> Option<(&Path, usize, bool)> {
        let target = expanded_line.checked_sub(1)?;
        if self.lines.is_empty() {
            let entry = self.files.first()?;
            let mut utf16_start = 0;
            for (index, line) in entry.text.split_inclusive('\n').enumerate() {
                if index == target {
                    return Some((&entry.path, utf16_start, true));
                }
                utf16_start += line.encode_utf16().count();
            }
            return None;
        }
        let origin = self.lines.get(target)?;
        Some((
            &self.files[origin.file].path,
            origin.utf16_start,
            origin.file == 0,
        ))
    }
}

struct Loader<'a> {
    root: PathBuf,
    active: Vec<usize>,
    files: HashMap<PathBuf, usize>,
    drafts: &'a HashMap<PathBuf, String>,
    loaded_bytes: usize,
    remaining_expansion: usize,
    expanded: ProjectSource,
}

impl<'a> Loader<'a> {
    fn new(
        entry: &Path,
        source: String,
        drafts: &'a HashMap<PathBuf, String>,
    ) -> Result<Self, ProjectError> {
        let loaded_bytes = source.len();
        if loaded_bytes > MAX_EXPANDED_BYTES {
            return Err(problem(
                entry,
                start(),
                "Project source exceeds 16 MiB".into(),
            ));
        }
        let parent = entry
            .parent()
            .filter(|path| !path.as_os_str().is_empty())
            .unwrap_or(Path::new("."));
        let root = parent
            .canonicalize()
            .map_err(|error| problem(entry, start(), error.to_string()))?;
        let name = entry
            .file_name()
            .ok_or_else(|| problem(entry, start(), "Expected an entry filename".into()))?;
        let identity = entry.canonicalize().unwrap_or_else(|_| root.join(name));
        Ok(Self {
            root,
            active: Vec::new(),
            files: HashMap::from([(identity, 0)]),
            drafts,
            loaded_bytes,
            remaining_expansion: MAX_EXPANDED_BYTES,
            expanded: ProjectSource::entry(entry, source),
        })
    }

    fn outline_file(&mut self, index: usize, files: &mut BTreeMap<usize, ProjectOutlineFile>) {
        if files.contains_key(&index) {
            return;
        }
        let source = &self.expanded.files[index];
        let mut file = ProjectOutlineFile {
            path: source.path.clone(),
            includes: Vec::new(),
            issue: None,
        };
        self.active.push(index);
        match directives(&file.path, &source.text, IncludeMode::Strict) {
            Ok(includes) => {
                for (reference, span) in includes.into_values() {
                    let target = self.dependency(&file.path, &reference, span).map(|child| {
                        self.outline_file(child, files);
                        self.expanded.files[child].path.clone()
                    });
                    file.includes
                        .push(ProjectOutlineInclude { reference, target });
                }
            }
            Err(issue) => file.issue = Some(issue),
        }
        self.active.pop();
        files.insert(index, file);
    }

    fn file(&mut self, index: usize, mode: IncludeMode) -> Result<(), ProjectError> {
        let file = &self.expanded.files[index];
        // Include-only files still take work even when they produce no expanded text.
        self.remaining_expansion = self
            .remaining_expansion
            .checked_sub(file.text.len())
            .ok_or_else(|| {
                problem(
                    &file.path,
                    start(),
                    "Expanded project exceeds 16 MiB".into(),
                )
            })?;
        self.active.push(index);
        let text = file.text.clone();
        let path = file.path.clone();
        let includes = directives(&path, &text, mode)?;
        let mut utf16_start = 0;
        for (line_index, line) in text.split_inclusive('\n').enumerate() {
            let number = line_index + 1;
            if let Some((relative, span)) = includes.get(&number) {
                match self.dependency(&path, relative, *span) {
                    Ok(child) => self.file(child, mode)?,
                    Err(_) if mode == IncludeMode::Navigation => {}
                    Err(error) => return Err(error),
                }
            } else {
                let newline = self.active.len() > 1 && !line.ends_with('\n');
                if self.expanded.source.len() + line.len() + usize::from(newline)
                    > MAX_EXPANDED_BYTES
                {
                    return Err(problem(
                        &path,
                        start(),
                        "Expanded project exceeds 16 MiB".into(),
                    ));
                }
                self.expanded.lines.push(SourceLine {
                    file: index,
                    line: number,
                    utf16_start,
                });
                self.expanded.source.push_str(line);
                if newline {
                    self.expanded.source.push('\n');
                }
            }
            utf16_start += line.encode_utf16().count();
        }
        self.active.pop();
        Ok(())
    }

    fn dependency(
        &mut self,
        from: &Path,
        relative: &Path,
        span: Span,
    ) -> Result<usize, ProjectError> {
        if relative.is_absolute() || relative.as_os_str().is_empty() {
            return Err(problem(
                from,
                span,
                "Use a relative include filename".into(),
            ));
        }
        if self.active.len() >= MAX_INCLUDE_DEPTH {
            return Err(problem(
                from,
                span,
                "Includes are nested more than 32 levels".into(),
            ));
        }
        let directory = from.parent().unwrap_or(Path::new("."));
        let path = directory.join(relative).canonicalize().map_err(|error| {
            problem(
                from,
                span,
                format!("Cannot include '{}': {error}", relative.display()),
            )
        })?;
        if !path.starts_with(&self.root) {
            return Err(problem(
                from,
                span,
                format!(
                    "Include '{}' is outside the entry folder",
                    relative.display()
                ),
            ));
        }
        if let Some(&index) = self.files.get(&path) {
            if self.active.contains(&index) {
                return Err(problem(
                    from,
                    span,
                    format!("Include cycle through '{}'", relative.display()),
                ));
            }
            return Ok(index);
        }
        let unreadable = |error: std::io::Error| {
            problem(
                from,
                span,
                format!("Cannot include '{}': {error}", relative.display()),
            )
        };
        let metadata = fs::metadata(&path).map_err(unreadable)?;
        if !metadata.is_file() {
            return Err(problem(from, span, "Include a regular source file".into()));
        }
        let exceeds_limit = || problem(from, span, "Project source exceeds 16 MiB".into());
        let remaining = MAX_EXPANDED_BYTES - self.loaded_bytes;
        let text = if let Some(draft) = self.drafts.get(&path) {
            if draft.len() > remaining {
                return Err(exceeds_limit());
            }
            draft.clone()
        } else {
            if metadata.len() > remaining as u64 {
                return Err(exceeds_limit());
            }
            read_source(&path, remaining).map_err(unreadable)?
        };
        self.loaded_bytes += text.len();
        let index = self.expanded.files.len();
        self.expanded.files.push(SourceFile {
            path: path.clone(),
            text,
        });
        self.files.insert(path, index);
        Ok(index)
    }
}

fn directives(
    path: &Path,
    source: &str,
    mode: IncludeMode,
) -> Result<BTreeMap<usize, (PathBuf, Span)>, ProjectError> {
    if !source.contains("include") {
        return Ok(BTreeMap::new());
    }
    let tokens = match mode {
        IncludeMode::Strict => crate::tokenize(source).map_err(|error| ProjectError {
            path: path.into(),
            error,
        })?,
        IncludeMode::Navigation => crate::lexer::draft_tokens(source),
    };
    let tokens: Vec<_> = tokens
        .iter()
        .filter(|token| !matches!(token.token_type, TokenType::Comment(_) | TokenType::Eof))
        .collect();
    let mut depth = 0usize;
    let mut includes = BTreeMap::new();
    for (index, token) in tokens.iter().enumerate() {
        match &token.token_type {
            TokenType::LeftBrace | TokenType::LeftParen | TokenType::LeftBracket => depth += 1,
            TokenType::RightBrace | TokenType::RightParen | TokenType::RightBracket => {
                depth = depth.saturating_sub(1)
            }
            TokenType::Identifier(name) if name == "include" => {
                let Some(argument) = tokens.get(index + 1) else {
                    continue;
                };
                let TokenType::String(relative) = &argument.token_type else {
                    continue;
                };
                let line = token.span.start.line;
                let previous = index.checked_sub(1).and_then(|i| tokens.get(i));
                let end = tokens.get(index + 2);
                let following = tokens.get(index + 3);
                if depth != 0
                    || argument.span.end.line != line
                    || previous.is_some_and(|token| token.span.end.line == line)
                    || !end.is_some_and(|token| {
                        token.span.start.line == line && token.token_type == TokenType::Semicolon
                    })
                    || following.is_some_and(|token| token.span.start.line == line)
                {
                    if mode == IncludeMode::Navigation {
                        continue;
                    }
                    return Err(problem(
                        path,
                        token.span,
                        "Write each top-level include on its own line: include \"file.carmen\";"
                            .into(),
                    ));
                }
                includes.insert(line, (PathBuf::from(relative), token.span));
            }
            _ => {}
        }
    }
    Ok(includes)
}

fn start() -> Span {
    Span::single(Position::start())
}

fn read_source(path: &Path, limit: usize) -> io::Result<String> {
    let mut bytes = Vec::new();
    fs::File::open(path)?
        .take(limit as u64 + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() > limit {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "Project source exceeds 16 MiB",
        ));
    }
    String::from_utf8(bytes).map_err(|error| io::Error::new(io::ErrorKind::InvalidData, error))
}

fn problem(path: &Path, span: Span, message: String) -> ProjectError {
    ProjectError {
        path: path.into(),
        error: ErrorSource::Cli(message).with_span(span),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn expansion_counts_each_visit_to_include_only_source() {
        let entry = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/return-project/Return.carmen");
        let sections = entry
            .with_file_name("Material")
            .join("Sections.carmen")
            .canonicalize()
            .unwrap();
        let nested = "include \"Phrases.carmen\";".to_owned();
        let source = "include \"Material/Sections.carmen\";\n".repeat(2);
        let drafts = HashMap::from([
            (sections.clone(), nested.clone()),
            (sections.with_file_name("Phrases.carmen"), String::new()),
        ]);
        let budget = source.len() + nested.len();
        let mut loader = Loader::new(&entry, source, &drafts).unwrap();
        loader.remaining_expansion = budget;
        let error = loader.file(0, IncludeMode::Strict).unwrap_err();
        assert_eq!(error.path, sections);
        assert!(error.to_string().contains("Expanded project exceeds"));
        assert!(loader.expanded.source.is_empty());
    }

    #[test]
    fn outline_keeps_nested_links_and_reports_missing_and_cyclic_sources() {
        let entry = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/return-project/Return.carmen");
        let sections = entry
            .with_file_name("Material")
            .join("Sections.carmen")
            .canonicalize()
            .unwrap();
        let phrases = sections.with_file_name("Phrases.carmen");
        let source = fs::read_to_string(&entry).unwrap();
        let draft = fs::read_to_string(&phrases).unwrap().replace("b#4", "b4");
        let drafts = HashMap::from([(phrases.clone(), draft)]);
        let project = ProjectSource::expand_with_drafts(&entry, source.clone(), &drafts).unwrap();
        assert!(project.source.contains("[b4, d4, g4]"));
        assert!(fs::read_to_string(&phrases).unwrap().contains("b#4"));
        let files = ProjectSource::outline(
            &entry,
            source.clone() + "\ninclude \"Missing.carmen\";\n",
            &drafts,
        )
        .unwrap();
        assert_eq!(files[0].includes[0].target.as_ref().unwrap(), &sections);
        assert!(files[0].includes[1].target.is_err());
        assert_eq!(files[1].includes[0].target.as_ref().unwrap(), &phrases);
        let cycle = HashMap::from([(sections, "include \"../Return.carmen\";".into())]);
        let files = ProjectSource::outline(&entry, source, &cycle).unwrap();
        assert!(files[1].includes[0]
            .target
            .as_ref()
            .unwrap_err()
            .to_string()
            .contains("cycle"));
    }

    #[test]
    fn relative_dependencies_retain_locations_and_reject_cycles_and_escape() {
        let folder = std::env::temp_dir().join(format!("carmen-includes-{}", std::process::id()));
        let library = folder.join("material");
        fs::create_dir_all(&library).unwrap();
        let entry = folder.join("score.carmen");
        let harmony = library.join("theme.carmen");
        let outside = folder.with_extension("outside.carmen");
        fs::write(&entry, "include \"material/theme.carmen\";\ntheme;").unwrap();
        fs::write(&harmony, "// 🎼\nlet theme = 1/4 b#4;").unwrap();
        let compiled = ProjectSource::load(&entry).unwrap();
        assert_eq!(crate::run(&compiled.source).unwrap().to_string(), "1/4 b#4");
        fs::write(&harmony, "// 🎼\nlet theme = missing;").unwrap();
        let compiled = ProjectSource::load(&entry).unwrap();
        let mapped = compiled.diagnose(crate::run(&compiled.source).unwrap_err());
        assert_eq!(mapped.path.file_name().unwrap(), "theme.carmen");
        assert_eq!(mapped.error.span.start.line, 2);
        assert!(!mapped.in_entry);
        fs::write(&harmony, "include \"../score.carmen\";").unwrap();
        assert!(ProjectSource::load(&entry)
            .err()
            .unwrap()
            .to_string()
            .contains("cycle"));
        fs::write(&outside, "0;").unwrap();
        fs::write(
            &entry,
            format!(
                "include \"../{}\";",
                outside.file_name().unwrap().to_string_lossy()
            ),
        )
        .unwrap();
        assert!(ProjectSource::load(&entry)
            .err()
            .unwrap()
            .to_string()
            .contains("outside the entry folder"));
        fs::File::create(&entry)
            .unwrap()
            .set_len(MAX_EXPANDED_BYTES as u64 + 1)
            .unwrap();
        assert!(ProjectSource::load(&entry)
            .err()
            .unwrap()
            .to_string()
            .contains("Project source exceeds 16 MiB"));
        fs::remove_file(outside).unwrap();
        fs::remove_dir_all(folder).unwrap();
    }
}
