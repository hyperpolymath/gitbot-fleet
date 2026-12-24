// SPDX-License-Identifier: MPL-2.0
// SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
//! Resolve local prose references without using generated basename fallbacks.
//!
//! The outcome is a value, not an `Option`: *absence* and *ambiguity* are
//! constructors of [`Resolution`], so a caller cannot report "the file does
//! not exist" for a name that matches several files, nor treat a code
//! identifier (`Module.member`) as a file. Only [`Resolution::Resolved`] is a
//! pass, and it is produced only when exactly one repository file satisfies
//! the reference; nothing is ever chosen by guessing.

use std::path::{Path, PathBuf};

/// What a prose reference denotes in a repository.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Resolution {
    /// Exactly one repository file satisfies the reference.
    Resolved(PathBuf),
    /// A bare file name that matches several repository files. None is
    /// chosen: the reference needs a qualified path. Candidates are
    /// repository-relative and sorted, so the report is reproducible.
    Ambiguous(Vec<PathBuf>),
    /// Written as a file path, but no repository file satisfies it.
    Missing,
    /// Not a file path at all: a code identifier such as `Module.member`
    /// or a version such as `Q2.x`, whose "extension" is not a file type.
    NotAFileReference,
}

/// Lowercase file extensions that make a prose token a file reference. The
/// reference patterns accept any `.[a-z]+` suffix, so without this list every
/// dotted identifier (`IsMediator.coherent`) would be reported as a missing
/// file. The list is deliberately broad: an unlisted extension is not flagged
/// rather than mis-flagged, and `extension_list_is_lowercase_alphabetic` keeps
/// each entry matchable by those patterns. `a2ml` is absent on purpose: the
/// format is retired estate-wide and CLM-006 suggests creating a missing file,
/// which must never recommend one.
#[rustfmt::skip] // keeps the categories on their own lines
const FILE_EXTENSIONS: &[&str] = &[
    // documentation and prose
    "adoc", "asciidoc", "md", "markdown", "rst", "txt", "tex", "bib", "pdf", "org",
    // proof assistants and functional languages
    "agda", "lagda", "idr", "ipkg", "lean", "v", "thy", "ml", "mli", "hs", "lhs", "res", "resi",
    "scm", "rkt", "lisp", "el", "clj", "ex", "exs", "erl", "elm", "nix", "dhall",
    // systems and application languages
    "rs", "c", "h", "cpp", "hpp", "cc", "go", "zig", "java", "kt", "swift", "cs", "py", "rb",
    "php", "pl", "lua", "jl", "r", "js", "mjs", "cjs", "ts", "tsx", "jsx", "wasm", "wat",
    // configuration, data and build
    "toml", "json", "jsonl", "yml", "yaml", "ncl", "deed", "ini", "cfg", "conf", "env",
    "lock", "mk", "cmake", "gradle", "xml", "csv", "tsv", "sql", "proto", "cff", "in", "tmpl",
    // shell and scripts
    "sh", "bash", "zsh", "fish", "bat",
    // web, images, archives
    "html", "css", "scss", "svg", "png", "jpg", "jpeg", "gif", "ico", "zip", "tar", "gz", "tgz",
];

fn has_file_extension(reference: &str) -> bool {
    Path::new(reference)
        .extension()
        .and_then(|e| e.to_str())
        .is_some_and(|e| FILE_EXTENSIONS.contains(&e))
}

const GENERATED_DIRS: &[&str] = &[
    ".git",
    "target",
    "node_modules",
    "build",
    "_build",
    "_site",
    ".ddraig-ssg",
    ".echo-proof-tools",
    ".echo-standards-references",
    "vendor",
    "deps",
];

fn local_file(root: &Path, candidate: &Path) -> Option<PathBuf> {
    let resolved = candidate.canonicalize().ok()?;
    (resolved.starts_with(root) && resolved.is_file()).then_some(resolved)
}

/// `Some(file name)` when `path` is a `workflows/<name>.yml` reference, or a
/// bare `*.yml`/`*.yaml` name written in workflow prose (`in_workflow_context`).
/// A bare YAML name with no workflow context gets no `.github/workflows/`
/// fallback: it could be any config file, and must resolve normally.
fn workflow_file_name(path: &Path, in_workflow_context: bool) -> Option<&std::ffi::OsStr> {
    let name = path.file_name()?;
    let is_yaml = path.extension().is_some_and(|e| e == "yml" || e == "yaml");
    let parts: Vec<_> = path.components().collect();
    let qualified_ok = (parts.len() == 1 && in_workflow_context)
        || (parts.len() == 2 && parts[0].as_os_str() == "workflows");
    (is_yaml && qualified_ok).then_some(name)
}

/// Prose can name a document-relative path, a repository-relative path, or an
/// unanchored module basename. The last form is accepted only when unique.
/// This resolves a file's identity; it does not verify its contents or claims.
///
/// `context` is the prose line the reference sits on; it only decides whether a
/// bare YAML name is a workflow reference.
pub(super) fn resolve_reference(
    repo: &Path,
    document: &Path,
    reference: &str,
    context: &str,
) -> Resolution {
    if !has_file_extension(reference) {
        return Resolution::NotAFileReference;
    }
    let Ok(root) = repo.canonicalize() else {
        return Resolution::Missing;
    };
    let path = Path::new(reference);
    if path.is_absolute() {
        return Resolution::Missing;
    }
    if let Some(parent) = document.parent() {
        if let Some(found) = local_file(&root, &parent.join(path)) {
            return Resolution::Resolved(found);
        }
    }
    if let Some(found) = local_file(&root, &root.join(path)) {
        return Resolution::Resolved(found);
    }
    // A workflow is named by its file name in prose (`estate-rules.yml`, or
    // `workflows/estate-rules.yml`) but lives under .github/workflows/. Look
    // there first, so the reference resolves even when the same basename also
    // exists elsewhere (which would make the basename search ambiguous).
    let workflow_prose = context.to_ascii_lowercase().contains("workflow");
    if let Some(name) = workflow_file_name(path, workflow_prose) {
        if let Some(found) = local_file(&root, &root.join(".github/workflows").join(name)) {
            return Resolution::Resolved(found);
        }
    }
    // A qualified missing path must not be "repaired" by a same-named file
    // elsewhere. Nor may generated output stand in for a source module.
    if path.components().count() != 1 {
        return Resolution::Missing;
    }
    let Some(name) = path.file_name() else {
        return Resolution::Missing;
    };
    // A bare YAML name that is not workflow prose is not a workflow reference,
    // so the basename search must not be satisfied by a workflow file either.
    let skip_workflows = workflow_file_name(path, true).is_some() && !workflow_prose;
    let workflows_dir = root.join(".github/workflows");
    let mut pending = vec![root.clone()];
    let mut matches: Vec<PathBuf> = Vec::new();
    while let Some(directory) = pending.pop() {
        let Ok(entries) = std::fs::read_dir(directory) else {
            return Resolution::Missing;
        };
        for entry in entries {
            let Ok(entry) = entry else {
                return Resolution::Missing;
            };
            let Ok(kind) = entry.file_type() else {
                return Resolution::Missing;
            };
            if kind.is_dir() {
                if !GENERATED_DIRS
                    .iter()
                    .any(|excluded| entry.file_name() == *excluded)
                    && !(skip_workflows && entry.path() == workflows_dir)
                {
                    pending.push(entry.path());
                }
            } else if kind.is_file() && entry.file_name() == name {
                let Some(candidate) = local_file(&root, &entry.path()) else {
                    return Resolution::Missing;
                };
                matches.push(candidate);
            }
        }
    }
    match matches.len() {
        0 => Resolution::Missing,
        1 => Resolution::Resolved(matches.remove(0)),
        // Ambiguous basenames still need an explicit path; say which files.
        _ => {
            let mut relative: Vec<PathBuf> = matches
                .into_iter()
                .map(|m| m.strip_prefix(&root).map(Path::to_path_buf).unwrap_or(m))
                .collect();
            relative.sort();
            Resolution::Ambiguous(relative)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    static NEXT: AtomicUsize = AtomicUsize::new(0);

    struct Scratch(PathBuf);
    impl Scratch {
        fn new() -> Self {
            let path = std::env::temp_dir().join(format!(
                "finishing-reference-{}-{}",
                std::process::id(),
                NEXT.fetch_add(1, Ordering::Relaxed)
            ));
            std::fs::create_dir_all(&path).unwrap();
            Self(path)
        }
        fn file(&self, path: &str) -> PathBuf {
            let path = self.0.join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, "source fixture").unwrap();
            path
        }
        fn resolves(&self, document: &str, reference: &str) -> bool {
            self.resolves_in(document, reference, "")
        }
        fn resolves_in(&self, document: &str, reference: &str, context: &str) -> bool {
            matches!(
                self.resolution(document, reference, context),
                Resolution::Resolved(_)
            )
        }
        fn resolution(&self, document: &str, reference: &str, context: &str) -> Resolution {
            resolve_reference(&self.0, &self.0.join(document), reference, context)
        }
    }
    impl Drop for Scratch {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn accepts_document_relative_and_repository_relative_paths() {
        let s = Scratch::new();
        s.file("docs/theory/Example.agda");
        s.file("proofs/agda/Echo.agda");
        assert!(s.resolves("docs/theory/note.adoc", "Example.agda"));
        assert!(s.resolves("docs/theory/note.adoc", "../../proofs/agda/Echo.agda"));
        assert!(s.resolves("docs/theory/note.adoc", "proofs/agda/Echo.agda"));
    }

    #[test]
    fn accepts_only_unique_unqualified_module_names() {
        let s = Scratch::new();
        s.file("proofs/agda/Echo.agda");
        assert!(s.resolves("docs/note.adoc", "Echo.agda"));
        s.file("examples/Echo.agda");
        assert!(!s.resolves("docs/note.adoc", "Echo.agda"));
    }

    #[test]
    fn workflow_names_resolve_under_dot_github_workflows() {
        let s = Scratch::new();
        s.file(".github/workflows/estate-rules.yml");
        let ctx = "the estate-rules.yml workflow runs the gate";
        assert!(s.resolves_in("docs/note.adoc", "estate-rules.yml", ctx));
        assert!(s.resolves("docs/note.adoc", "workflows/estate-rules.yml"));
        assert!(s.resolves("docs/note.adoc", ".github/workflows/estate-rules.yml"));
        // Ambiguous basenames elsewhere do not defeat the workflow directory.
        s.file("tools/estate-rules.yml");
        assert!(s.resolves_in("docs/note.adoc", "estate-rules.yml", ctx));
    }

    #[test]
    fn a_bare_yml_name_without_workflow_context_does_not_fall_back_to_workflows() {
        let s = Scratch::new();
        s.file(".github/workflows/config.yml");
        // Not a workflow reference: a missing config file is not satisfied by an
        // unrelated workflow of the same name.
        assert!(!s.resolves("docs/note.adoc", "config.yml"));
        assert!(!s.resolves_in(
            "docs/note.adoc",
            "config.yml",
            "see config.yml for settings"
        ));
        // Normal resolution still works for a real, unique file.
        s.file("conf/real.yml");
        assert!(s.resolves("docs/note.adoc", "real.yml"));
    }

    #[test]
    fn a_workflow_name_with_no_such_workflow_is_still_unresolved() {
        let s = Scratch::new();
        s.file(".github/workflows/other.yml");
        assert!(!s.resolves("docs/note.adoc", "estate-rules.yml"));
        assert!(!s.resolves("docs/note.adoc", "workflows/estate-rules.yml"));
    }

    #[test]
    fn a_missing_qualified_path_is_not_satisfied_by_another_basename() {
        let s = Scratch::new();
        s.file("proofs/agda/Echo.agda");
        assert!(!s.resolves("docs/note.adoc", "missing/Echo.agda"));
        assert!(!s.resolves("docs/note.adoc", "NeverExisted.agda"));
    }

    #[test]
    fn build_output_and_directories_do_not_satisfy_basename_references() {
        let s = Scratch::new();
        s.file("build/generated/Echo.agda");
        std::fs::create_dir_all(s.0.join("proofs/Echo.agda")).unwrap();
        assert!(!s.resolves("docs/note.adoc", "Echo.agda"));
    }

    #[test]
    fn absolute_and_outside_paths_do_not_count_as_repository_files() {
        let s = Scratch::new();
        let outside = Scratch::new();
        let file = outside.file("outside.agda");
        assert!(!s.resolves("docs/note.adoc", file.to_str().unwrap()));
        let parent_ref = format!(
            "../{}/outside.agda",
            outside.0.file_name().unwrap().to_str().unwrap()
        );
        assert!(!s.resolves("note.adoc", &parent_ref));
    }

    // --- Typed outcomes: absence, ambiguity and non-references are distinct. ---

    #[test]
    fn an_ambiguous_bare_name_is_ambiguous_not_missing_and_lists_every_candidate() {
        let s = Scratch::new();
        s.file("proofs/agda/Smoke.agda");
        s.file("tutorial/one/Smoke.agda");
        s.file("tutorial/two/Smoke.agda");
        assert_eq!(
            s.resolution("docs/note.adoc", "Smoke.agda", ""),
            Resolution::Ambiguous(vec![
                PathBuf::from("proofs/agda/Smoke.agda"),
                PathBuf::from("tutorial/one/Smoke.agda"),
                PathBuf::from("tutorial/two/Smoke.agda"),
            ])
        );
    }

    #[test]
    fn a_document_next_to_one_of_the_candidates_is_not_ambiguous() {
        // Document-relative resolution is the reader's own context, not a guess.
        let s = Scratch::new();
        s.file("proofs/agda/Smoke.agda");
        let sibling = s.file("tutorial/one/Smoke.agda");
        s.file("tutorial/two/Smoke.agda");
        assert_eq!(
            s.resolution("tutorial/one/README.adoc", "Smoke.agda", ""),
            Resolution::Resolved(sibling.canonicalize().unwrap())
        );
        // A document with no sibling gets no such preference.
        assert!(matches!(
            s.resolution("docs/note.adoc", "Smoke.agda", ""),
            Resolution::Ambiguous(_)
        ));
    }

    #[test]
    fn a_qualified_path_is_missing_never_ambiguous_even_when_its_basename_is_common() {
        let s = Scratch::new();
        s.file("proofs/agda/characteristic/All.agda");
        s.file("proofs/agda/All.agda");
        // `characteristic/All.agda` names a path that does not exist from the
        // document or the root; it must not be repaired by either `All.agda`.
        assert_eq!(
            s.resolution("docs/note.adoc", "characteristic/All.agda", ""),
            Resolution::Missing
        );
    }

    #[test]
    fn generated_copies_do_not_make_a_unique_source_ambiguous() {
        let s = Scratch::new();
        let source = s.file("proofs/Echo.agda");
        s.file("build/generated/Echo.agda");
        s.file("node_modules/pkg/Echo.agda");
        assert_eq!(
            s.resolution("docs/note.adoc", "Echo.agda", ""),
            Resolution::Resolved(source.canonicalize().unwrap())
        );
    }

    #[test]
    fn a_full_path_into_a_generated_directory_still_resolves() {
        // Generated directories are skipped only when searching for a bare
        // name; a path written out to an existing file there is a precise
        // claim and resolves.
        let s = Scratch::new();
        let generated = s.file("target/report/out.md");
        assert_eq!(
            s.resolution("docs/note.adoc", "target/report/out.md", ""),
            Resolution::Resolved(generated.canonicalize().unwrap())
        );
        // The bare name does not reach into the generated directory.
        assert_eq!(
            s.resolution("docs/note.adoc", "out.md", ""),
            Resolution::Missing
        );
    }

    #[test]
    fn code_identifiers_are_not_file_references() {
        let s = Scratch::new();
        // Even a file with the identifier's name does not make it a file
        // reference: `.coherent` is not a file type.
        s.file("src/IsMediator.coherent");
        for identifier in [
            "IsMediator.coherent",
            "EchoAbstractionBarrier.sigma",
            "Q2.x",
            "Module.member",
        ] {
            assert_eq!(
                s.resolution("docs/note.adoc", identifier, ""),
                Resolution::NotAFileReference,
                "{identifier}"
            );
        }
    }

    #[test]
    fn a_missing_file_with_a_real_extension_is_still_missing() {
        // The gate decides both ways: dropping identifiers must not drop
        // genuine broken references.
        let s = Scratch::new();
        for reference in ["Nope.agda", "docs/gone.adoc", "gone.md", "missing/run.sh"] {
            assert_eq!(
                s.resolution("docs/note.adoc", reference, ""),
                Resolution::Missing,
                "{reference}"
            );
        }
    }

    #[test]
    fn extension_list_is_lowercase_alphabetic() {
        // The reference patterns only capture `.[a-z]+`; anything else in the
        // list could never match and would be dead weight.
        for ext in FILE_EXTENSIONS {
            assert!(
                !ext.is_empty() && ext.chars().all(|c| c.is_ascii_lowercase()),
                "{ext}"
            );
        }
    }
}
