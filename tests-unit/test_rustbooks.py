"""Tests for rustbooks: mdBook HTML -> devdocs.el document."""

import html as htmllib
import re
import urllib.parse

import pytest

from helpers import get_bin_path, import_script

rb = import_script(get_bin_path("rustbooks"))

TOC = """<html><body><ol class="chapter">
<li class="chapter-item "><span class="chapter-link-wrapper">
  <a href="index.html" target="_parent">Introduction</a></span></li>
<li class="chapter-item "><span class="chapter-link-wrapper">
  <a href="hello.html" target="_parent"><strong aria-hidden="true">1.</strong> Hello World</a>
  <a class="chapter-fold-toggle"><div>❱</div></a></span>
  <ol class="section">
  <li class="chapter-item "><span class="chapter-link-wrapper">
    <a href="hello/print.html" target="_parent"><strong aria-hidden="true">1.1.</strong> Formatted print</a></span></li>
  </ol></li>
<li class="chapter-item "><span class="chapter-link-wrapper">
  <div><strong aria-hidden="true">2.</strong> Draft chapter</div></span></li>
<li class="chapter-item "><span class="chapter-link-wrapper">
  <a href="types.html" target="_parent"><strong aria-hidden="true">10.</strong> Types &amp; more</a></span></li>
</ol></body></html>"""


def page(body, title="Introduction - Example Book"):
    return (f"<html><head><title>{title}</title></head><body>"
            f'<nav>sidebar</nav><main>{body}</main>'
            f'<nav class="nav-wrapper">next</nav></body></html>')


@pytest.fixture
def docs(tmp_path, monkeypatch):
    root = tmp_path / "html"
    book = root / "example"
    (book / "hello").mkdir(parents=True)
    (book / "toc.html").write_text(TOC)
    (book / "index.html").write_text(page("<h1>Intro</h1>"))
    (book / "hello.html").write_text(page(
        '<p>See <a href="hello/print.html#fmt">print</a>, '
        '<a href="missing.html">a page not in the TOC</a> and '
        '<a href="../std/index.html">std</a>.</p>'
        '<img src="logo.png">'))
    (book / "logo.png").write_bytes(b"\x89PNG")
    (book / "hello" / "print.html").write_text(page(
        '<p><a href="../types.html">types</a> '
        '<a href="#here">here</a> '
        '<a href="https://example.com/x">web</a> '
        '<a href="https://doc.rust-lang.org/nightly/example/types.html#t">own</a> '
        '<a href="https://doc.rust-lang.org/example/gone.html">own, not a chapter</a> '
        '<a href="https://doc.rust-lang.org/other/types.html">other book</a></p>'
        '<pre class="playground"><code class="language-rust editable">'
        '<span class="boring">#![allow(unused)]\n</span>fn main() {}'
        '</code></pre>'))
    (book / "types.html").write_text(page("<p>Types</p>"))
    devdocs = tmp_path / "devdocs"
    monkeypatch.setenv("RUST_DOCS_DIR", str(root))
    monkeypatch.setenv("RUST_DOCS_VERSION", "1.2.3")
    monkeypatch.setattr(rb, "DEVDOCS_DIR", devdocs)
    return root, devdocs


def read_page(devdocs, slug, path):
    name = urllib.parse.quote(path + ".html", safe="")
    return (devdocs / slug / name).read_text()


class TestToc:
    def test_chapters_in_order_with_numbers(self, docs):
        root, _ = docs
        assert rb.read_toc(root / "example") == [
            ("", "Introduction", "index"),
            ("1.", "Hello World", "hello"),
            ("1.1.", "Formatted print", "hello/print"),
            ("10.", "Types & more", "types"),
        ]

    @pytest.mark.parametrize("number, title, name", [
        ("1.", "Hello", "01. Hello"),
        ("1.2.", "Print", "01.02. Print"),
        ("12.2.1.", "Deep", "12.02.01. Deep"),
        ("", "Introduction", "Introduction"),
    ])
    def test_entry_names_sort_in_reading_order(self, number, title, name):
        assert rb.entry_name(number, title) == name

    def test_slugs(self):
        assert rb.slug_for("book") == "rust-book"
        assert rb.slug_for("rust-by-example") == "rust-by-example"
        assert rb.slug_for("nomicon") == "rust-nomicon"


class TestBuild:
    def test_document_files(self, docs):
        root, devdocs = docs
        rb.cmd_install(["example"])
        doc = devdocs / "rust-example"
        index = (doc / "index").read_text()
        assert index.startswith(
            '((pages . ["index" "hello" "hello/print" "types"])')
        assert '((name . "01.01. Formatted print") (path . "hello/print") ' \
               '(type . "Hello World"))' in index
        meta = (doc / "metadata").read_text()
        assert meta.startswith('(1 . ((name . "Example Book")')
        assert '(release . "1.2.3")' in meta
        assert rb.installed("rust-example")

    def test_page_keeps_only_main(self, docs):
        _, devdocs = docs
        rb.cmd_install(["example"])
        html = read_page(devdocs, "rust-example", "index")
        assert html == "<h1>Intro</h1>\n"

    def test_links(self, docs):
        _, devdocs = docs
        rb.cmd_install(["example"])
        html = read_page(devdocs, "rust-example", "hello")
        assert 'href="hello/print#fmt"' in html
        # Not a chapter, or outside the book: the web copy.
        assert ('href="https://doc.rust-lang.org/stable/example/missing.html"'
                in html)
        assert 'href="https://doc.rust-lang.org/stable/std/index.html"' in html
        assert 'src="data:image/png;base64,iVBORw=="' in html
        html = read_page(devdocs, "rust-example", "hello/print")
        assert 'href="../types"' in html
        assert 'href="#here"' in html
        assert 'href="https://example.com/x"' in html
        assert 'href="../types#t"' in html
        assert 'href="https://doc.rust-lang.org/example/gone.html"' in html
        assert 'href="https://doc.rust-lang.org/other/types.html"' in html

    def test_code_block(self, docs):
        _, devdocs = docs
        rb.cmd_install(["example"])
        html = read_page(devdocs, "rust-example", "hello/print")
        # The hidden line is not shown, but the whole example is kept.
        assert ('<pre class="playground" data-full="#![allow(unused)]&#10;'
                'fn main() {}" data-language="rust">') in html
        assert '<code class="language-rust">fn main() {}</code>' in html

    def test_hidden_lines_kept_aside(self):
        page = (
            '<main><pre><code class="language-rust">'
            '<span class="boring">fn main() {\n</span>'
            '    let v: Vec&lt;&amp;str&gt; = vec!["a"];\n'
            '<span class="boring">\tdrop(v);\n</span>'
            '<span class="boring">}</span></code></pre>'
            '<pre><code class="language-rust">let plain = 1;</code></pre></main>')
        html = rb.convert_page(page, "p", None, {"p"}, "https://example.com/")
        full = re.search(r'data-full="([^"]*)"', html).group(1)
        # One line, so a text search over the file keeps its line numbers.
        assert "\n" not in full
        assert htmllib.unescape(full) == (
            'fn main() {\n    let v: Vec<&str> = vec!["a"];\n\tdrop(v);\n}')
        assert ('<code class="language-rust">'
                '    let v: Vec&lt;&amp;str&gt; = vec!["a"];\n</code>') in html
        # An example with nothing hidden is left as it was.
        assert html.count("data-full") == 1
        assert ('<pre data-language="rust"><code class="language-rust">'
                'let plain = 1;</code></pre>') in html

    def test_reinstall_replaces(self, docs):
        root, devdocs = docs
        rb.cmd_install(["example"])
        (root / "example" / "types.html").write_text(page("<p>New</p>"))
        rb.cmd_install(["example"])
        assert read_page(devdocs, "rust-example", "types") == "<p>New</p>\n"
        assert [p.name for p in devdocs.iterdir()] == ["rust-example"]

    def test_unknown_book(self, docs):
        with pytest.raises(SystemExit):
            rb.cmd_install(["nope"])


class TestRemove:
    def test_removes_own_document(self, docs):
        _, devdocs = docs
        rb.cmd_install(["example"])
        rb.cmd_remove(["example"])
        assert not (devdocs / "rust-example").exists()

    def test_leaves_devdocs_io_document(self, docs):
        _, devdocs = docs
        other = devdocs / "rust-example"
        other.mkdir(parents=True)
        (other / "metadata").write_text('(1 (name . "Rust") (slug . "rust"))')
        rb.cmd_remove(["example"])
        assert other.exists()


class TestElisp:
    def test_escaping(self):
        assert rb.elisp('a "q" \\ b') == '"a \\"q\\" \\\\ b"'
        assert rb.elisp(("a", 1)) == '["a" 1]'
        assert rb.elisp({"k": {"j": "v"}}) == '((k . ((j . "v"))))'


class TestGitBooks:
    """GitHub books: clone, plugin-free mdbook build, convert."""

    @pytest.fixture
    def repo(self, tmp_path, monkeypatch):
        import subprocess
        repo = tmp_path / "repo"
        (repo / "text").mkdir(parents=True)
        (repo / "book.toml").write_text(
            '[book]\ntitle = "Git Book"\nsrc = "text"\nlanguage = "en"\n\n'
            '[preprocessor.gettext]\nafter = ["links"]\n\n'
            '[output.html]\ngit-repository-url = "x"\n\n'
            '[output.pandoc]\n')
        (repo / "LICENSE").write_text("MIT License\n\nCopyright ...\n")
        (repo / "text" / "SUMMARY.md").write_text("- [Intro](intro.md)\n")
        env = {"GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t",
               "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@t",
               "PATH": "/usr/bin:/bin", "HOME": str(tmp_path)}
        for cmd in (["init", "-q"], ["add", "."], ["commit", "-qm", "init"]):
            subprocess.run(["git", *cmd], cwd=repo, env=env, check=True)

        # A stand-in mdbook: record the book.toml it was given and "build"
        # a one-chapter book into the -d directory.
        html = tmp_path / "html"
        html.mkdir()
        (html / "toc.html").write_text(
            '<ol class="chapter"><li class="chapter-item">'
            '<a href="intro.html"><strong>1.</strong> Intro</a></li></ol>')
        (html / "intro.html").write_text(
            "<html><head><title>Intro - Git Book</title></head><body>"
            '<main><p><a href="https://example.org/ex/intro.html#a">self</a> '
            '<a href="other.html">other</a></p></main></body></html>')
        (html / "index.html").write_text((html / "intro.html").read_text())
        bindir = tmp_path / "bin"
        bindir.mkdir()
        (bindir / "mdbook").write_text(
            f'#!/bin/sh\ncp "$2/book.toml" {tmp_path}/seen.toml\n'
            f'cp -r {html} "$4"\n')
        (bindir / "mdbook").chmod(0o755)
        monkeypatch.setenv("PATH", f"{bindir}:/usr/bin:/bin")
        monkeypatch.setenv("GIT_CONFIG_GLOBAL", "/dev/null")
        monkeypatch.setattr(rb, "CACHE_DIR", tmp_path / "cache")
        monkeypatch.setattr(rb, "DEVDOCS_DIR", tmp_path / "devdocs")
        monkeypatch.setattr(rb, "GIT_BOOKS", {
            "git-book": (str(repo), "https://example.org/ex/")})
        return tmp_path

    def test_install(self, repo):
        name, count = rb.install_git_book("git-book")
        assert (name, count) == ("Git Book", 1)
        doc = repo / "devdocs" / "rust-git-book"
        html = (doc / "intro.html").read_text()
        assert 'href="intro#a"' in html  # own web address -> internal
        assert 'href="https://example.org/ex/other.html"' in html
        meta = (doc / "metadata").read_text()
        assert "(MIT License)" in meta
        assert rb.installed("rust-git-book")
        # The build directory is cleaned up; the clone stays for updates.
        assert [p.name for p in (repo / "cache").iterdir()] == ["git-book"]

    def test_build_uses_only_builtins(self, repo):
        rb.install_git_book("git-book")
        seen = (repo / "seen.toml").read_text()
        assert 'title = "Git Book"' in seen
        assert f'src = "{repo / "cache" / "git-book" / "text"}"' in seen
        assert 'language = "en"' in seen
        assert "create-missing = false" in seen
        assert "preprocessor" not in seen and "pandoc" not in seen

    def test_reinstall_updates_clone(self, repo):
        import subprocess
        rb.install_git_book("git-book")
        (repo / "repo" / "new.txt").write_text("x")
        env = {"GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t",
               "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@t",
               "PATH": "/usr/bin:/bin", "HOME": str(repo)}
        for cmd in (["add", "."], ["commit", "-qm", "two"]):
            subprocess.run(["git", *cmd], cwd=repo / "repo", env=env,
                           check=True)
        rb.install_git_book("git-book")
        assert (repo / "cache" / "git-book" / "new.txt").exists()

    def test_build_failure_dies(self, repo):
        (repo / "bin" / "mdbook").write_text("#!/bin/sh\necho boom >&2\n"
                                             "exit 1\n")
        with pytest.raises(SystemExit):
            rb.install_git_book("git-book")
        assert [p.name for p in (repo / "cache").iterdir()] == ["git-book"]


class TestOutline:
    CHAPTERS = [
        ("1.", "Welcome", "welcome"),
        ("2.", "Hello", "hello"),
        ("2.1.", "What", "hello/what"),
        ("2.1.1.", "Deeper", "hello/what/deeper"),
        ("2.2.", "Why", "hello/why"),
        ("3.", "Types", "types"),
        ("4.", "Afternoon welcome", "afternoon"),
        ("5.", "Traits", "traits"),
    ]

    def test_section_lists_direct_children(self):
        kids = rb.outline_of(self.CHAPTERS, {6})
        assert kids["hello"] == [("What", "hello/what"), ("Why", "hello/why")]

    def test_leaf_lists_following_siblings_up_to_part(self):
        # A part heading comes before chapter index 6 ("Afternoon welcome").
        kids = rb.outline_of(self.CHAPTERS, {6})
        assert kids["welcome"] == [("Hello", "hello"), ("Types", "types")]
        assert kids["afternoon"] == [("Traits", "traits")]

    def test_directive_expanded(self, tmp_path):
        html = ("<main><p>{{%segment outline}}</p>"
                "<p>{{%course outline Fundamentals}}</p></main>")
        out = rb.convert_page(html, "hello", tmp_path, {"hello/what"},
                              "https://x.org/", [("What", "hello/what")])
        assert out.count('<ul><li><a href="hello/what">What</a></li></ul>') == 2
        assert "{{%" not in out

    def test_directive_without_outline_removed(self, tmp_path):
        out = rb.convert_page("<main><p>{{%session outline}}</p>x</main>",
                              "a", tmp_path, set(), "https://x.org/")
        assert out == "x\n"

    def test_part_starts_from_toc(self, tmp_path):
        (tmp_path / "toc.html").write_text(
            '<ol class="chapter">'
            '<li class="chapter-item"><a href="a.html"><strong>1.</strong> A</a></li>'
            '<li class="chapter-item part-title">Afternoon</li>'
            '<li class="chapter-item"><a href="b.html"><strong>2.</strong> B</a></li>'
            "</ol>")
        for name in ("a", "b"):
            (tmp_path / f"{name}.html").write_text("<main></main>")
        chapters, parts = rb.read_toc_parts(tmp_path)
        assert [p for _, _, p in chapters] == ["a", "b"] and parts == {1}


class TestCleanup:
    def test_front_matter_stripped(self, tmp_path):
        html = ('<main><hr>\n<h2 id="m"><a class="header" href="#m">minutes: 5\n'
                "course: Fundamentals</a></h2>\n<h1>Real</h1></main>")
        out = rb.convert_page(html, "a", tmp_path, set(), "https://x.org/")
        assert out == "<h1>Real</h1>\n"

    def test_ordinary_rule_and_heading_kept(self, tmp_path):
        html = "<main><hr>\n<h2>Summary</h2></main>"
        out = rb.convert_page(html, "a", tmp_path, set(), "https://x.org/")
        assert "<h2>Summary</h2>" in out

    def test_title_entities_decoded(self, tmp_path):
        (tmp_path / "index.html").write_text(
            "<title>Intro - The &#x60;wasm-bindgen&#x60; Guide</title>")
        assert rb.book_title(tmp_path, "x") == "The `wasm-bindgen` Guide"


class TestPrepare:
    def test_easy_rust_splits_readme(self, tmp_path):
        src, work = tmp_path / "src", tmp_path / "work"
        src.mkdir(), work.mkdir()
        (src / "README.md").write_text(
            "# Easy Rust\nintro\n## Chapter [one]\nA\n## Two\nB\n")
        out = rb.prepare_easy_rust(src, work)
        assert (out / "SUMMARY.md").read_text() == (
            "# Summary\n\n- [Easy Rust](chapter-000.md)\n"
            "- [Chapter one](chapter-001.md)\n- [Two](chapter-002.md)\n")
        assert (out / "chapter-002.md").read_text() == "## Two\nB\n"

    def test_rfcs_summary(self, tmp_path):
        src, work = tmp_path / "src", tmp_path / "work"
        (src / "text" / "0002-b").mkdir(parents=True)
        work.mkdir()
        for f in ("README.md", "compiler_changes.md", "lang_changes.md",
                  "libs_changes.md", "text/0002-b.md", "text/0001-a.md",
                  "text/0002-b/extra.md"):
            (src / f).write_text("x")
        out = rb.prepare_rfcs(src, work)
        summary = (out / "SUMMARY.md").read_text()
        assert summary.endswith(
            "- [0001-a](0001-a.md)\n- [0002-b](0002-b.md)\n"
            "    - [extra](0002-b/extra.md)\n")
        assert (out / "0001-a.md").is_symlink()
        assert (out / "introduction.md").read_text() == "x"

    def test_git_book_subdir(self):
        assert rb.git_book("rust-by-practice")[2] == "en"
        assert rb.git_book("too-many-lists")[2] == ""


class TestGroups:
    def test_expand(self, monkeypatch):
        monkeypatch.setattr(rb, "GIT_BOOKS", {"g1": ("r", "w"), "g2": ("r", "w")})
        assert rb.expand(["rustup"], ["a", "b"]) == ["a", "b"]
        assert rb.expand(["github"], ["a"]) == ["g1", "g2"]
        assert rb.expand(["all"], ["a"]) == ["a", "g1", "g2"]
        assert rb.expand(["g2", "all"], ["a"]) == ["g2", "a", "g1"]
        assert rb.expand([], ["book"]) == rb.DEFAULT_BOOKS

    def test_one_failure_does_not_stop_the_rest(self, docs, monkeypatch, capsys):
        root, devdocs = docs
        monkeypatch.setattr(rb, "GIT_BOOKS", {"broken": ("r", "w")})
        monkeypatch.setattr(rb, "install_git_book",
                            lambda b: rb.die("clone failed"))
        with pytest.raises(SystemExit):
            rb.cmd_install(["broken", "example"])
        assert (devdocs / "rust-example").is_dir()
        assert "1 of 2 failed: broken" in capsys.readouterr().err
