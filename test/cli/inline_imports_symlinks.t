CLI: --inline-imports reads a symlink by its canonical target.

  $ mkdir -p import-boundary/root
  $ cat > import-boundary/outside.css <<EOF
  > .outside { color: red }
  > EOF
  $ cat > import-boundary/root/absolute.css <<EOF
  > .absolute { color: green }
  > EOF
  $ import_root=$(cygpath -m "$PWD/import-boundary/root" 2>/dev/null || printf '%s' "$PWD/import-boundary/root")

A symlink is accepted when its canonical target remains under the root.

  $ ln -s absolute.css import-boundary/root/inside-link.css
  $ cat > import-boundary/root/entry-inside-link.css <<EOF
  > @import url("inside-link.css");
  > .entry { color: blue }
  > EOF
  $ cascade --minify --inline-imports --import-root="$import_root" import-boundary/root/entry-inside-link.css
  .absolute{color:green}.entry{color:#00f}

A symlink whose canonical target leaves the root is rejected.

  $ ln -s ../outside.css import-boundary/root/outside-link.css
  $ cat > import-boundary/root/entry-outside-link.css <<EOF
  > @import url("outside-link.css");
  > .entry { color: blue }
  > EOF
  $ cascade --minify --inline-imports --import-root="$import_root" import-boundary/root/entry-outside-link.css 2>&1 | grep -Fq 'outside --import-root'
  $ cascade --minify --inline-imports --import-root="$import_root" import-boundary/root/entry-outside-link.css 2>/dev/null
  @import"outside-link.css";.entry{color:#00f}
