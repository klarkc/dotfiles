#!/usr/bin/env bash
# Render the activity report Markdown to PDF and enforce the report checks.
# Usage: render_pdf.sh REPORT.md [--max-pages N] [--issue-prefix KEY]...
# Requires pandoc, typst and pdfinfo on PATH, for example:
#   nix shell nixpkgs#pandoc nixpkgs#typst nixpkgs#poppler-utils --command bash render_pdf.sh report.md
set -euo pipefail
umask 077

here="$(cd -- "$(dirname -- "$0")" && pwd)"
report="${1:?usage: render_pdf.sh REPORT.md [--max-pages N] [--issue-prefix KEY]...}"
shift
max_pages=4
check_args=()
while [ $# -gt 0 ]; do
  case "$1" in
  --max-pages)
    max_pages="$2"
    shift 2
    ;;
  --issue-prefix)
    check_args+=(--issue-prefix "$2")
    shift 2
    ;;
  *)
    echo "render_pdf: unknown argument: $1" >&2
    exit 2
    ;;
  esac
done

for tool in pandoc typst pdfinfo python3; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "render_pdf: missing $tool; run under: nix shell nixpkgs#pandoc nixpkgs#typst nixpkgs#poppler-utils --command bash $0 ..." >&2
    exit 3
  }
done
[ -f "$report" ] || {
  echo "render_pdf: not a file: $report" >&2
  exit 2
}
case "$report" in /tmp/*)
  echo "render_pdf: refuse to work under /tmp" >&2
  exit 2
  ;;
esac

pdf="${report%.md}.pdf"
python3 "$here/check_report.py" "$report" --strict --max-pages "$max_pages" "${check_args[@]}"
pandoc "$report" -o "$pdf" --pdf-engine=typst -V mainfont="DejaVu Sans"
chmod 600 "$pdf"
pages="$(pdfinfo "$pdf" | awk '/^Pages:/ {print $2}')"
if [ "${pages:-0}" -gt "$max_pages" ]; then
  echo "render_pdf: $pages pages rendered; limit is $max_pages (tighten tables or wording)" >&2
  exit 4
fi
echo "render_pdf: ok $pdf ($pages pages)"
