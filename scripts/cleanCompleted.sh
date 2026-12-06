#!/usr/bin/env bash
set -euo pipefail

if [[ "${BASH_SOURCE[0]}" != "$0" ]]; then
  echo "Do not source this script. Run it with: bash ${BASH_SOURCE[0]}"
  return 1 2>/dev/null || exit 1
fi

dry_run=false

for arg in "$@"; do
  case "$arg" in
    --dry-run|-n)
      dry_run=true
      ;;
    --help|-h)
      cat <<'HELP'
Usage: scripts/cleanCompleted.sh [--dry-run]

Deletes all but the most recently modified stage*_completed.zip file in the WMFM project root.

Options:
  --dry-run, -n   Show what would be deleted without deleting files.
  --help, -h      Show this help.
HELP
      exit 0
      ;;
    *)
      echo "Unknown option: $arg" >&2
      exit 1
      ;;
  esac
done

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
project_root="$(cd "$script_dir/.." && pwd)"
cd "$project_root"

latest_file=""
latest_time=""

for file in stage*_completed.zip; do
  if [[ ! -e "$file" ]]; then
    continue
  fi

  file_time="$(stat -f "%m" "$file" 2>/dev/null || stat -c "%Y" "$file")"
  if [[ -z "$latest_file" || "$file_time" -gt "$latest_time" ]]; then
    latest_file="$file"
    latest_time="$file_time"
  fi
done

if [[ -z "$latest_file" ]]; then
  echo "No stage*_completed.zip files found in $project_root"
  exit 0
fi

echo "Keeping latest completed archive: $latest_file"

deleted_count=0
for file in stage*_completed.zip; do
  if [[ ! -e "$file" || "$file" == "$latest_file" ]]; then
    continue
  fi

  if [[ "$dry_run" == true ]]; then
    echo "Would delete: $file"
  else
    echo "Deleting: $file"
    rm -f -- "$file"
  fi
  deleted_count=$((deleted_count + 1))
done

if [[ "$dry_run" == true ]]; then
  echo "Dry run complete. Files that would be deleted: $deleted_count"
else
  echo "Cleanup complete. Files deleted: $deleted_count"
fi
