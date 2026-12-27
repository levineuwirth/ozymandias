#!/usr/bin/env python3
"""
generate-thumbnails.py — Responsive delivery variants for photography.

The problem (audit finding P01). Every photography surface — the card
grids, the contact sheet, the series lead, the map tooltips — pointed
at the full 2400px delivery JPEG. A contact sheet slot is ~220 CSS
pixels wide and a map tooltip is 224; the browser downloaded ~800 KB
to paint each of them, and a single index page cost 32–40 MB.

The fix is not a smaller delivery file (the lightbox and the detail
page genuinely want 2400px) but a ladder of siblings the template can
offer through `srcset`, letting the browser pick.

NAMING CONTRACT (the Hakyll context and the templates depend on it):

    content/photography/<series>/<name>.<ext>
      -> <name>.w480.<ext>
         <name>.w960.<ext>
         <name>.w1440.<ext>
         <name>.w1600.<ext>

  * Same directory, same extension, same colour profile.
  * A variant is emitted only when the source is STRICTLY wider than
    that width. A 1200px source yields w480 and w960, never w1440 —
    upscaling buys nothing and lies to the browser about what it got.
  * A variant is never itself a source. Files matching
    `\\.w(480|960|1440|1600)\\.(jpe?g|png)$` are skipped on the walk, so
    reruns cannot produce `photo.w960.w480.jpg`.
  * JPEG: quality 82, progressive, optimize. PNG: optimize, alpha
    preserved.
  * A WebP sibling of every variant (`<name>.w960.webp`), encoded from
    the same resized image: quality 80, method 6 (lossless for a PNG
    source). tools/convert-images.sh used to make these with cwebp from
    the finished JPEG variant; compressing an already-lossy 960px image a
    second time saved about 3 % and lost detail, and a quarter of them
    came out larger than the JPEG. From the source pixels, quality 80 is
    22 % smaller than the JPEG at equal or better SSIM (30-photo sample,
    2026-10-04). convert-images.sh still covers the full-size delivery
    files and everything outside photography, and skips these because
    they are newer than their JPEG.
  * No EXIF. The delivery sources are already stripped by
    tools/import-photo.sh (the metadata lives in the .exif.yaml
    sidecar); Pillow writes none unless asked, and we do not ask. An
    embedded ICC profile IS carried across, because dropping it would
    change how the variant renders next to its own source.

Determinism. Rerunning with unchanged sources rewrites nothing: a
variant that exists and is newer than its source is skipped. Every
write goes to a PID-unique temp name and is renamed into place, so an
interrupted run cannot leave a truncated variant that is newer than
its source and therefore skipped forever. (That is the exact trap
tools/convert-images.sh documents for .webp.)

Ordering in `make build`. This runs BEFORE tools/convert-images.sh,
which leaves alone the variants this tool has recorded as its own (their
.webp companions are written here, above), and before
tools/extract-dimensions.py, which skips variants (their dimensions
are derivable from the source, and 1000+ sidecars of pure churn help
nobody).

Usage:
    tools/generate-thumbnails.py [ROOT] [--dry-run] [--force] [--prune]

    ROOT       directory to walk, or one image (default:
               content/photography)
    --dry-run  report what would change; write and delete nothing
    --force    rewrite variants even when they look current
    --prune    delete variants whose source is gone, or that the
               contract no longer permits (source no longer wider)

Exit status is 0 for a clean run and 0 when Pillow is absent — the
build continues, exactly as tools/convert-images.sh continues without
cwebp, and the missing srcset targets are then the artifact gate's
problem (tools/check-site.py). A genuine conversion failure exits 1.

Whose file a variant is. `view.w480.jpg` is a name an author may give a
file too. The script writes a variant where there is none, and writes
over or prunes only what it made itself: the ownership record
(tools/derived_images.py) says which those are, by the photograph they
were made from and the bytes last written. Any other file of a variant's
name is left exactly as it is, by a plain run, by --force and by --prune,
and so are a pruned variant's sidecars, which other tools wrote. A
variant's WebP whose variant is already gone is found, for --prune, by the
record. The
generator offers a variant in a srcset only when the record pairs it with
the photograph (build/DerivedImages.hs).

`make adopt-images` (tools/derived_images.py adopt) records the variants
that were there before the record and that a fresh rendering reproduces
byte for byte.
"""

from __future__ import annotations

import argparse
import io
import sys
import tempfile
from collections.abc import Iterator
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import derived_images  # noqa: E402
import photo_naming  # noqa: E402
import sitelib  # noqa: E402

PRODUCER = "generate-thumbnails"

SITE_ROOT = sitelib.SITE_ROOT
DEFAULT_ROOT = SITE_ROOT / "content" / "photography"

# The ladder and its file names (tools/photo_naming.py, shared with the
# sidecar extractors and held to build/Contexts.hs by a test).
WIDTHS = photo_naming.WIDTHS
is_variant = photo_naming.is_variant
variant_path = photo_naming.variant_path
source_for_variant = photo_naming.source_for_variant

SOURCE_EXTS = {".jpg", ".jpeg", ".png"}

JPEG_QUALITY = 82
WEBP_QUALITY = 80

# Sidecars the extractors wrote beside a variant before they learned to
# skip variants. They are not this script's, so a prune names them and
# leaves them.
VARIANT_SIDECAR_SUFFIXES = (
    ".dims.yaml",
    ".exif.yaml",
    ".palette.yaml",
)


# ---------------------------------------------------------------------------
# Path arithmetic
# ---------------------------------------------------------------------------


def _qualifies(path: Path) -> bool:
    return (
        path.is_file()
        and path.suffix.lower() in SOURCE_EXTS
        and not path.name.startswith(".")
        and not path.name.endswith(".tmp")
        and not is_variant(path)
    )


def iter_sources(root: Path):
    """Every delivery image under `root`, variants excluded.

    `root` may also be a single image: tools/import-photo.sh names the
    one file it just wrote, which keeps a bulk import linear instead of
    quadratic (the same convenience extract-exif.py offers).
    """
    if root.is_file():
        if not derived_images.set_aside(root) and _qualifies(root):
            yield root
        return
    for path in sorted(derived_images.image_files(root)):
        if _qualifies(path):
            yield path


def iter_variants(root: Path):
    """Every file under `root` that this script's contract would own."""
    if root.is_file():
        if derived_images.set_aside(root):
            return
        # A named source: its own ladder, not the whole directory's.
        for width in WIDTHS:
            candidate = variant_path(root, width)
            if candidate.exists():
                yield candidate
        return
    for path in sorted(derived_images.image_files(root)):
        if path.is_file() and is_variant(path):
            yield path


def webp_path(variant: Path) -> Path:
    """`photo.w960.jpg` -> `photo.w960.webp` (Contexts.photoWebpName)."""
    return variant.with_suffix(".webp")


def _rel(path: Path) -> Path:
    """Repo-relative for readable output; absolute when outside the repo."""
    try:
        return path.relative_to(SITE_ROOT)
    except ValueError:
        return path


# ---------------------------------------------------------------------------
# Rendering
# ---------------------------------------------------------------------------


def _save_kwargs(source: Path, image) -> dict:
    """Encoder settings per output format, plus the ICC profile if any."""
    kwargs: dict = {}

    # Carry the colour profile across unchanged. Sources are sRGB
    # (import-photo.sh converts, and exiftool's `--icc_profile:all`
    # exempts the profile from the EXIF strip), so this is usually an
    # sRGB profile and dropping it would leave the variant to be
    # rendered as untagged next to a tagged source.
    icc = image.info.get("icc_profile")
    if icc:
        kwargs["icc_profile"] = icc

    # `format` is explicit because the write goes to a `.tmp.<pid>` name
    # first, and Pillow otherwise infers the encoder from the extension —
    # which on `photo.w480.jpg.tmp.1234` is `.1234`, and fails.
    if source.suffix.lower() in {".jpg", ".jpeg"}:
        kwargs.update(
            format="JPEG",
            quality=JPEG_QUALITY,
            optimize=True,
            progressive=True,
            subsampling="4:2:0",
        )
    else:
        kwargs.update(format="PNG", optimize=True)
    return kwargs


def _prepare_for_format(source: Path, image):
    """Coerce the mode to something the target encoder accepts.

    JPEG cannot hold alpha or a palette; PNG keeps whatever it has, so
    an RGBA source stays RGBA and its transparency survives.
    """
    if source.suffix.lower() in {".jpg", ".jpeg"}:
        if image.mode not in ("RGB", "L"):
            return image.convert("RGB")
        return image
    # PNG. Palette images with transparency convert cleanly to RGBA;
    # everything else is already writable as-is.
    if image.mode == "P":
        return image.convert("RGBA" if "transparency" in image.info else "RGB")
    return image


def _write(image, output: Path, stage: Path, kwargs: dict) -> tuple[Path, Path, str]:
    """Keep even an interrupted encode out of the tools' image scans."""
    encoded = stage / (kwargs["format"].lower() + ".tmp")
    image.save(encoded, **kwargs)
    encoded.chmod(0o644)
    return output, encoded, derived_images.digest(encoded)


def render_variant(source: Path, destination: Path, width: int, *, stage: Path, data: bytes,
                   jpeg: bool = True, webp: bool = True) -> Iterator[tuple[Path, Path, str]]:
    """Stage one variant and/or its WebP sibling, yielding the digest of
    each file written. Raises on failure.

    Rendered from `data`: the photograph as it was read
    (derived_images.consume), which the record then names, whatever is
    saved at `source` meanwhile. `source` still says which format it is.

    Yield the raster before attempting the WebP, so the caller can publish
    and record it even if the second encoder fails."""
    from PIL import Image

    with Image.open(io.BytesIO(data)) as image:
        image.load()
        src_w, src_h = image.size
        # Round rather than truncate: a 2400x1800 source at 960 must be
        # 720, not 719, or the variant no longer matches the aspect
        # ratio the width/height attributes declare.
        height = max(1, round(src_h * width / src_w))

        prepared = _prepare_for_format(source, image)
        resized = prepared.resize(
            (width, height), Image.Resampling.LANCZOS
        )
        kwargs = _save_kwargs(source, image)

    try:
        if jpeg:
            yield _write(resized, destination, stage, kwargs)
        if webp:
            webp_kwargs: dict = {"format": "WEBP", "method": 6}
            if kwargs["format"] == "PNG":
                webp_kwargs["lossless"] = True
            else:
                webp_kwargs["quality"] = WEBP_QUALITY
            if "icc_profile" in kwargs:
                webp_kwargs["icc_profile"] = kwargs["icc_profile"]
            yield _write(resized, webp_path(destination), stage, webp_kwargs)
    finally:
        resized.close()


# ---------------------------------------------------------------------------
# Passes
# ---------------------------------------------------------------------------


def plan(root: Path, *, counters: dict) -> Iterator[tuple[Path, derived_images.Consumed, Path, int]]:
    """Every variant the contract gives the sources under `root`: the
    source, the variant's path and its width. Nothing is written."""
    from PIL import Image

    for source in iter_sources(root):
        try:
            taken = derived_images.consume(source)
            with Image.open(io.BytesIO(taken.data)) as probe:
                src_width = probe.width
        except Exception as exc:  # noqa: BLE001 — one bad file, keep walking
            print(f"generate-thumbnails: {source}: {exc}", file=sys.stderr)
            counters["failed"] += 1
            continue

        for width in WIDTHS:
            # Strictly wider. An exactly-480px source gets no w480: the
            # variant would be a byte-for-byte-pointless copy and the
            # srcset would advertise two identical candidates.
            if src_width > width:
                yield source, taken, variant_path(source, width), width


def generate(root: Path, records: derived_images.Records, *,
             dry_run: bool, force: bool, counters: dict) -> None:
    for source, taken, destination, width in plan(root, counters=counters):
        webp = webp_path(destination)
        # Its own variant is current while the photograph is the one it
        # was made from (the record notes its bytes); a file with no entry
        # goes by the dates.
        want_jpeg = force or not records.fresh(destination, PRODUCER, source)
        want_webp = want_jpeg or not records.fresh(webp, PRODUCER, source)
        # A place is written when it is free or holds this script's own
        # file. Anything else there is someone's, and stays.
        need_jpeg = want_jpeg and records.may_write(destination, PRODUCER, source)
        need_webp = want_webp and records.may_write(webp, PRODUCER, source)
        for wanted, allowed, path in ((want_jpeg, need_jpeg, destination), (want_webp, need_webp, webp)):
            if wanted and not allowed:
                print(f"  keep   {_rel(path)}  (not recorded as made here from {_rel(source)})")
                counters["kept"] += 1
        if not (need_jpeg or need_webp):
            if not (want_jpeg or want_webp):
                counters["skipped"] += 1
            continue

        rel = _rel(destination)
        if dry_run:
            print(f"  thumb  {rel}  (dry run)")
            counters["would_write"] += 1
            continue

        try:
            published = False
            with tempfile.TemporaryDirectory(dir=destination.parent, prefix=".thumb-") as stage:
                variants = render_variant(source, destination, width, stage=Path(stage), data=taken.data,
                                          jpeg=need_jpeg, webp=need_webp)
                for output, encoded, digest in variants:
                    if records.publish(encoded, output, PRODUCER, source, taken, digest):
                        published = True
                    else:
                        print(f"  keep   {_rel(output)}  (changed while encoding)")
                        counters["kept"] += 1
            if not derived_images.still(source, taken):
                counters["changed"].add(source)
        except Exception as exc:  # noqa: BLE001 — keep walking
            print(
                f"generate-thumbnails: {destination}: {exc}",
                file=sys.stderr,
            )
            counters["failed"] += 1
            continue

        if published:
            print(f"  thumb  {rel}")
            counters["written"] += 1


def adopt_all(records: derived_images.Records, *, dry_run: bool) -> tuple[int, bool]:
    """Enter the variants already there, under content/photography, that
    this script would write the same, byte for byte: only its own output
    is that. The rest are listed and stay unrecorded. Saves nothing itself
    (tools/derived_images.py adopt does, unless it is a preview), and
    returns how many it entered and whether it could not do its work."""
    if not DEFAULT_ROOT.is_dir():
        return 0, False
    try:
        import PIL  # noqa: F401
    except ImportError:
        if any(True for _ in iter_variants(DEFAULT_ROOT)):
            print("generate-thumbnails: adoption renders the variants again to compare them, and there is no "
                  "Pillow to render with (run it with the site's environment: make adopt-images).", file=sys.stderr)
            return 0, True
        return 0, False
    counters = {"failed": 0}
    adopted = repaired = edited = differ = partial = 0
    with tempfile.TemporaryDirectory(prefix="adopt-variants-") as scratch:
        for source, taken, destination, width in plan(DEFAULT_ROOT, counters=counters):
            # A file with no entry, or with an entry that does not say
            # which bytes its photograph had (an earlier form of the
            # record), or with an entry of this script's for this
            # photograph that has other bytes than the file (a run stopped
            # between putting the file there and saving the record).
            stale = [path for path in (destination, webp_path(destination))
                     if records.stale(path, PRODUCER, source)]
            there = [path for path in (destination, webp_path(destination))
                     if path.is_file() and not path.is_symlink() and records.declared_for(path) is None
                     and (records.entry(path) is None or path in stale
                          or records.incomplete(path, PRODUCER, source))]
            if not there:
                continue
            try:
                variants = render_variant(source, destination, width, stage=Path(scratch), data=taken.data,
                                          jpeg=destination in there, webp=webp_path(destination) in there)
                for path, encoded, digest in variants:
                    if encoded.read_bytes() == path.read_bytes():
                        if path in stale:
                            repaired += 1
                            print(f"  repair   {_rel(path)}  (what this script makes of {_rel(source)} now; its "
                                  "entry said other bytes)")
                        else:
                            adopted += 1
                        records.wrote(path, PRODUCER, source, taken, digest)
                    elif path in stale:
                        edited += 1
                    elif records.entry(path) is not None:
                        partial += 1
                    else:
                        differ += 1
                        print(f"  differs  {_rel(path)}  (not what this script makes of {_rel(source)} now)")
            except Exception as exc:  # noqa: BLE001 — keep walking
                print(f"generate-thumbnails: {destination}: {exc}", file=sys.stderr)
                counters["failed"] += 1
    verb = "would be recorded" if dry_run else "recorded"
    print(f"generate-thumbnails: {adopted} variant file(s) {verb} as this script's; "
          f"{differ} differ and are left unrecorded.")
    if repaired:
        print(f"  {repaired} more, whose entries said other bytes, are what this script makes of their "
              f"photographs now (a run was\n  stopped before it saved the record): their entries "
              f"{'would be' if dry_run else 'were'} brought up to them.")
    if edited:
        print(f"  {edited} more have an entry of this script's and other bytes than it says, and are not what it "
              "makes of their\n  photographs now: left as they are, as a file its author changed is.")
    if partial:
        print(f"  {partial} more are this script's by an entry that does not say which bytes their photograph "
              "had, and are not what it\n  makes of it now: left as recorded, and made again by the next "
              "build that cannot tell the photograph is the same.")
    if differ:
        print("  One that differs is yours, or was made by another Pillow. Look at it, and delete it to "
              "have it made again.")
    return adopted + repaired, bool(counters["failed"])


def _prune_reason(source: Path, width: int) -> str | None:
    """Why the contract no longer gives `source` a variant of this width,
    or None when it does. A source that is there and cannot be read is a
    reason to look, not to delete: None as well."""
    from PIL import Image

    if not source.exists():
        return "source gone"
    try:
        with Image.open(source) as probe:
            src_width = probe.size[0]
    except Exception:  # noqa: BLE001 — unreadable source: leave it
        return None
    if src_width <= width:
        return f"source is {src_width}px, not wider than {width}px"
    return None


def prune(root: Path, records: derived_images.Records, *, dry_run: bool, counters: dict) -> None:
    """Delete variants the contract no longer accounts for.

    Two cases, both real: the source was deleted or renamed (the common
    one), and the source was re-imported smaller so a wide variant is no
    longer permitted. A source that exists but cannot be read is left
    alone — an unreadable file is a reason to look, not to delete.

    A variant is found by its name, and its WebP beside it. A WebP whose
    variant is already gone has no name to be found by (photo.w480.webp
    does not say whether it came of photo.jpg or photo.png), so those are
    found by the record, which says which photograph each was made from.
    """
    doomed: list[tuple[Path, Path, str]] = []          # the variant, its source, and why
    for variant in iter_variants(root):
        source = source_for_variant(variant)
        reason = _prune_reason(source, photo_naming.variant_width(variant))
        if reason is not None:
            doomed.append((variant, source, reason))
    for webp, source in records.made_under(root if root.is_dir() else root.parent, PRODUCER):
        variant = webp.with_suffix(source.suffix)
        if (webp.suffix != ".webp" or not webp.is_file() or variant.exists() or not is_variant(variant)
                or derived_images.set_aside(webp)
                or (root.is_file() and source != root)):
            continue
        reason = _prune_reason(source, photo_naming.variant_width(variant))
        if reason is not None:
            doomed.append((variant, source, reason))

    for variant, source, reason in sorted(doomed):
        rel = _rel(variant)
        there = [path for path in (variant, variant.with_suffix(".webp")) if path.exists()]
        if dry_run:
            if any(records.owns(path, PRODUCER, source) for path in there):
                print(f"  prune  {rel}  ({reason}, dry run)")
                counters["would_prune"] += 1
            for path in there:
                if not records.owns(path, PRODUCER, source):
                    print(f"  keep   {_rel(path)}  ({reason}; not recorded as made here, dry run)")
                    counters["kept"] += 1
            continue

        # Only what this script recorded as its own goes: the variant and
        # its WebP, each on its own entry. A file of a variant's name that
        # it did not write (or that was changed since) is someone's, and a
        # sidecar beside one is another tool's: both stay, and are named.
        pruned = False
        for path in there:
            if records.owns(path, PRODUCER, source):
                path.unlink()
                records.removed(path)
                records.save_all()
                pruned = True
            else:
                print(f"  keep   {_rel(path)}  ({reason}; not recorded as made here)")
                counters["kept"] += 1
        for suffix in VARIANT_SIDECAR_SUFFIXES:
            sidecar = variant.with_name(variant.name + suffix)
            if sidecar.exists():
                print(f"  keep   {_rel(sidecar)}  (a sidecar this script did not write)")
                counters["kept"] += 1
        if pruned:
            print(f"  prune  {rel}  ({reason})")
            counters["pruned"] += 1


# ---------------------------------------------------------------------------
# Entry point
# ---------------------------------------------------------------------------


PILLOW_HINT = """
  ==============================================================
   NOTICE: Pillow not importable — NO responsive photo variants.
  ==============================================================

   Every photography card, contact-sheet frame and map tooltip
   will fall back to the full 2400px delivery JPEG (the srcset
   candidates are only emitted for files that exist), so the
   site stays correct — it just ships tens of megabytes per
   index page.

   Install it:

     make venv               # Pillow is already in pyproject.toml
     .venv/bin/pip install pillow

   Then re-run `make thumbnails` (or `make build`).
"""


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Generate responsive .w480/.w960/.w1440/.w1600 photo variants.",
    )
    parser.add_argument(
        "root",
        nargs="?",
        default=str(DEFAULT_ROOT),
        help="directory to walk, or a single image "
        "(default: content/photography)",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="report what would change; write and delete nothing",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="rewrite variants even when they are newer than their source",
    )
    parser.add_argument(
        "--prune",
        action="store_true",
        help="delete variants whose source is gone or is no longer wider",
    )
    args = parser.parse_args(argv)

    try:
        import PIL  # noqa: F401
    except ImportError:
        print(PILLOW_HINT, file=sys.stderr)
        # Exit 0 on purpose: same contract as tools/convert-images.sh
        # without cwebp. A missing optional converter degrades the site;
        # it does not break the build.
        return 0

    root = Path(args.root)
    if derived_images.set_aside(root):
        return 0
    if not root.is_absolute():
        root = (Path.cwd() / root).resolve()

    if not root.exists():
        print(
            f"generate-thumbnails: {root} does not exist — nothing to do.",
            file=sys.stderr,
        )
        return 0

    counters = {
        "written": 0,
        "skipped": 0,
        "failed": 0,
        "would_write": 0,
        "pruned": 0,
        "would_prune": 0,
        "kept": 0,
        "changed": set(),
    }

    try:
        # A directory outside the site and the engine (a photograph being
        # prepared elsewhere) keeps the record of its own variants. Each
        # tree is held from here until the records are saved.
        with derived_images.Records.held(elsewhere=root if root.is_dir() else root.parent,
                                         save=not args.dry_run) as records:
            # First of all, what a stopped run took aside goes back (a
            # preview moves nothing): in the directories that are there
            # now, or the one of the image named.
            if not args.dry_run:
                records.restore_displaced([root if root.is_dir() else root.parent], deep=root.is_dir())
            # Prune first: a re-imported source that shrank should lose its
            # stale wide variant before the generate pass decides what is
            # current.
            if args.prune:
                prune(root, records, dry_run=args.dry_run, counters=counters)

            generate(root, records, dry_run=args.dry_run, force=args.force, counters=counters)
    except derived_images.RecordError as error:
        print(f"generate-thumbnails: {error}; nothing was written.", file=sys.stderr)
        return 1
    except OSError as error:
        # Outside any one variant: what a stopped run left could not be
        # put back, or the record not saved.
        print(f"generate-thumbnails: {error}", file=sys.stderr)
        return 1

    summary = (
        f"generate-thumbnails: {counters['written']} written, "
        f"{counters['skipped']} current"
    )
    if counters["would_write"]:
        summary += f", {counters['would_write']} would be written"
    if counters["pruned"]:
        summary += f", {counters['pruned']} pruned"
    if counters["would_prune"]:
        summary += f", {counters['would_prune']} would be pruned"
    if counters["kept"]:
        summary += f", {counters['kept']} not this script's and left as they are"
    if counters["failed"]:
        summary += f", {counters['failed']} FAILED"
    print(summary)

    for source in sorted(counters["changed"]):
        print(f"generate-thumbnails: {_rel(source)} was saved again while its variants were made; they are of "
              "the photograph before, recorded as that, and are not shown with it. The next build makes them "
              "again.", file=sys.stderr)

    return 1 if counters["failed"] else 0


if __name__ == "__main__":
    sys.exit(main())
