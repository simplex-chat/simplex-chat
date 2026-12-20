import concurrent.futures
import csv
import hashlib
import io
import os
import statistics
import subprocess
import sys
import time
import urllib.request

USER_AGENT = "simplex-chat-picture-quality/1.0 (https://github.com/simplex-chat/simplex-chat)"
BACKGROUNDS = {"light": (0xF5, 0xF5, 0xF6), "dark": (0x18, 0x26, 0x2E)}
PIPELINES = ["master", "branch"]
COLOUR = {"balloons", "codex-screenshot", "floor-plan"}
UNTAGGED = "-untagged"


def without_icc(png):
    out, at = [png[:8]], 8
    while at + 8 <= len(png):
        length = int.from_bytes(png[at:at + 4], "big")
        if png[at + 4:at + 8] != b"iCCP":
            out.append(png[at:at + 12 + length])
        at += 12 + length
    return b"".join(out)


def fetch(corpus, directory):
    os.makedirs(directory, exist_ok=True)
    with open(corpus) as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    for row in rows:
        extension = os.path.splitext(row["url"])[1].lower().replace(".jpeg", ".jpg")
        path = os.path.join(directory, row["name"] + extension)
        if not (os.path.exists(path) and sha1(path) == row["sha1"]):
            download(row["url"], path)
        digest = sha1(path)
        if digest != row["sha1"]:
            sys.exit(f"{row['name']}: sha1 {digest}, expected {row['sha1']}")
        print(f"{row['name']}{extension}: {os.path.getsize(path)} bytes, sha1 verified")
        if row["name"] in COLOUR and extension == ".png":
            with open(path, "rb") as f, open(os.path.join(directory, row["name"] + UNTAGGED + extension), "wb") as untagged:
                untagged.write(without_icc(f.read()))


def download(url, path):
    for attempt in range(6):
        try:
            request = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
            with urllib.request.urlopen(request, timeout=300) as response, open(path, "wb") as f:
                while block := response.read(1 << 20):
                    f.write(block)
            return
        except OSError as e:
            print(f"{url}: {e}, attempt {attempt + 1}")
            time.sleep(10 * (attempt + 1))
    sys.exit(f"{url}: download failed")


def sha1(path):
    digest = hashlib.sha1()
    with open(path, "rb") as f:
        while block := f.read(1 << 20):
            digest.update(block)
    return digest.hexdigest()


def display_sizes(width, height):
    def fit(box_width, box_height):
        scale = min(box_width / width, box_height / height)
        return (max(1, round(width * scale)), max(1, round(height * scale)))

    preview_width = 910 if width >= height else 682
    return {"preview": (preview_width, max(1, round(height * preview_width / width))), "phone": fit(1179, 2556), "large": fit(2560, 1600)}


def srgb_rgba(image):
    from PIL import ImageCms

    if image.mode in ("I", "I;16", "I;16B", "I;16L"):
        image = image.point(lambda v: v / 257).convert("L")
    rgba = image.convert("RGBA")
    icc = rgba.info.pop("icc_profile", None)
    if not icc:
        return rgba
    profile = ImageCms.ImageCmsProfile(io.BytesIO(icc))
    space = profile.profile.xcolor_space.strip()
    if space == "GRAY" and image.mode in ("L", "LA"):
        colours = image.convert("L")
    elif space == "RGB":
        colours = rgba.convert("RGB")
    else:
        return rgba
    converted = ImageCms.profileToProfile(colours, profile, ImageCms.createProfile("sRGB"), outputMode="RGB").convert("RGBA")
    converted.info.pop("icc_profile", None)
    converted.putalpha(rgba.getchannel("A"))
    return converted


def flattened(image, size, resample, background):
    from PIL import Image

    resized = image if image.size == size else image.resize(size, resample)
    if background is None:
        return resized.convert("RGB")
    return Image.alpha_composite(Image.new("RGBA", size, background + (255,)), resized).convert("RGB")


def ssimulacra2(tool, reference, candidate):
    process = subprocess.run([tool, reference, candidate], capture_output=True, text=True)
    if process.returncode:
        return f"ssimulacra2 exit {process.returncode}: {(process.stderr or process.stdout).strip()[:200]}"
    return float(process.stdout.split()[-1])


def score(tool, corpus, out):
    from PIL import Image, ImageOps

    Image.MAX_IMAGE_PIXELS = None
    with open(os.path.join(out, "outputs.tsv")) as f:
        outputs = [dict(zip(["name", "pipeline", "kind", "path", "length", "error"], line.rstrip("\n").split("\t"))) for line in f if line.strip()]
    sources = {os.path.splitext(n)[0]: os.path.join(corpus, n) for n in os.listdir(corpus)}
    results = []
    for name in sorted({o["name"] for o in outputs}):
        work = os.path.join(out, name)
        source = ImageOps.exif_transpose(Image.open(sources[name]))
        alpha = source.mode in ("RGBA", "LA", "PA") or (source.mode == "P" and "transparency" in source.info)
        source = srgb_rgba(source)
        backgrounds = BACKGROUNDS if alpha else {"opaque": None}
        sizes = display_sizes(*source.size)
        jobs = []
        rows = {}
        for o in outputs:
            if o["name"] != name:
                continue
            row = rows.setdefault(o["kind"], {})
            row[o["pipeline"]] = {"length": int(o["length"]) if o["length"] else None, "error": o["error"]}
            if not o["path"]:
                continue
            candidate = srgb_rgba(Image.open(o["path"]))
            row[o["pipeline"]]["size"] = candidate.size
            at = {"largest": [("own", candidate.size)], "image": [("phone", sizes["phone"]), ("large", sizes["large"])], "preview": [("preview", sizes["preview"])]}[o["kind"]]
            for model, size in at:
                for background_name, background in backgrounds.items():
                    reference = os.path.join(work, f"reference-{size[0]}x{size[1]}-{background_name}.png")
                    if not os.path.exists(reference):
                        flattened(source, size, Image.LANCZOS, background).save(reference)
                    path = os.path.join(work, f"{o['pipeline']}-{o['kind']}-{model}-{background_name}.png")
                    flattened(candidate, size, Image.BILINEAR, background).save(path)
                    jobs.append((o["kind"], o["pipeline"], model, reference, path))
        with concurrent.futures.ThreadPoolExecutor(os.cpu_count() or 4) as pool:
            values = list(pool.map(lambda job: ssimulacra2(tool, job[3], job[4]), jobs))
        for (kind, pipeline, model, _, _), value in zip(jobs, values):
            if isinstance(value, str):
                rows[kind][pipeline]["error"] = value
                continue
            scores = rows[kind][pipeline].setdefault("scores", {})
            scores[model] = min(value, scores.get(model, value))
        results.append((name, source.size, rows))
        print(name, rows, file=sys.stderr, flush=True)
    sends = os.path.join(out, "sends.tsv")
    text = report(results) + (send_table(sends) if os.path.exists(sends) else "")
    print(text)
    print(text, file=sys.stderr)


def send_table(path):
    with open(path) as f:
        rows = [(line.rstrip("\n").split("\t") + [""] * 6)[:6] for line in f if line.strip()]
    lines = [
        "#### Send: master's resize of the picture and its preview against the branch's chat_prepare_image, one run each;"
        " the branch's show within 1080 × 1920, median of 3",
        "",
        "| Picture | Master, ms | Branch, ms | Branch / master | Master's peak, MiB | Branch's peak, MiB | Branch's show, ms |",
        "|---|---|---|---|---|---|---|",
    ]
    for name, master, branch, master_peak, branch_peak, shown in rows:
        ratio = f"{float(branch) / float(master):.2f}" if master and branch else "—"
        lines.append(f"| {name} | {master or '—'} | {branch or '—'} | {ratio} | {master_peak or '—'} | {branch_peak or '—'} | {shown or '—'} |")
    return "\n".join(lines) + "\n"


def cell(entry, key):
    value = entry.get(key) if entry else None
    return "—" if value is None else f"{value:.2f}" if isinstance(value, float) else str(value)


def size(entry):
    return "—" if not entry or "size" not in entry else f"{entry['size'][0]} × {entry['size'][1]}"


def report(results):
    lines = ["### Quality of master's pipeline (stb_image_resize 0.97) and of the branch's (stb_image_resize2)", ""]
    lines += [
        "SSIMULACRA 2 against the source resized by Lanczos to the same size, the lowest over light and dark backgrounds for pictures with alpha;"
        " the source and each output converted to sRGB from their ICC profiles.",
        "",
    ]
    lines += tables([r for r in results if r[0] not in COLOUR and not r[0].endswith(UNTAGGED)])
    colour = sorted(
        (name.removesuffix(UNTAGGED), name.endswith(UNTAGGED), f"{name.removesuffix(UNTAGGED)}, without its profile" if name.endswith(UNTAGGED) else f"{name}, colour (D27)", size, rows)
        for name, size, rows in results
        if name in COLOUR or name.endswith(UNTAGGED)
    )
    if colour:
        lines += [
            "### Colour (D27): pictures with ICC profiles other than sRGB, which the branch converts to sRGB and master drops, and the same pictures without their profile",
            "",
        ]
        lines += tables([(label, size, rows) for _, _, label, size, rows in colour])
    return "\n".join(lines) + "\n"


def tables(results):
    lines = []
    deltas = {}
    lengths = {}
    for kind, models, title in [
        ("largest", ["own"], "At the same output size: the largest, without a size limit"),
        ("image", ["phone", "large"], "The picture sent, at most 261120 bytes, scored at the display sizes of a phone and a large screen"),
        ("preview", ["preview"], "The preview, at most 14000 characters, scored at the preview's display size"),
    ]:
        lines += [f"#### {title}", ""]
        header = ["Picture", "Source", "Master's bytes", "Branch's bytes", "Master's size", "Branch's size"]
        for model in models:
            header += [f"Master, {model}", f"Branch, {model}", f"Branch − master, {model}"]
        lines += ["| " + " | ".join(header) + " |", "|" + "---|" * len(header)]
        for name, source_size, rows in results:
            row = rows.get(kind, {})
            master, branch = row.get("master"), row.get("branch")
            cells = [name, f"{source_size[0]} × {source_size[1]}", cell(master, "length"), cell(branch, "length"), size(master), size(branch)]
            if master and branch and master.get("length") and branch.get("length"):
                lengths.setdefault(kind, []).append((branch["length"] - master["length"]) / master["length"])
            for model in models:
                m = (master or {}).get("scores", {}).get(model)
                b = (branch or {}).get("scores", {}).get(model)
                cells += ["—" if m is None else f"{m:.2f}", "—" if b is None else f"{b:.2f}", "—" if m is None or b is None else f"{b - m:+.2f}"]
                if m is not None and b is not None:
                    deltas.setdefault((kind, model), []).append(b - m)
            lines += ["| " + " | ".join(cells) + " |"]
        lines += [""]
    lines += ["#### Summary", "", "| Output, scored at | Pictures | Branch lower | Equal | Branch higher | Median difference | Lowest difference |", "|---|---|---|---|---|---|---|"]
    for (kind, model), values in deltas.items():
        lower = sum(1 for v in values if v < -0.005)
        higher = sum(1 for v in values if v > 0.005)
        lines += [f"| {kind}, {model} | {len(values)} | {lower} | {len(values) - lower - higher} | {higher} | {statistics.median(values):+.2f} | {min(values):+.2f} |"]
    lines += ["", "| Output | Pictures | Branch smaller | Equal | Branch larger | Median difference of bytes | Largest difference |", "|---|---|---|---|---|---|---|"]
    for kind, values in lengths.items():
        smaller = sum(1 for v in values if v < 0)
        larger = sum(1 for v in values if v > 0)
        lines += [f"| {kind} | {len(values)} | {smaller} | {len(values) - smaller - larger} | {larger} | {100 * statistics.median(values):+.2f}% | {100 * max(values, key=abs):+.2f}% |"]
    errors = [(name, kind, pipeline, entry["error"]) for name, _, rows in results for kind, row in rows.items() for pipeline, entry in row.items() if entry.get("error")]
    if errors:
        lines += ["", "| Picture | Output | Pipeline | Error |", "|---|---|---|---|"] + [f"| {name} | {kind} | {pipeline} | {error} |" for name, kind, pipeline, error in errors]
    return lines + [""]


if __name__ == "__main__":
    command, *args = sys.argv[1:]
    {"fetch": fetch, "score": score}[command](*args)
