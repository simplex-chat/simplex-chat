(function () {
    const end = new Date(2027, 0, 8);
    if (new Date() >= end) return;

    const root = document.documentElement;
    const linkForms = [[], ["sd-above"], ["sd-compact"], ["sd-compact", "sd-above"], ["sd-plain"]];
    const formClasses = ["sd-above", "sd-compact", "sd-plain", "sd-hidden"];
    const clearance = 8;
    const frameTime = 32;
    const arm = new Path2D("M0 0V-10M0 -5.5L-3.2 -8.4M0 -5.5L3.2 -8.4");
    const flakeShape = new Path2D();
    for (let angle = 0; angle < 360; angle += 60) flakeShape.addPath(arm, new DOMMatrix().rotate(angle));

    root.classList.add("christmas");
    document.addEventListener("DOMContentLoaded", decorateHero);

    function decorateHero() {
        const cover = document.querySelector(".page-1.cover");
        const link = cover.querySelector(".sd-sale-banner");
        const canvas = document.createElement("canvas");
        canvas.className = "christmas-snow";
        canvas.setAttribute("aria-hidden", "true");
        cover.appendChild(canvas);

        const context = canvas.getContext("2d");
        const still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
        const flakes = [];
        let width = 0, height = 0, inView = false, frame = 0, last = 0, time = 0;

        const canvasSize = new ResizeObserver(resize);
        canvasSize.observe(canvas);
        const heroLayout = new ResizeObserver(fitLink);
        [cover, ...cover.querySelectorAll(".content > *")].forEach((element) => heroLayout.observe(element));
        const heroView = new IntersectionObserver(([entry]) => {
            inView = entry.isIntersecting;
            root.classList.toggle("hero-in-view", inView);
            animate();
        }, { rootMargin: "-1px 0px 0px 0px" });
        heroView.observe(cover);
        document.addEventListener("visibilitychange", animate);
        const endCheck = setInterval(() => {
            if (new Date() >= end) undecorate();
        }, 60000);

        function fitLink() {
            setForm([]);
            if (!link.getClientRects().length) return;
            const bounds = cover.getBoundingClientRect();
            const obstacles = [...cover.querySelectorAll(".security-btns, .socials, .cover-stats")]
                .map((element) => element.getBoundingClientRect())
                .concat([...cover.querySelectorAll(".content > h1, .content > h2, .content > p")].flatMap(textLines))
                .filter((box) => box.width && box.height);
            const fitting = linkForms.find((form) => {
                setForm(form);
                return fits(link.getBoundingClientRect(), bounds, obstacles);
            });
            if (!fitting) setForm(["sd-hidden"]);
        }

        function setForm(form) {
            link.classList.remove(...formClasses);
            link.classList.add(...form);
        }

        function resize() {
            width = canvas.clientWidth;
            height = canvas.clientHeight;
            canvas.width = width;
            canvas.height = height;
            context.strokeStyle = "#ffffff";
            context.lineCap = "round";
            const count = Math.round(width * height / 20000);
            while (flakes.length < count) flakes.push(newFlake(Math.random() * height));
            flakes.length = count;
            draw();
        }

        function animate() {
            const running = !still && inView && document.visibilityState === "visible";
            if (running && !frame) frame = requestAnimationFrame(tick);
            if (!running && frame) {
                cancelAnimationFrame(frame);
                frame = 0;
            }
        }

        function tick(now) {
            frame = requestAnimationFrame(tick);
            if (now - last < frameTime) return;
            const step = last ? Math.min(0.05, (now - last) / 1000) : 0;
            last = now;
            time += step;
            for (let i = 0; i < flakes.length; i++) {
                flakes[i].y += flakes[i].speed * step;
                if (flakes[i].y > height + 20) flakes[i] = newFlake(-20);
            }
            draw();
        }

        function draw() {
            context.clearRect(0, 0, width, height);
            flakes.forEach(drawFlake);
        }

        function drawFlake(flake) {
            const scale = flake.size / 22;
            context.save();
            context.translate(flake.x * width + Math.sin(time * flake.swayRate + flake.phase) * flake.sway, flake.y);
            context.rotate(flake.angle + flake.spin * time);
            context.scale(scale, scale);
            context.globalAlpha = flake.alpha;
            context.lineWidth = flake.size < 16 ? 1.9 : 1.5;
            context.stroke(flakeShape);
            context.restore();
        }

        function undecorate() {
            clearInterval(endCheck);
            canvasSize.disconnect();
            heroLayout.disconnect();
            heroView.disconnect();
            document.removeEventListener("visibilitychange", animate);
            cancelAnimationFrame(frame);
            canvas.remove();
            setForm([]);
            root.classList.remove("christmas", "hero-in-view");
        }
    }

    function textLines(element) {
        const range = document.createRange();
        range.selectNodeContents(element);
        return [...range.getClientRects()];
    }

    function fits(box, bounds, obstacles) {
        return box.left >= bounds.left + clearance && box.right <= bounds.right - clearance && obstacles.every((obstacle) =>
            box.right + clearance <= obstacle.left || box.left - clearance >= obstacle.right
            || box.bottom + clearance <= obstacle.top || box.top - clearance >= obstacle.bottom);
    }

    function newFlake(y) {
        return {
            x: Math.random(),
            y,
            size: 10 + Math.random() * Math.random() * 22,
            speed: 9 + Math.random() * 15,
            sway: 8 + Math.random() * 22,
            swayRate: 0.15 + Math.random() * 0.3,
            phase: Math.random() * 2 * Math.PI,
            angle: Math.random() * Math.PI / 3,
            spin: (Math.random() - 0.5) * 0.6,
            alpha: 0.45 + Math.random() * 0.45,
        };
    }
})();
