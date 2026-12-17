(function () {
    if (new Date() >= new Date(2027, 0, 8)) return;

    document.documentElement.classList.add("christmas");
    document.addEventListener("DOMContentLoaded", decorateHero);

    function decorateHero() {
        const cover = document.querySelector(".page-1.cover");
        const canvas = document.createElement("canvas");
        canvas.className = "christmas-snow";
        canvas.setAttribute("aria-hidden", "true");
        cover.appendChild(canvas);

        const context = canvas.getContext("2d");
        const still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
        const flakes = [];
        let width = 0, height = 0, frame = 0, last = 0, time = 0;

        new ResizeObserver(resize).observe(canvas);
        window.addEventListener("scroll", update, { passive: true });
        document.addEventListener("visibilitychange", update);
        update();

        function resize() {
            width = canvas.clientWidth;
            height = canvas.clientHeight;
            canvas.width = Math.round(width * window.devicePixelRatio);
            canvas.height = Math.round(height * window.devicePixelRatio);
            const count = Math.round(width * height / 20000);
            while (flakes.length < count) flakes.push(newFlake(Math.random() * height));
            flakes.length = count;
            draw();
        }

        function update() {
            const inView = cover.getBoundingClientRect().bottom >= 1;
            document.documentElement.classList.toggle("hero-in-view", inView);
            const running = !still && inView && document.visibilityState === "visible";
            if (running && !frame) frame = requestAnimationFrame(tick);
            if (!running && frame) {
                cancelAnimationFrame(frame);
                frame = 0;
            }
        }

        function tick(now) {
            const step = last ? Math.min(0.05, (now - last) / 1000) : 0;
            last = now;
            time += step;
            for (let i = 0; i < flakes.length; i++) {
                flakes[i].y += flakes[i].speed * step;
                if (flakes[i].y > height + 20) flakes[i] = newFlake(-20);
            }
            draw();
            frame = requestAnimationFrame(tick);
        }

        function draw() {
            context.setTransform(window.devicePixelRatio, 0, 0, window.devicePixelRatio, 0, 0);
            context.clearRect(0, 0, width, height);
            context.strokeStyle = "#ffffff";
            context.lineCap = "round";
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
            context.beginPath();
            for (let arm = 0; arm < 6; arm++) {
                context.rotate(Math.PI / 3);
                context.moveTo(0, 0);
                context.lineTo(0, -10);
                context.moveTo(0, -5.5);
                context.lineTo(-3.2, -8.4);
                context.moveTo(0, -5.5);
                context.lineTo(3.2, -8.4);
            }
            context.stroke();
            context.restore();
        }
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
