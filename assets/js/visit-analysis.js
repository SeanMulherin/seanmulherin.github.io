(async () => {
    const root = document.getElementById('visit-analysis');
    if (!root) return;

    async function load(url) {
        const response = await fetch(url, {
            cache: 'no-cache', credentials: 'omit', referrerPolicy: 'no-referrer',
            signal: typeof AbortSignal !== 'undefined' && AbortSignal.timeout ? AbortSignal.timeout(5500) : undefined
        });
        if (!response.ok) throw new Error('Analysis unavailable');
        const data = await response.json();
        const rows = data.history;
        if (!Array.isArray(rows) || rows.length < 2 || !Number.isFinite(data.rmse) ||
            !Number.isInteger(data.map?.mapped) || data.map.mapped < 1 || data.map.mapped > data.count ||
            !Array.isArray(data.map.points) || !data.map.points.every(p =>
                Number.isFinite(p.x) && p.x >= 0 && p.x <= 2048 &&
                Number.isFinite(p.y) && p.y >= 0 && p.y <= 858 &&
                Number.isFinite(p.r) && p.r > 0 && typeof p.label === 'string' && p.label &&
                Number.isInteger(p.visits) && p.visits > 0) ||
            data.map.points.reduce((n, p) => n + p.visits, 0) !== data.map.mapped ||
            typeof data.map.png !== 'string' || !data.map.png.startsWith('iVBORw0KGgo') ||
            data.asOf !== rows[rows.length - 1].date ||
            !rows.every(row => Number.isFinite(Date.parse(row.date)) &&
                [row.actual, row.fitted, row.lower, row.upper].every(Number.isFinite))) {
            throw new Error('Incomplete visit analysis');
        }
        return data;
    }

    // Fall back to the packaged chart if the daily feed is unavailable.
    const feed = root.dataset.source;
    const latest = feed && await load(feed).catch(() => null);
    const data = latest || await load('assets/data/visit-analysis.json').catch(() => null);
    if (!data) return;

    const rows = data.history;
    const last = rows.length - 1;
    const dates = rows.map(row => new Date(row.date + 'T00:00:00Z'));
    const shortDate = new Intl.DateTimeFormat('en-US', {
        timeZone: 'UTC', month: 'short', day: 'numeric', year: last > 365 ? '2-digit' : undefined
    });
    const fullDate = new Intl.DateTimeFormat('en-US', {
        timeZone: 'UTC', month: 'long', day: 'numeric', year: 'numeric'
    });
    const svg = root.querySelector('svg');
    const plot = root.querySelector('.visits-plot');
    const slider = plot.querySelector('input');
    const tip = root.querySelector('.visits-tip');
    const updated = root.querySelector('time');
    updated.dateTime = data.asOf;
    updated.textContent = fullDate.format(dates[last]);
    root.querySelector('#visits-rmse').textContent = data.rmse.toFixed(2);
    slider.max = last;
    slider.value = last;
    root.hidden = false;

    // The markers and the chart share one snapshot. No per-visit records reach the browser.
    const map = root.querySelector('.visits-map');
    const markers = map.querySelector('#visits-markers');
    markers.alt = 'World map of ' + data.map.mapped.toLocaleString('en-US') +
        ' homepage visits with approximate locations. Circle area represents pageview count.';
    markers.src = 'data:image/png;base64,' + data.map.png;
    Promise.all([...map.querySelectorAll('img')].map(image => image.decode()))
        .then(() => {
            map.hidden = false;
            enableMap(data.map.points);
        })
        .catch(() => { map.hidden = true; });

    function enableMap(points) {
        const control = map.querySelector('input');
        const bubble = map.querySelector('.visits-map-tip');
        const ring = map.querySelector('.visits-map-ring');
        control.max = points.length - 1;
        let lastTap;

        function show(i) {
            const { x, y, r, label, visits } = points[i];
            const count = visits.toLocaleString('en-US') + (visits === 1 ? ' visit' : ' visits');
            control.value = i;
            control.setAttribute('aria-valuetext', label + ', ' + count);
            bubble.textContent = label + '\n' + count;
            bubble.hidden = ring.hidden = false;
            const scale = markers.clientWidth / markers.naturalWidth;
            const cx = x * scale, cy = y * scale, radius = Math.max(3, r * scale);
            ring.style.left = cx + 'px';
            ring.style.top = cy + 'px';
            ring.style.width = 2 * radius + 'px';
            const above = cy - radius - 9 - bubble.offsetHeight;
            bubble.style.top = (above >= 0 ? above : cy + radius + 9) + 'px';
            bubble.style.left = Math.max(0, Math.min(cx - bubble.offsetWidth / 2,
                map.clientWidth - bubble.offsetWidth)) + 'px';
        }

        function dismiss() {
            bubble.hidden = ring.hidden = true;
            map.style.cursor = '';
            lastTap = null;
        }

        function locate(event, pressed) {
            const box = markers.getBoundingClientRect();
            const scale = box.width / markers.naturalWidth;
            const x = event.clientX - box.left, y = event.clientY - box.top;
            const touch = event.pointerType !== 'mouse';
            const repeat = lastTap && Math.hypot(x - lastTap.x, y - lastTap.y) < (touch ? 4 : 1);
            if (repeat && !pressed) return;
            const hits = [];
            points.forEach((p, i) => {
                const distance = Math.hypot(x - p.x * scale, y - p.y * scale);
                const radius = p.r * scale;
                if (distance <= Math.max(radius, touch ? 13 : 5)) {
                    hits.push({i, distance, outside: distance > radius});
                }
            });
            if (!hits.length) return dismiss();
            hits.sort((a, b) => a.outside - b.outside || a.distance - b.distance);
            // A repeat click or tap reaches circles with nearly identical centers.
            let index = 0;
            if (repeat) {
                index = (hits.findIndex(h => h.i === lastTap.i) + 1) % hits.length;
            }
            const i = hits[index].i;
            lastTap = pressed ? {x, y, i} : null;
            map.style.cursor = 'pointer';
            if (bubble.hidden || +control.value !== i) show(i);
        }

        map.addEventListener('pointermove', e => {
            if (e.pointerType === 'mouse') locate(e, false);
        });
        map.addEventListener('pointerleave', e => {
            if (e.pointerType === 'mouse') dismiss();
        });
        map.addEventListener('pointerdown', e => {
            control.blur();
            locate(e, true);
        });
        map.addEventListener('pointercancel', dismiss);
        document.addEventListener('pointerdown', e => {
            if (!map.contains(e.target)) dismiss();
        });
        document.addEventListener('keydown', e => {
            if (e.key === 'Escape') dismiss();
        });
        control.addEventListener('focus', () => show(+control.value));
        control.addEventListener('input', () => show(+control.value));
        control.addEventListener('blur', dismiss);
        new ResizeObserver(() => {
            if (!bubble.hidden) show(+control.value);
        }).observe(map);
    }

    const peak = rows.reduce((p, row, i) => row.actual > rows[p].actual ? i : p, 0);
    const max = rows.reduce((m, r) => Math.max(m, r.actual, r.upper, r.fitted), 1);
    const step = Math.ceil(max / 4);
    const ceiling = step * 4;
    const top = 32;
    let width, left, bottom, spacing, guide, marker;
    const x = i => left + i * spacing;
    const y = v => bottom - v / ceiling * (bottom - top);

    function mark(tag, attrs, text) {
        const element = document.createElementNS('http://www.w3.org/2000/svg', tag);
        for (const [key, value] of Object.entries(attrs)) element.setAttribute(key, value);
        if (text !== undefined) element.textContent = text;
        svg.append(element);
        return element;
    }

    function draw() {
        width = svg.clientWidth;
        bottom = svg.clientHeight - 32;
        left = 36 + String(ceiling).length * 8;
        const right = last > 365 ? 45 : 30;
        spacing = (width - left - right) / last;
        svg.replaceChildren();
        mark('text', { transform: 'translate(13 ' + (top + bottom) / 2 + ') rotate(-90)' }, 'Pageviews per day');
        for (let v = 0; v <= ceiling; v += step) {
            mark('line', { x1: left - 5, x2: x(last) + 5, y1: y(v), y2: y(v), stroke: 'var(--homepage-rule)' });
            mark('text', { x: left - 11, y: y(v) + 4, 'text-anchor': 'end' }, v);
        }
        const ticks = Math.min(last, Math.max(1, Math.floor((x(last) - left) / (last > 365 ? 105 : 85))));
        for (let j = 0; j <= ticks; j++) {
            const i = Math.round(last * j / ticks);
            mark('text', { x: x(i), y: bottom + 23 }, shortDate.format(dates[i]));
        }

        const points = key => rows.map((row, i) => x(i) + ',' + y(row[key]));
        mark('polygon', {
            points: points('upper').concat(points('lower').reverse()).join(' '), fill: 'var(--band)'
        });
        function line(key, stroke, weight) {
            mark('polyline', {
                points: points(key).join(' '), fill: 'none', stroke,
                'stroke-width': weight, 'stroke-linejoin': 'round'
            });
        }
        line('actual', 'var(--observed)', 2.4);
        line('fitted', 'var(--fitted)', 3);
        rows.forEach(({actual}, i) => {
            if (spacing > 6 || i === peak) {
                mark('circle', { cx: x(i), cy: y(actual), r: spacing > 13 ? 3.5 : 2.3, fill: 'var(--observed)' });
            }
        });
        mark('text', {
            x: Math.max(73, Math.min(width - 73, x(peak))), y: y(max) - 13,
            fill: 'var(--observed)', 'font-weight': 'bold'
        }, shortDate.format(dates[peak]) + ' · ' + rows[peak].actual);
        guide = mark('line', { y1: top, y2: bottom, stroke: 'currentColor', 'stroke-dasharray': '3 4' });
        marker = mark('circle', { r: 6, fill: 'var(--observed)', stroke: 'white', 'stroke-width': 2 });
        inspect(+slider.value, !tip.hidden);
    }

    function inspect(i, visible = true) {
        const { actual, fitted, lower, upper } = rows[i];
        const values = [
            fullDate.format(dates[i]), 'Observed  ' + actual, 'Fitted  ' + fitted.toFixed(2),
            '95% CI  ' + lower.toFixed(2) + ' – ' + upper.toFixed(2)
        ];
        slider.value = i;
        slider.setAttribute('aria-valuetext', values.join(', '));
        tip.hidden = !visible;
        guide.style.display = marker.style.display = visible ? '' : 'none';
        if (!visible) return;
        guide.setAttribute('x1', x(i));
        guide.setAttribute('x2', x(i));
        marker.setAttribute('cx', x(i));
        marker.setAttribute('cy', y(actual));
        tip.textContent = values.join('\n');
        const placeRight = x(i) + tip.offsetWidth + 12 < width;
        tip.style.left = Math.max(0, placeRight ? x(i) + 12 : x(i) - tip.offsetWidth - 12) + 'px';
        tip.style.top = Math.max(0, Math.min(y(actual) - 36, bottom - tip.offsetHeight)) + 'px';
    }

    function pointer(event) {
        const offset = event.clientX - svg.getBoundingClientRect().left;
        inspect(Math.max(0, Math.min(last, Math.round((offset - left) / spacing))));
    }
    const hide = () => inspect(+slider.value, false);
    plot.addEventListener('pointermove', pointer);
    plot.addEventListener('pointerdown', event => {
        // A tap can blur the keyboard slider after pointerdown and hide the tooltip.
        if (document.activeElement === slider) slider.blur();
        pointer(event);
    });
    plot.addEventListener('pointerleave', e => {
        if (e.pointerType === 'mouse') hide();
    });
    slider.addEventListener('focus', () => inspect(+slider.value));
    slider.addEventListener('input', () => inspect(+slider.value));
    slider.addEventListener('blur', hide);
    slider.addEventListener('keydown', e => {
        if (e.key === 'Escape') hide();
    });
    document.addEventListener('pointerdown', e => {
        if (!plot.contains(e.target)) hide();
    });
    draw();
    new ResizeObserver(draw).observe(svg);
})();
