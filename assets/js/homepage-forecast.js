(() => {
    const root = document.getElementById('homepage-forecast');
    const data = window.homepageForecast;
    if (!root || data?.model !== "discrete-hawkes" || !data.history?.length || data.forecast?.length !== 7) return;
    const { history, forecast } = data;
    const rows = history.concat(forecast);
    const next = history.length;
    const partial = i => i === 0 || i === next - 1;

    const svg = root.querySelector('svg');
    const plot = root.querySelector('.forecast-plot');
    const slider = root.querySelector('input');
    const tip = root.querySelector('.forecast-tip');
    const last = rows.length - 1;
    const dates = rows.map(({date}) => new Date(date + 'T00:00:00Z'));
    const format = (i, options) => dates[i].toLocaleDateString('en-US', { timeZone: 'UTC', ...options });
    const label = i => format(i, { month: 'short', day: 'numeric' });
    const period = new Intl.DateTimeFormat('en-US', {
        timeZone: 'UTC', month: 'short', day: 'numeric', year: 'numeric'
    }).formatRange(dates[0], dates[last]);
    root.querySelector('#forecast-period').textContent = period;
    root.querySelector('#forecast-rmse').textContent = data.rmse.toFixed(2);
    root.querySelector('#forecast-scope').textContent =
        'Open circles mark partial days · Updated ' + (label(next - 1) + ' at ' + data.asOf.slice(11) + ' PT').replaceAll(' ', '\u00a0');
    slider.max = last;
    slider.value = last;
    root.hidden = false;

    const top = 14;
    const left = 30;
    const peak = rows.reduce((v, day) => Math.max(v, day.actual ?? 0, day.fitted ?? 0, day.predicted ?? 0), 0);
    const step = Math.max(1, Math.ceil(peak / 5));
    const ceiling = 5 * step;
    let width, bottom, spacing, guide, marker;
    const x = i => left + i * spacing;
    const y = value => bottom - (bottom - top) * value / ceiling;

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
        spacing = (width - left - 28) / last;
        svg.replaceChildren();
        const split = x(next - .5);
        const right = x(last) + Math.min(spacing / 2, 10);
        mark('rect', { x: split, y: top, width: right - split, height: bottom - top, fill: '#eaf6f2' });
        mark('line', { x1: split, x2: split, y1: top - 6, y2: bottom, stroke: '#69948b', 'stroke-dasharray': '3 3' });
        for (let v = 0; v <= ceiling; v += step) {
            mark('line', { x1: left, x2: x(last), y1: y(v), y2: y(v), stroke: 'var(--homepage-rule)' });
            mark('text', { x: left - 10, y: y(v) + 4, 'text-anchor': 'end' }, v);
        }
        const ticks = Math.min(last, Math.max(1, Math.floor((width - 58) / 73)));
        for (let j = 0; j <= ticks; j++) {
            const i = Math.round(last * j / ticks);
            mark('text', { x: x(i), y: bottom + 23, 'text-anchor': 'middle' }, label(i));
        }
        function line(column, attrs) {
            const points = rows.flatMap((row, i) => Number.isFinite(row[column]) ?
                [x(i) + ',' + y(row[column])] : []).join(' ');
            mark('polyline', { points, fill: 'none', 'stroke-linejoin': 'round', ...attrs });
        }
        line('fitted', { stroke: 'var(--fitted)', 'stroke-width': 2.75 });
        line('actual', { stroke: 'var(--observed)', 'stroke-width': 2.5 });
        line('predicted', { stroke: 'var(--predicted)', 'stroke-width': 2.75, 'stroke-dasharray': '6 4' });
        history.forEach(({actual}, i) => {
            if (partial(i)) {
                mark('circle', { cx: x(i), cy: y(actual), r: 4, fill: 'white', stroke: 'var(--observed)', 'stroke-width': 2 });
            } else if (spacing > 14) {
                mark('circle', { cx: x(i), cy: y(actual), r: 3.5, fill: 'var(--observed)' });
            }
        });
        forecast.forEach(({predicted}, j) => {
            if (spacing > 12 || j === 0 || j === forecast.length - 1) {
                mark('circle', { cx: x(next + j), cy: y(predicted), r: 3, fill: 'var(--predicted)' });
            }
        });
        guide = mark('line', { y1: top, y2: bottom, stroke: 'currentColor', 'stroke-dasharray': '3 4' });
        marker = mark('circle', { r: 6, fill: 'var(--observed)', stroke: 'white', 'stroke-width': 2 });
        inspect(+slider.value, !tip.hidden);
    }

    function inspect(i, visible = true) {
        const { actual, fitted, predicted } = rows[i];
        const value = actual ?? predicted;
        const values = i >= next ? [label(i), 'Forecast  ' + predicted.toFixed(2)] :
            [label(i) + (partial(i) ? ' · Partial' : ''), 'Observed  ' + actual, 'Fitted  ' + fitted.toFixed(2)];
        slider.value = i;
        slider.setAttribute('aria-valuetext', values.join(', '));
        tip.hidden = !visible;
        guide.style.display = marker.style.display = visible ? '' : 'none';
        if (!visible) return;
        guide.setAttribute('x1', x(i));
        guide.setAttribute('x2', x(i));
        marker.setAttribute('cx', x(i));
        marker.setAttribute('cy', y(value));
        marker.setAttribute('fill', i >= next ? 'var(--predicted)' : 'var(--observed)');
        tip.textContent = values.join('\n');
        const placeRight = x(i) + tip.offsetWidth + 14 < width;
        tip.style.left = Math.max(0, placeRight ? x(i) + 12 : x(i) - tip.offsetWidth - 12) + 'px';
        tip.style.top = Math.max(0, Math.min(y(value) - 36, bottom - tip.offsetHeight)) + 'px';
    }

    function pointer(event) {
        const offset = event.clientX - svg.getBoundingClientRect().left;
        inspect(Math.max(0, Math.min(last, Math.round((offset - left) / spacing))));
    }
    const hide = () => inspect(+slider.value, false);
    // The native slider's track does not align with the inset chart axes.
    // Use SVG coordinates for touch and mouse, and the slider for keyboard input.
    plot.addEventListener('pointermove', pointer);
    plot.addEventListener('pointerdown', pointer);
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
