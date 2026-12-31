// Graphix 1.0 landing page interactions: tabs, copy buttons, and live dataflow graph explorer.
document.addEventListener('DOMContentLoaded', () => {
    const reducedMotion = window.matchMedia('(prefers-reduced-motion: reduce)').matches;

    // 1. Scoped tab switching (pill tabs + underline tabs)
    document.querySelectorAll('[data-tab-trigger]').forEach((button) => {
        button.addEventListener('click', () => {
            const tabId = button.getAttribute('data-tab-trigger');
            const groupName = button.getAttribute('data-tab-group');
            const triggers = document.querySelectorAll(`[data-tab-trigger][data-tab-group="${groupName}"]`);
            const panes = document.querySelectorAll(`.tab-pane[data-tab-group="${groupName}"]`);

            triggers.forEach((btn) => {
                btn.classList.remove('active');
                btn.setAttribute('aria-selected', 'false');
            });
            panes.forEach((pane) => pane.classList.remove('active'));

            button.classList.add('active');
            button.setAttribute('aria-selected', 'true');
            const target = document.getElementById(tabId);
            if (target) target.classList.add('active');
        });

        button.addEventListener('keydown', (e) => {
            const groupName = button.getAttribute('data-tab-group');
            const triggers = Array.from(
                document.querySelectorAll(`[data-tab-trigger][data-tab-group="${groupName}"]`)
            );
            const idx = triggers.indexOf(button);
            let next = null;
            if (e.key === 'ArrowRight' || e.key === 'ArrowDown') {
                e.preventDefault();
                next = triggers[(idx + 1) % triggers.length];
            } else if (e.key === 'ArrowLeft' || e.key === 'ArrowUp') {
                e.preventDefault();
                next = triggers[(idx - 1 + triggers.length) % triggers.length];
            }
            if (next) {
                next.focus();
                next.click();
            }
        });
    });

    // 2. Copy buttons for commands and code blocks
    document.querySelectorAll('[data-copy], [data-copy-target]').forEach((btn) => {
        btn.addEventListener('click', async () => {
            let text = btn.getAttribute('data-copy');
            if (!text) {
                const targetId = btn.getAttribute('data-copy-target');
                const el = targetId ? document.getElementById(targetId) : null;
                text = el ? el.textContent.trim() : '';
            }
            if (!text) return;

            const original = btn.textContent;
            try {
                await navigator.clipboard.writeText(text);
                btn.textContent = 'Copied';
                btn.classList.add('copied');
                setTimeout(() => {
                    btn.textContent = original;
                    btn.classList.remove('copied');
                }, 1500);
            } catch {
                // Fallback when clipboard API is unavailable (e.g. file://)
                const area = document.createElement('textarea');
                area.value = text;
                area.style.position = 'fixed';
                area.style.opacity = '0';
                document.body.appendChild(area);
                area.select();
                document.execCommand('copy');
                document.body.removeChild(area);
                btn.textContent = 'Copied';
                btn.classList.add('copied');
                setTimeout(() => {
                    btn.textContent = original;
                    btn.classList.remove('copied');
                }, 1500);
            }
        });
    });

    // 3. Interactive Dataflow & Cranelift JIT Fusion Explorer
    const stage = document.getElementById('df-stage');
    const terminal = document.getElementById('df-terminal');
    const tickBtn = document.getElementById('df-tick');
    const autoBtn = document.getElementById('df-auto');
    const resetBtn = document.getElementById('df-reset');
    const fuseBtn = document.getElementById('df-fuse');
    const cycleEl = document.getElementById('df-cycle');
    const outputEl = document.getElementById('df-output');
    const termCycleEl = document.getElementById('df-term-cycle');
    const termMetaEl = document.getElementById('df-term-meta');
    const modeEl = document.getElementById('df-mode');
    const captionEl = document.getElementById('df-caption');

    if (stage && tickBtn && autoBtn && fuseBtn) {
        let cycle = 1;
        let celsius = 20;
        let fused = true;
        let autoTimer = null;
        let waveTimers = [];

        const vals = {
            timer: document.getElementById('val-timer'),
            count: document.getElementById('val-count'),
            mul: document.getElementById('val-mul'),
            div: document.getElementById('val-div'),
            add: document.getElementById('val-add'),
            text: document.getElementById('val-text'),
        };

        const nodes = {
            timer: document.getElementById('node-timer'),
            count: document.getElementById('node-count'),
            mul: document.getElementById('node-mul'),
            div: document.getElementById('node-div'),
            add: document.getElementById('node-add'),
            text: document.getElementById('node-text'),
        };

        const edges = {
            e1: document.getElementById('edge-1'),
            e2: document.getElementById('edge-2'),
            e3: document.getElementById('edge-3'),
            e4: document.getElementById('edge-4'),
            e5: document.getElementById('edge-5'),
            fb: document.getElementById('edge-fb'),
        };

        const lines = {
            timer: document.getElementById('df-line-timer'),
            count: document.getElementById('df-line-count'),
            connect: document.getElementById('df-line-connect'),
            kernel: document.getElementById('df-line-kernel'),
            text: document.getElementById('df-line-text'),
        };

        const updateModeUI = () => {
            stage.classList.toggle('fused', fused);
            fuseBtn.classList.toggle('active', fused);
            fuseBtn.setAttribute('aria-pressed', String(fused));
            fuseBtn.textContent = fused ? 'Cranelift JIT: Fused' : 'Cranelift JIT: Node-Walk';
            if (modeEl) {
                modeEl.textContent = fused ? '3 nodes (1 native kernel)' : '6 nodes (interpreter)';
                modeEl.className = fused ? 'val-amber' : 'val-teal';
            }
            if (captionEl) {
                captionEl.innerHTML = fused
                    ? 'Cranelift automatically collapses pure arithmetic <code>(c * 9) / 5 + 32</code> into one native kernel — no annotations needed, same cycle, zero intermediate node overhead.'
                    : 'Every operator runs as its own graph node in the canonical node-walk evaluator — identical results, one cycle at a time.';
            }
            ['mul', 'div', 'add'].forEach((k) => {
                if (nodes[k]) nodes[k].classList.toggle('fused-child', fused);
            });
        };

        const clearHot = () => {
            waveTimers.forEach(clearTimeout);
            waveTimers = [];
            Object.values(nodes).forEach((n) => n && n.classList.remove('hot'));
            Object.values(edges).forEach((e) => e && e.classList.remove('hot'));
            Object.values(lines).forEach((l) => l && l.classList.remove('hot', 'hot-amber'));
            stage.classList.remove('kernel-hot');
            terminal?.classList.remove('hot');
        };

        const renderAll = (metaText) => {
            const mul = celsius * 9;
            const div = Math.trunc(mul / 5);
            const f = div + 32;
            const plain = `${celsius}°C -> ${f}°F`;
            if (vals.timer) vals.timer.textContent = `tick #${cycle}`;
            if (vals.count) vals.count.textContent = `${celsius}°C`;
            if (vals.mul) vals.mul.textContent = `${mul}`;
            if (vals.div) vals.div.textContent = `${div}`;
            if (vals.add) vals.add.textContent = `${f}°F`;
            if (vals.text) vals.text.textContent = `"${plain}"`;
            if (cycleEl) cycleEl.textContent = String(cycle);
            if (outputEl) outputEl.textContent = plain;
            if (termCycleEl) termCycleEl.textContent = `cycle ${cycle}`;
            if (termMetaEl && metaText) termMetaEl.textContent = metaText;
        };

        const pulseStep = (delay, fn) => {
            if (reducedMotion) {
                fn();
            } else {
                waveTimers.push(setTimeout(fn, delay));
            }
        };

        const stepCycle = () => {
            // Flush any previous in-flight cycle cleanly before starting the next.
            clearHot();
            renderAll();

            const wrapped = celsius === 32;
            cycle += 1;
            celsius = wrapped ? 20 : celsius + 2;

            const cNow = celsius;
            const cycNow = cycle;
            const mul = cNow * 9;
            const div = Math.trunc(mul / 5);
            const f = div + 32;
            const plain = `${cNow}°C -> ${f}°F`;
            const modeDesc = fused ? '3 nodes · 1 native kernel' : '6 nodes · node-walk';
            const wrapNote = wrapped ? ' · wrapped 32 -> 20' : '';

            pulseStep(0, () => {
                if (vals.timer) vals.timer.textContent = `tick #${cycNow}`;
                if (cycleEl) cycleEl.textContent = String(cycNow);
                nodes.timer?.classList.add('hot');
                edges.e1?.classList.add('hot');
                lines.timer?.classList.add('hot');
            });

            pulseStep(120, () => {
                if (vals.count) vals.count.textContent = `${cNow}°C`;
                nodes.count?.classList.add('hot');
                edges.fb?.classList.add('hot');
                edges.e2?.classList.add('hot');
                lines.count?.classList.add('hot');
                lines.connect?.classList.add('hot');
            });

            const commitTerminal = () => {
                if (vals.text) vals.text.textContent = `"${plain}"`;
                if (outputEl) outputEl.textContent = plain;
                if (termCycleEl) termCycleEl.textContent = `cycle ${cycNow}`;
                if (termMetaEl) termMetaEl.textContent = `tui::text · ${modeDesc}${wrapNote}`;
                nodes.text?.classList.add('hot');
                lines.text?.classList.add('hot');
                terminal?.classList.add('hot');
            };

            if (fused) {
                pulseStep(240, () => {
                    if (vals.mul) vals.mul.textContent = `${mul}`;
                    if (vals.div) vals.div.textContent = `${div}`;
                    if (vals.add) vals.add.textContent = `${f}°F`;
                    stage.classList.add('kernel-hot');
                    nodes.mul?.classList.add('hot');
                    nodes.div?.classList.add('hot');
                    nodes.add?.classList.add('hot');
                    edges.e3?.classList.add('hot');
                    edges.e4?.classList.add('hot');
                    edges.e5?.classList.add('hot');
                    lines.kernel?.classList.add('hot-amber');
                });
                pulseStep(400, commitTerminal);
                pulseStep(920, clearHot);
            } else {
                pulseStep(240, () => {
                    if (vals.mul) vals.mul.textContent = `${mul}`;
                    nodes.mul?.classList.add('hot');
                    edges.e3?.classList.add('hot');
                    lines.kernel?.classList.add('hot');
                });
                pulseStep(360, () => {
                    if (vals.div) vals.div.textContent = `${div}`;
                    nodes.div?.classList.add('hot');
                    edges.e4?.classList.add('hot');
                });
                pulseStep(480, () => {
                    if (vals.add) vals.add.textContent = `${f}°F`;
                    nodes.add?.classList.add('hot');
                    edges.e5?.classList.add('hot');
                });
                pulseStep(620, commitTerminal);
                pulseStep(1120, clearHot);
            }
        };

        const setAuto = (on) => {
            if (autoTimer) {
                clearInterval(autoTimer);
                autoTimer = null;
            }
            autoBtn.classList.toggle('active-teal', on);
            autoBtn.setAttribute('aria-pressed', String(on));
            autoBtn.textContent = on ? 'Auto-Tick: On' : 'Auto-Tick: Off';
            if (on) {
                autoTimer = setInterval(stepCycle, 1600);
            }
        };

        tickBtn.addEventListener('click', stepCycle);

        fuseBtn.addEventListener('click', () => {
            fused = !fused;
            updateModeUI();
        });

        autoBtn.addEventListener('click', () => setAuto(!autoTimer));

        resetBtn?.addEventListener('click', () => {
            setAuto(false);
            clearHot();
            cycle = 1;
            celsius = 20;
            renderAll('tui::text · waiting for next tick');
        });

        renderAll('tui::text · waiting for next tick');
        updateModeUI();
    }
});
