// Definitions on demand: point at a dotted term to read it, click to keep it open. The reader is never moved away unless they ask for the full list.
(() => {
  const el = document.getElementById('dee-defs'); if (!el) return; const D = JSON.parse(el.textContent), tip = document.createElement('div'); tip.className = 'def-tip'; tip.setAttribute('role', 'tooltip'); document.body.append(tip);
  let pinned = false; const at = e => e.target.closest && e.target.closest('[data-def]'), hide = () => { pinned = false; tip.classList.remove('pin'); tip.style.display = 'none'; };
  const show = (t, pin) => {
    const d = D[t.dataset.def]; if (!d) return hide(); pinned = !!pin; tip.classList.toggle('pin', pinned); tip.innerHTML = '<b></b><span></span>' + (pinned ? '<br><a href="#definitions">See all definitions</a>' : ''); tip.children[0].textContent = d[0]; tip.children[1].textContent = d[1]; tip.style.display = 'block';
    const r = t.getBoundingClientRect(), y = r.bottom + 8; tip.style.left = Math.max(8, Math.min(r.left, innerWidth - tip.offsetWidth - 24)) + 'px'; tip.style.top = (y + tip.offsetHeight > innerHeight ? Math.max(8, r.top - tip.offsetHeight - 8) : y) + 'px';
    if (pinned) { const a = tip.querySelector('a'); a.onclick = e => { e.preventDefault(); goTo(t.dataset.def); };
      document.querySelectorAll(`[data-id="${t.dataset.def}"],[data-note="${t.dataset.def}"]`).forEach(n => { const q = n.getBoundingClientRect(); if (q.top > 0 && q.bottom < innerHeight) flash(n.closest('p') || n); }); } };
  const flash = n => { n.classList.remove('flash'); void n.getBoundingClientRect(); n.classList.add('flash'); };
  const goTo = id => { const y = scrollY, g = document.getElementById('def-' + id); hide(); if (!g) return; g.scrollIntoView({ block: 'center', behavior: 'instant' }); flash(g.closest('p') || g); document.querySelectorAll('.def-back').forEach(b => b.remove());
    const b = document.createElement('button'); b.className = 'def-back'; b.textContent = '\u2190 Back to where you were'; b.onclick = () => { scrollTo({ top: y, behavior: 'instant' }); b.remove(); }; document.body.append(b); b.focus({ preventScroll: true }); };
  document.addEventListener('pointerover', e => { if (pinned) return; const t = at(e); t ? show(t) : hide(); });
  document.addEventListener('focusin', e => { const t = at(e); if (t && !pinned) show(t); }); document.addEventListener('focusout', () => { if (!pinned) hide(); }); addEventListener('scroll', hide, { passive: true });
  document.addEventListener('click', e => { const t = at(e); if (t) { e.preventDefault(); e.stopPropagation(); show(t, true); } else if (!tip.contains(e.target)) hide(); }, true);
  document.addEventListener('keydown', e => { if (e.key === 'Escape') hide(); if (e.key === 'Enter') { const t = at(e); if (t) { e.preventDefault(); show(t, true); const a = tip.querySelector('a'); if (a) a.focus({ preventScroll: true }); } } });
})();
