"""Reduced-motion checks.
usage: python motion_run.py <browser> <outname>
Modes: os = emulate prefers-reduced-motion: reduce; site = localStorage reduce-motion=1 only.
"""
import sys
from lib import *

browser_name, outname = sys.argv[1], sys.argv[2]
MROUTES = SITE_ROUTES.names('motion')
# The site's series of photographs, where it has one (routes.yaml's
# photo-series role): the page whose slideshow must wait to be asked.
# By its path, since a page's name is each site's own.
SERIES = SITE_ROUTES.roles.get('photo-series') and SITE_ROUTES.role('photo-series')
MODES = ('os', 'site', 'none')

PROBE = r"""
() => {
  const ms = s => s.split(',').map(x => x.trim()).map(x => x.endsWith('ms') ? parseFloat(x) : parseFloat(x) * 1000);
  const out = {anim: [], trans: [], scrollBehavior: getComputedStyle(document.documentElement).scrollBehavior};
  const els = [document.documentElement, ...document.querySelectorAll('*')];
  for (const el of els) {
    for (const pseudo of [null, '::before', '::after']) {
      const cs = getComputedStyle(el, pseudo);
      if (cs.animationName !== 'none' && Math.max(...ms(cs.animationDuration)) > 1) {
        out.anim.push((el.tagName + '.' + (el.className && el.className.baseVal === undefined ? el.className : '')).slice(0, 60) + (pseudo || '') + ' ' + cs.animationName + ' ' + cs.animationDuration);
      }
      if (cs.transitionProperty !== 'none' && Math.max(...ms(cs.transitionDuration)) > 1) {
        out.trans.push((el.tagName + '.' + (typeof el.className === 'string' ? el.className : '')).slice(0, 60) + (pseudo || '') + ' ' + cs.transitionProperty.slice(0, 40) + ' ' + cs.transitionDuration);
      }
      if (cs.scrollBehavior === 'smooth' && el !== document.documentElement) out.smooth = (out.smooth || []).concat([el.tagName + '.' + el.className]);
    }
  }
  out.anim = out.anim.slice(0, 10); out.nTrans = out.trans.length; out.trans = out.trans.slice(0, 10);
  // Running Web Animations (script-driven, e.g. element.animate), each
  // with the element it moves. Reduced motion leaves every element a
  // 0.01 ms transition (nav.css), and one of those is `running` for the
  // frame in which a style changed: on a busy machine the sample fell in
  // that frame and read four of them as script animations (2026-12-27).
  // So only what lasts longer than 1 ms counts, as for the two checks
  // above; an animation that repeats for ever lasts for ever.
  const lasts = a => { try { const d = a.effect.getComputedTiming().activeDuration; return typeof d === 'number' ? d : Infinity; } catch (e) { return Infinity; } };
  const moved = a => { const t = a.effect && a.effect.target; return t ? ' on ' + (t.tagName + '.' + (typeof t.className === 'string' ? t.className : '')).slice(0, 60) + (a.effect.pseudoElement || '') : ''; };
  try { out.webAnims = document.getAnimations().filter(a => a.playState === 'running' && lasts(a) > 1).map(a => (a.animationName || a.constructor.name) + ' ' + (a.effect && a.effect.getTiming && a.effect.getTiming().duration) + moved(a)).slice(0, 10); } catch (e) {}
  return out;
}
"""

def visit(page, name, path, mode):
    page.goto(BASE + path, wait_until='load')
    settle(page, 600)
    r = page.evaluate(PROBE)
    if path == SERIES:
        btn = page.query_selector('[data-mode="slideshow"]')
        r['slideshow'] = None   # no button: the test says so
        if btn:
            btn.click(); page.wait_for_timeout(1200)
            r['slideshow'] = page.evaluate("""(() => { const bs = [...document.querySelectorAll('button')].filter(b => /pause|play/i.test(b.getAttribute('aria-label') || b.textContent));
                return bs.map(b => (b.getAttribute('aria-label') || b.textContent).trim()); })()""")
            page.keyboard.press('Escape'); page.wait_for_timeout(300)
    print(name, mode, 'anim', r['anim'][:3], 'nTrans', r['nTrans'], r['trans'][:2], 'sb', r['scrollBehavior'], 'web', r.get('webAnims'), 'smooth', r.get('smooth'), 'ss', r.get('slideshow'), flush=True)
    return r


def variant(mode):
    return Variant(mode, {'viewport': {'width': 1440, 'height': 1000},
                          'reduced_motion': 'reduce' if mode == 'os' else 'no-preference'},
                   ("try { localStorage.setItem('reduce-motion', '1'); } catch (e) {}",) if mode == 'site' else ())


sweep(browser_name, outname, chosen(MROUTES), visit, [variant(mode) for mode in MODES])
