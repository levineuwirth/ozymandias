"""axe-core per route x viewport x theme.
usage: python axe_run.py <browser> <outname> <themes comma> <viewports comma e.g. 1440x1000,375x812> [--text-size=29] [route ...]
"""
import sys
from lib import *

browser_name, outname, themes, vps = sys.argv[1], sys.argv[2], sys.argv[3].split(','), sys.argv[4].split(',')
opts, routes = options(sys.argv[5:])
only = set(routes)
TEXT_SIZE = int(opts['text-size']) if 'text-size' in opts else None

AXE_OPTS = {
    'runOnly': {'type': 'tag', 'values': ['wcag2a', 'wcag2aa', 'wcag21a', 'wcag21aa', 'wcag22aa', 'best-practice']},
    'resultTypes': ['violations'],
}

def summarize(viol):
    out = []
    for v in viol:
        nodes = []
        for n in v['nodes'][:4]:
            d = {'target': n['target'], 'html': n['html'][:160]}
            if v['id'] == 'color-contrast':
                for a in n.get('any', []):
                    if a.get('data'):
                        dd = a['data']
                        d['contrast'] = {k: dd.get(k) for k in ('fgColor', 'bgColor', 'contrastRatio', 'fontSize', 'fontWeight', 'expectedContrastRatio')}
            nodes.append(d)
        out.append({'id': v['id'], 'impact': v['impact'], 'count': len(v['nodes']), 'help': v['help'], 'nodes': nodes})
    return out

# PDF.js's viewer is a vendored application, not the site's markup; the
# CSP sweep loads it (tests/test_browser_csp.py).
SKIP = SITE_ROUTES.names('axe-skip')

def visit(page, name, path, label):
    page.goto(BASE + path, wait_until='load', timeout=30000)
    settle(page, 1200)
    page.add_script_tag(path=AXE)
    found = summarize(page.evaluate('opts => axe.run(document, opts)', AXE_OPTS)['violations'])
    print(f'{name}|{label}', len(found), [(v['id'], v['count']) for v in found], flush=True)
    return found


def variant(theme, vp):
    w, h = map(int, vp.split('x'))
    return Variant(f'{vp}|{theme}',
                   {'viewport': {'width': w, 'height': h}, 'bypass_csp': True, 'reduced_motion': 'reduce'},
                   (THEME_INIT % theme, *([TEXT_SIZE_INIT % TEXT_SIZE] if TEXT_SIZE else [])))


sweep(browser_name, outname, chosen(only=only, skip=SKIP), visit,
      [variant(theme, vp) for theme in themes for vp in vps])
