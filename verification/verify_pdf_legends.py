#!/usr/bin/env python3
"""Check numeric PDF legend labels against the actual rendered colour ramp.

No plotting source or tile colour is used as the expected legend direction.
Poppler supplies independent text geometry and RGB samples. --negative-controls
also tests original wrong PDFs and an in-memory ramp-only vertical inversion.
"""
import argparse, json, pathlib, re, statistics, subprocess, tempfile
import xml.etree.ElementTree as ET

ROOT = pathlib.Path(__file__).resolve().parent.parent
CASES = [
    ('pairs', 'outputs/figures/fig6_srs.pdf', 'fig6_srs.pdf'),
    ('coverage', 'outputs/figures/FigF4_fresh_cells_all_methods.pdf', 'FigF4_fresh_cells_all_methods.pdf'),
    ('coverage', 'outputs/figures/historical/FigH_cells_sf04.pdf', 'FigH_cells_sf04.pdf'),
]

def labels(pdf, kind, min_x=.86):
    with tempfile.TemporaryDirectory() as td:
        out = pathlib.Path(td) / 'text.html'
        subprocess.run(['pdftotext', '-bbox', str(pdf), str(out)], check=True,
                       stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
        tree = ET.parse(out)
    page = next(e for e in tree.iter() if e.tag.endswith('page'))
    width, height = float(page.attrib['width']), float(page.attrib['height'])
    wanted = {'0', '.3', '.6'} if kind == 'pairs' else {'.25', '.50', '.75', '.95'}
    hits = []
    for e in page.iter():
        if not e.tag.endswith('word') or e.text not in wanted:
            continue
        box = {k: float(e.attrib[k]) for k in ['xMin','xMax','yMin','yMax']}
        if box['xMin'] > min_x * width and box['yMax'] < .75 * height:
            hits.append(dict(text=e.text, **box))
    if set(x['text'] for x in hits) != wanted or len(hits) != len(wanted):
        raise ValueError('legend numeric labels missing/ambiguous: ' + str(hits))
    return width, height, hits

def ppm(path):
    data = pathlib.Path(path).read_bytes()
    match = re.match(rb'P6\s+(\d+)\s+(\d+)\s+255\s', data)
    if not match:
        raise ValueError('expected an 8-bit RGB PPM')
    w, h = map(int, match.groups()); raw = bytearray(data[match.end():])
    if len(raw) != w*h*3:
        raise ValueError('unexpected PPM data length')
    return w, h, raw

def inspect_raster(pdf, kind, raster, flip_ramp=False, min_x=.86):
    pw, ph, words = labels(pdf, kind, min_x=min_x)
    w, h, raw = raster
    sx, sy = w/pw, h/ph
    left = min(t['xMin'] for t in words)
    ys = {t['text']:round((t['yMin']+t['yMax'])/2*sy) for t in words}
    lo, hi = min(ys.values()), max(ys.values())
    # The bar is immediately left of the rightmost numeric labels. Select its
    # centre from chroma along the full bar, excluding label glyphs and panels.
    xmin, xmax = round((left-14)*sx), round((left-2)*sx)
    def pixel(x,y):
        i=(y*w+x)*3;return tuple(raw[i:i+3])
    def chroma(x):
        return sum(max(pixel(x,y))-min(pixel(x,y)) for y in range(lo,hi+1))
    scores=[(chroma(x),x) for x in range(xmin,xmax+1)]
    peak=max(v for v,x in scores)
    cols=[x for v,x in scores if v >= .95*peak]
    if peak < 100 or not cols:
        raise ValueError('no coloured legend ramp beside the numeric labels')
    x=cols[len(cols)//2]
    if flip_ramp:
        # Plant a real pixel mutation in the ramp only, then run the ordinary
        # inspector on that changed raster. PDF labels, tiles and all pixels
        # outside this bar rectangle are untouched.
        bar_cols=[xx for value,xx in scores if value >= .15*peak]
        x0,x1=min(bar_cols),max(bar_cols)+1
        changed=bytearray(raw)
        for yy in range(lo,hi+1):
            dst=(yy*w+x0)*3; src=((lo+hi-yy)*w+x0)*3
            changed[dst:dst+(x1-x0)*3]=raw[src:src+(x1-x0)*3]
        result=inspect_raster(pdf,kind,(w,h,changed),min_x=min_x)
        result['ramp_only_inverted']=True
        result['mutation_pixel_rectangle']=[x0,lo,x1,hi+1]
        return result
    samples={}
    for text,y in ys.items():
        rgb=tuple(round(statistics.median(pixel(xx,yy)[c]
                    for xx in range(x-1,x+2) for yy in range(y-1,y+2)))
                  for c in range(3))
        samples[text]=rgb
    # Qualitative numeric mapping, deliberately independent of source palette.
    if kind == 'pairs':
        high=samples['.6'];mid=samples['.3'];low=samples['0']
        ok=high[2]-high[0] > 25 and mid[2]-mid[0] > 10 and abs(low[2]-low[0]) < 30
    else:
        high=samples['.95'];low=samples['.25']
        ok=high[2]-high[0] > 15 and low[0]-low[2] > 40
    return dict(pdf=pdf.name, kind=kind, passed=ok, numeric_label_rgb=samples,
                bar_x_normalized=x/w, label_y_normalized={k:v/h for k,v in ys.items()},
                ramp_only_inverted=flip_ramp)

def check(pdf,kind,negative=False):
    with tempfile.TemporaryDirectory() as td:
        pref=pathlib.Path(td)/'render'
        subprocess.run(['pdftoppm','-r','150','-singlefile',str(pdf),str(pref)],
                       check=True,stdout=subprocess.DEVNULL,stderr=subprocess.PIPE)
        return inspect_raster(pdf,kind,ppm(pref.with_suffix('.ppm')),negative)

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--negative-controls', action='store_true')
    parser.add_argument('--json')
    args=parser.parse_args(); results=[]
    for kind,rel,fixture in CASES:
        pdf=ROOT/rel;r=check(pdf,kind);results.append(r)
        print(('PASS' if r['passed'] else 'FAIL')+' numeric legend '+pdf.name+' '+str(r['numeric_label_rgb']))
        if args.negative_controls:
            old=check(ROOT/'verification/fixtures/legend-inverted'/fixture,kind)
            results.append(dict(control='original inverted PDF',expected_failure=True,**old))
            mutated=check(pdf,kind,negative=True)
            results.append(dict(control='ramp-only inversion, labels and tiles unchanged',expected_failure=True,**mutated))
            print(('PASS' if not old['passed'] and not mutated['passed'] else 'FAIL')+' negative legend controls '+fixture)
    passed=all(r['passed'] != r.get('expected_failure',False) for r in results)
    if args.json:
        pathlib.Path(args.json).write_text(json.dumps(dict(passed=passed,checks=results),indent=2)+'\n')
    return 0 if passed else 1

if __name__=='__main__':
    raise SystemExit(main())
