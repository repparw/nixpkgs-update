from pathlib import Path
import json,statistics as s
results=[json.loads(x) for x in Path('results.jsonl').read_text().splitlines()]
assert len(results)==24 and len(set(x['digest'] for x in results[3:]))==1
for mode in range(3):
    ms=[r for r in results if r['mode']==mode and type(r['tag'])==int]
    assert len(ms)==6
    print(mode,ms[0]['rows'],ms[0]['outputs'])
    for k in ['wall','cpu','parse','bytes']:
        xs=[r[k] for r in ms]
        print(k,*(round(f(xs),5) for f in [min,s.median,max]))
