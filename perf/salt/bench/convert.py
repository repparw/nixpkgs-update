import json,sys
from pathlib import Path
for name in sys.argv[1:]:
    src=Path('full')/name
    with (src/'out').open() as lines,(src/'converted').open('w') as f:
        for line in lines:
            r=json.loads(line)
            assert 'error' not in r and r['outputs']
            assert sorted(r['outputs'])==sorted(r['extraValue']['declared'])
            field=';'.join(('' if key=='out' else key+'=')+value for key,value in sorted(r['outputs'].items()))
            print('.'.join(r['attrPath']),field,file=f)
