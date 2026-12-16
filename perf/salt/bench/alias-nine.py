from pathlib import Path
from collections import defaultdict
import sys,json,bisect
from audit import read
src=sys.argv[1]
rows=read(src)
by=defaultdict(list)
for name,val in rows.items():
    by[val].append(name)
groups=[names for names in by.values() if len({bisect.bisect_right(['d','h','k','p','python','q','tests','th'],n.split('.')[0]) for n in names})>1]
print('Groups of same outputs in multiple partitions:',len(groups),'rows',sum(map(len,groups)))
print([ns[:4] for ns in groups[:5]])
keep={}
for names in groups:
 for name in names:
    obj=keep
    for n in name.split('.'):obj=obj.setdefault(n,{})
Path(src+'-aliases.json').write_text(json.dumps(keep))
