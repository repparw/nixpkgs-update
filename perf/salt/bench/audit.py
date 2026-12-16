import json,sys,time,hashlib
from pathlib import Path
def read(name):
    d=Path('full')/name
    stats=(d/'time').read_text().splitlines()[-1].split()
    assert stats[-1]=='0',(name,stats)
    start=time.monotonic()
    errors=[];rows={}
    with (d/'out').open() as f:
        for line in f:
            if line.startswith('{'):
                r=json.loads(line)
                key='.'.join(r['attrPath'])
                if 'error' in r:
                    errors.append((key,r['error'][-240:]));continue
                o=r['outputs']
                if sorted(r['extraValue']['declared'])!=sorted(o) or any(not v for v in o.values()):
                    errors.append((key,'incomplete'));continue
                fields=';'.join(('' if n=='out' else n+'=')+v for n,v in sorted(o.items()))
            else:
                key,fields=line.split()
            assert key not in rows and fields,key
            rows[key]=fields
    sec=time.monotonic()-start
    digest=hashlib.sha256(json.dumps(rows,sort_keys=True).encode()).hexdigest()
    print(name,len(rows),sum(s.count(';')+1 for s in rows.values()),'errors',len(errors),'digest',digest[:16],'parse',round(sec,3),'wall',stats[0],'cpu',round(float(stats[1])+float(stats[2]),2),'peak GiB',round(int((d/'peak').read_text())/2**30,2),flush=True)
    if errors:
        (d/'bad.json').write_text(json.dumps(errors,indent=2))
        print(errors[:2])
        raise RuntimeError(f"{name}: {len(errors)} invalid records")
    assert rows, name
    return rows
def compare(a,b):
    extra=sorted(set(b)-set(a)); missing=sorted(set(a)-set(b)); changed=sorted(k for k in a.keys()&b.keys() if a[k]!=b[k])
    print('extra',len(extra),extra[:12],'missing',len(missing),missing[:12],'changed',len(changed),changed[:12])
    packages={k.rpartition('.')[0] for k in a if a[k]!=b.get(k)}
    print('old minus new',len(packages), 'reject' if not packages else 'staging' if len(packages)>500 else 'staging-nixos' if any('nixosTests.simple-container' in p or 'nixosTests.simple-vm' in p for p in packages) else 'master')
if __name__=='__main__':
    a=read(sys.argv[1])
    for name in sys.argv[2:]:
        b=read(name)
        compare(a,b)
        if name.split("-")[0] == sys.argv[1].split("-")[0]:assert a==b
