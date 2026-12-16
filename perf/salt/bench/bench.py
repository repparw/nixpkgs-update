import json, resource, subprocess, sys, time, shutil, hashlib, os, statistics
from pathlib import Path
root=Path.cwd()
nej=Path('../nej.path').read_text().strip()
args=['--arg','path',str(root/'tree'),'--arg','checkMeta','true','--show-trace']
before='990177a0839e0aabf3a3f28f71be2bdc8c4d3624'
after='7cd98d60280a662ac98d0130c99fce38d04b3ecc'
def setrev(rev):
    shutil.copyfile(rev+'.nix','tree/pkgs/by-name/sa/salt/package.nix')
def decode(out,k):
    rows={}
    for line in out.splitlines():
        if k==0:
            name,outputs=line.split()
            pairs=[o.split('=',1) if '=' in o else ['out',o] for o in outputs.split(';')]
            outputs=dict(pairs)
            assert len(outputs)==len(pairs)
        else:
            j=json.loads(line)
            assert 'error' not in j,(j['attr'],j.get('error','')[-500:])
            name='.'.join(j['attrPath'])
            outputs=j['outputs']
            assert sorted(outputs)==sorted(j['extraValue']['declared']),name
        assert name not in rows and outputs and all(x and x.startswith('/nix/store/') for x in outputs.values()),name
        rows[name]=outputs
    assert 'salt.x86_64-linux' in rows
    return rows
def cpu():
    r=resource.getrusage(resource.RUSAGE_CHILDREN)
    return r.ru_utime+r.ru_stime
def run(k,tag,profile=False):
    cmd=['nix-env','-f','subset.nix','-qaP','--no-name','--out-path',*args] if k==0 else [nej,'--workers',str(k),'--max-memory-size','1500','--no-instantiate','--select',Path('../wrapper.nix').read_text(),'--apply','drv: { declared = drv.outputs or [ "out" ]; }',*args,'./subset.nix']
    c=cpu(); start=time.monotonic()
    if profile: cmd=['/run/current-system/sw/bin/time','-v','-o',f'profile{k}.txt',*cmd]
    r=subprocess.run(cmd,capture_output=True,text=True,timeout=45)
    proc=time.monotonic()-start; cp=cpu()-c
    if r.stderr:Path(f'{tag}.{k}.err').write_text(r.stderr)
    assert r.returncode==0,(r.returncode,r.stderr[-650:])
    rows=decode(r.stdout,k)
    wall=time.monotonic()-start
    stats=dict(tag=tag,mode=k,wall=wall,cpu=cp,parse=wall-proc,rows=len(rows),outputs=sum(map(len,rows.values())),bytes=len(r.stdout),digest=hashlib.sha256(json.dumps(rows,sort_keys=True).encode()).hexdigest())
    print(json.dumps(stats),flush=True)
    return rows
def check(a,b):
    delta=[n for n in set(a)|set(b) if a.get(n)!=b.get(n)]
    assert not delta,(len(delta),delta[:10])
def main():
    setrev(before)
    base=run(0,'before',True)
    for k in [1,2]:check(base,run(k,'before',True))
    Path('before.json').write_text(json.dumps(base,sort_keys=True))
    setrev(after)
    edited=run(0,'warmup')
    Path('after.json').write_text(json.dumps(edited,sort_keys=True))
    changed=[n for n in base if base[n]!=edited.get(n)]
    assert changed==['salt.x86_64-linux'] and base.keys()==edited.keys(),changed
    for k in (2,1):check(edited,run(k,'warmup'))
    for i,order in enumerate([(0,1,2),(2,1,0),(1,2,0),(0,2,1),(2,0,1),(1,0,2)]):
        for k in order:check(edited,run(k,i))
if __name__=='__main__': main()
