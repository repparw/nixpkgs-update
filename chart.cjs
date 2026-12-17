const rows=require("fs").readFileSync(process.argv[2] || "runs.jsonl","utf8").trim().split("\n").map(JSON.parse).filter(x=>x.iteration)
if(rows.length!==36) throw Error("Incomplete results")
const ink='#eef4fa', muted='#b0bece', teal='#52e0be',gray='#90a6c4', line='#304157'
let svg='<svg xmlns="http://www.w3.org/2000/svg" width="1140" height="654" viewBox="0 0 1140 654" font-family="Liberation Sans">'
function box(x,y,w,h,fill,r=0){svg+='<rect x="'+x+'" y="'+y+'" width="'+w+'" height="'+h+'" fill="'+fill+'" rx="'+r+'"/>'}
function text(x,y,str,sz=20,color=ink,bold=false,align='start'){svg+='<text x="'+x+'" y="'+y+'" font-size="'+sz+'" font-weight="'+(bold?'700':'400')+'" text-anchor="'+align+'" fill="'+color+'">'+str+'</text>'}
function stats(g,k,d){const a=g.map(x=>x[k]/d).sort((a,b)=>a-b);return [(a[2]+a[3])/2,a[0],a[5]]}
box(0,0,1140,654,'#101721')
text(38,53,'nixpkgs-update  /  Warm cache replay',34,ink,true)
text(39,91,'Salt 3008.5 → 3008.6    ·    84,718 rows per table    ·    Six runs per version after warm-up',22,muted)
box(38,116,1064,1,line)
text(39,151,'Parser',19,muted)
text(292,151,'Median wall time',19,muted)
text(902,151,'Wall time range',19,muted,false,'end')
text(1101,151,'Peak RSS¹',19,muted,false,'end')
;['noop','pass'].forEach((job,i)=>{
 const y=194+171*i
 text(39,y,i?'Version change   /   7 rebuilds, master':'No change   /   script produced no diff',23,ink,true)
 ;['upstream','single'].forEach((side,j)=>{
   const g=rows.filter(x=>x.case===job && x.side===side)
   const [t,lo,hi]=stats(g,'wall_ms',1000),rss=stats(g,'maxrss_kib',1024)[0]
   const b=y+46+j*46, c=j?teal:gray
   text(39,b,j?'Text parser':'Upstream · 375d2ba',22,j?teal:ink,j)
   box(292,b-16,257,14,'#233040',3)
   box(292,b-16,257*t/11,14,c,3)
   text(683,b,t.toFixed(3)+' s',23,j?teal:ink,true,'end')
   text(902,b,lo.toFixed(3)+'–'+hi.toFixed(3)+' s',21,muted,false,'end')
   text(1101,b,Math.round(rss).toLocaleString('en-US')+' MiB',22,ink,false,'end')
 })
 box(38,y+122,1064,1,line)
})
text(39,533,'Local update-batch with recorded nix-env output. Scripts, builds, tests and review were simulated.',20,ink)
text(39,573,'¹ Median per-run maximum RSS from GNU time. Each run used an isolated Git checkout.',19,muted)
text(39,615,'Ryzen 5 5600X    ·    GHC 9.10.3    ·    1.7 CPU quota    ·    3 GiB memory limit    ·    Swap disabled',19,muted)
console.log(svg+'</svg>')
