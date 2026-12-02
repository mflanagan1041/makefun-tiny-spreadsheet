import f from'node:fs';
const X=e=>({e}),I=v=>v?.e,NU=X('#NUM!'),VA=X('#VALUE!'),NA=X('#N/A'),RF=X('#REF!'),DZ=X('#DIV/0!'),NM=X('#NAME?'),M=Math,nu=v=>typeof v=='number',st=v=>typeof v=='string',bl=v=>typeof v=='boolean';
const R='\\$?[A-Z]\\$?[1-9]\\d{0,2}',TR=RegExp(`\\s*(?:(\\d+(?:\\.\\d+)?)|"((?:[^"]|"")*)"|(${R}(?::${R})?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))`,'y');
const cell=s=>({c:s.charCodeAt(0)-64,r:+s.slice(1)});
const nm=v=>{if(nu(v))return v;if(v===null)return 0;if(I(v))return v;if(bl(v))return+v;const m=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)\s*$/i.exec(v);return m?m[2]?m[1]/100:+m[1]:VA};
const tx=v=>st(v)?v:v===null?'':I(v)?v:bl(v)?v?'TRUE':'FALSE':''+Number(v.toPrecision(15));
const bo=v=>{if(bl(v)||I(v))return v;if(v===null)return false;if(nu(v))return v!==0;const u=v.toUpperCase();return u=='TRUE'?true:u=='FALSE'?false:VA};
const rk=v=>nu(v)?0:st(v)?1:2,df=v=>nu(v)?0:st(v)?'':false;
const od=(a,b)=>{if(a===null||b===null){if(a===null&&b===null)return 0;if(a===null)a=df(b);else b=df(a)}if(rk(a)!=rk(b))return rk(a)<rk(b)?-1:1;if(rk(a)==1){a=a.toLowerCase();b=b.toLowerCase()}return a<b?-1:a>b?1:0};
const lk=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(x===null||I(x)||rk(x)!=rk(v))continue;const q=od(x,v);if(t==0){if(q==0)return k}else if(t==1?q<=0:q>=0)f=k;else break}return f};
const fin=x=>isFinite(x)?x:NU;
const bn=(p,a,b)=>{
if(p=='&'){const s=tx(a);if(I(s))return s;const t=tx(b);return I(t)?t:s+t}
if(/[=<>]/.test(p)){if(I(a))return a;if(I(b))return b;const o=od(a,b);return p=='='?o==0:p=='<>'?o!=0:p=='<'?o<0:p=='>'?o>0:p=='<='?o<=0:o>=0}
const x=nm(a);if(I(x))return x;const y=nm(b);if(I(y))return y;
if(p=='/'&&y===0)return DZ;
if(p=='^'){if(x===0&&y===0)return NU;if(x===0&&y<0)return DZ}
return fin(p=='+'?x+y:p=='-'?x-y:p=='*'?x*y:p=='/'?x/y:M.pow(x,y))};
const run=text=>{
const at=new Map(),fs=[];
const cv=(c,r)=>{const x=at.get(r*32+c);if(!x)return null;if(!x.a)return x.v;if(x.circ)return X('#CIRC!');if(x.v===undefined){const v=x.a();x.v=v===null?0:v}return x.v};
const cl=q=>{const o=[];for(let r=q.r1;r<=q.r2;r++)for(let c=q.c1;c<=q.c2;c++)o.push(cv(c,r));return o};
const mk=(h,q)=>(h.q=q,h);
const ag=(a,g)=>{const o=[];for(const n of a){const q=n.q;if(q){for(const v of cl(q)){if(I(v))return v;if(nu(v))o.push(v)}}else{const v=nm(n());if(I(v))return v;o.push(v)}}return g(o)};
const sum=x=>fin(x.reduce((s,y)=>s+y,0));
const gi=n=>{const v=nm(n());return I(v)?v:M.trunc(v)};
const sd=(a,left)=>{const t=tx(a[0]());if(I(t))return t;const n=a[1]?gi(a[1]):1;return I(n)?n:n<0?VA:left?t.slice(0,n):n?t.slice(-n):''};
const pt=(a,k)=>{let n=nm(a[0]());if(I(n))return n;n=M.floor(n);if(n<61||n>2958465)return NU;return+new Date((n-25569)*864e5).toISOString().split(/\D/)[k]};
const mm=g=>[0,1/0,a=>ag(a,x=>x.length?x.reduce((m,y)=>g(y,m)?y:m):0)];
const F={
SUM:[0,1/0,a=>ag(a,sum)],
AVERAGE:[0,1/0,a=>ag(a,x=>x.length?fin(sum(x)/x.length):DZ)],
MIN:mm((y,m)=>y<m),
MAX:mm((y,m)=>y>m),
COUNT:[0,1/0,a=>{let n=0;for(const g of a){const q=g.q;if(q)n+=cl(q).filter(nu).length;else{const v=g();if(nu(v)||bl(v)||st(v)&&!I(nm(v)))n++}}return n}],
IF:[2,3,a=>{const c=bo(a[0]());return I(c)?c:c?a[1]():a[2]?a[2]():false}],
VLOOKUP:[3,4,a=>{
const v=a[0]();if(I(v))return v;if(v===null)return NA;const q=a[1].q;if(!q)return VA;
const col=gi(a[2]);if(I(col))return col;
const ap=a[3]?bo(a[3]()):true;if(I(ap))return ap;
if(col<1)return VA;if(col>q.c2-q.c1+1)return RF;
const k=lk(v,cl({...q,c2:q.c1}),+ap);return k<0?NA:cv(q.c1+col-1,q.r1+k)}],
INDEX:[2,3,a=>{
const q=a[0].q;if(!q)return VA;
let r=gi(a[1]),c=1;if(I(r))return r;
if(a[2]){c=gi(a[2]);if(I(c))return c}else if(q.r1==q.r2&&q.c2>q.c1){c=r;r=1}
if(r<1||c<1)return VA;if(r>q.r2-q.r1+1||c>q.c2-q.c1+1)return RF;
return cv(q.c1+c-1,q.r1+r-1)}],
MATCH:[2,3,a=>{
const v=a[0]();if(I(v))return v;if(v===null)return NA;const q=a[1].q;if(!q)return VA;
let t=1;if(a[2]){t=gi(a[2]);if(I(t))return t;t=M.sign(t)}
if(q.r1!=q.r2&&q.c1!=q.c2)return NA;
const k=lk(v,cl(q),t);return k<0?NA:k+1}],
CONCAT:[0,1/0,a=>{let s='';for(const g of a){const q=g.q;for(const v of q?cl(q):[g()]){const t=tx(v);if(I(t))return t;s+=t}}return s}],
LEFT:[1,2,a=>sd(a,1)],
RIGHT:[1,2,a=>sd(a,0)],
LEN:[1,1,a=>{const t=tx(a[0]());return I(t)?t:t.length}],
DATE:[3,3,a=>{
const p=a.map(gi),e=p.find(I);if(e)return e;
const[y,m,d]=p;if(y<1900||y>9999)return NU;
const mo=y*12+m-1,yy=M.floor(mo/12),s=new Date(0).setUTCFullYear(yy,mo-yy*12,1)/864e5+d+25568;
return s>=61&&s<=2958465?s:NU}],
YEAR:[1,1,a=>pt(a,0)],
MONTH:[1,1,a=>pt(a,1)],
DAY:[1,1,a=>pt(a,2)]};
const parse=(s,rs)=>{
const t=[];let a=0,i=0;
while(s.slice(a).trim()){TR.lastIndex=a;t.push(TR.exec(s));a=TR.lastIndex}
const o=()=>t[i]?.[5];
const B=(n,p)=>()=>{let x=n();while(p.includes(o())){const q=t[i++][5],y=x,z=n();x=()=>bn(q,y(),z())}return x};
const pr=()=>{
const m=t[i++];
if(m[1])return()=>+m[1];
if(m[2]!=null)return()=>m[2].replaceAll('""','"');
if(m[3]){const[p,q]=m[3].replaceAll('$','').split(':'),a=cell(p),b=q?cell(q):a,g={c1:M.min(a.c,b.c),r1:M.min(a.r,b.r),c2:M.max(a.c,b.c),r2:M.max(a.r,b.r)};rs.push(g);return mk(q?()=>VA:()=>cv(g.c1,g.r1),g)}
if(m[4]){
const w=m[4].toUpperCase();
if(o()=='('){i++;const x=[];if(o()!=')'){x.push(cmp());while(o()==','){i++;x.push(cmp())}}i++;return()=>{const d=F[w];return!d?NM:x.length<d[0]||x.length>d[1]?VA:d[2](x)}}
return w=='TRUE'||w=='FALSE'?()=>w=='TRUE':()=>NM}
const e=cmp();i++;return e};
const un=()=>{const p=o();if(p=='-'||p=='+'){i++;const x=un();return()=>{const v=x(),y=nm(v);return p=='+'?v:I(y)?y:-y}}return pr()};
const pc=()=>{let x=un();while(o()=='%'){i++;const y=x;x=()=>{const v=nm(y());return I(v)?v:v/100}}return x};
const cmp=B(B(B(B(B(pc,['^']),['*','/']),['+','-']),['&']),['=','<>','<','>','<=','>=']);
return cmp()};
for(const l of text.split('\n')){
if(!l)continue;
const k=l.indexOf('\t'),h=l.slice(0,k),u=l.slice(k+1),x=cell(h);
if(u[0]=='='){x.rs=[];x.a=parse(u.slice(1),x.rs);x.ref=h;fs.push(x)}
else x.v=u[0]=="'"?u.slice(1):u=='TRUE'?true:u=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(u)?+u:u;
at.set(x.r*32+x.c,x)}
const rch=(f,s=new Set)=>{for(const g of fs)f.rs.some(q=>g.c>=q.c1&&g.c<=q.c2&&g.r>=q.r1&&g.r<=q.r2)&&!s.has(g)&&(s.add(g),rch(g,s));return s};
for(const f of fs)f.circ=rch(f).has(f);
return fs.map(f=>{const v=cv(f.c,f.r);return f.ref+'\t'+(I(v)?v.e:bl(v)?v?'TRUE':'FALSE':st(v)?JSON.stringify(v):''+v)+'\n'}).join('')};
const i=process.env.MAKEFUN_INPUT_DIR??'/input',o=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for(const d of f.readdirSync(i)){f.mkdirSync(o+'/'+d,{recursive:true});f.writeFileSync(o+'/'+d+'/values.txt',run(f.readFileSync(i+'/'+d+'/workbook.txt','utf8')))}
