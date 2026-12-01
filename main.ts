import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const N=v=>['n',v],S=v=>['s',v],B=v=>['b',v],E=v=>['e',v],Z=['z'];
const ER='#VALUE!',NU='#NUM!',DI='#DIV/0!',NA='#N/A',RF='#REF!',CI='#CIRC!',NM='#NAME?';
const L=c=>String.fromCharCode(64+c),D0=Date.UTC(1899,11,31),bad=v=>Array.isArray(v);
function tn(v){if(v[0]==='n')return v[1];if(v[0]==='b')return v[1]?1:0;if(v[0]==='z')return 0;if(v[0]==='e')return v;let s=v[1].trim();if(!/^[+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?%?$/.test(s))return E(ER);let x=parseFloat(s.replace(/%$/,''));return s.endsWith('%')?x/100:x}
function tt(v){if(v[0]==='s')return v[1];if(v[0]==='z')return'';if(v[0]==='b')return v[1]?'TRUE':'FALSE';if(v[0]==='e')return v;return String(Number(v[1].toPrecision(15)))}
function tb(v){if(v[0]==='b')return v[1];if(v[0]==='n')return v[1]!==0;if(v[0]==='z')return false;if(v[0]==='e')return v;let s=v[1].toLowerCase();if(s==='true')return true;if(s==='false')return false;return E(ER)}
function cmp(a,b){let R={n:0,s:1,b:2};if(a[0]!==b[0])return R[a[0]]-R[b[0]];if(a[0]==='n')return a[1]<b[1]?-1:a[1]>b[1]?1:0;if(a[0]==='s'){let x=a[1].toLowerCase(),y=b[1].toLowerCase();return x<y?-1:x>y?1:0}return a[1]===b[1]?0:a[1]?1:-1}
function tok(s){let T=[],i=0;while(i<s.length){let c=s[i];if(c===' '){i++;continue}
if(c>='0'&&c<='9'||c==='.'&&s[i+1]>='0'&&s[i+1]<='9'){let m=/^\d+(\.\d*)?|^\.\d+/.exec(s.slice(i));T.push(['num',+m[0]]);i+=m[0].length;continue}
if(c==='"'){let j=i+1,v='';while(j<s.length){if(s[j]==='"'){if(s[j+1]==='"'){v+='"';j+=2}else break}else{v+=s[j];j++}}T.push(['str',v]);i=j+1;continue}
if(c==='$'||c>='A'&&c<='Z'||c>='a'&&c<='z'){let j=i;if(s[j]==='$')j++;let k=j;while(k<s.length&&/[A-Za-z]/.test(s[k]))k++;let U=s.slice(j,k).toUpperCase();let d=k;if(s[d]==='$')d++;let r=d;while(r<s.length&&/[0-9]/.test(s[r]))r++;if(U.length===1&&r>d){T.push(['ref',U,+s.slice(d,r)]);i=r;continue}T.push(['id',s.slice(i,r).replace(/\$/g,'').toUpperCase()]);i=r;continue}
if(s.startsWith('<=',i)||s.startsWith('>=',i)||s.startsWith('<>',i)){T.push(['op',s.slice(i,i+2)]);i+=2;continue}
T.push(['op',c]);i++}return T}
function parse(s){let T=tok(s),p=0;
const at=(...o)=>{let t=T[p];return t&&t[0]==='op'&&o.includes(t[1])};
function pc(){let x=pj();while(at('=','<>','<','>','<=','>=')){let o=T[p++][1],y=pj();x=['cmp',o,x,y]}return x}
function pj(){let x=pa();while(at('&')){p++;x=['cat',x,pa()]}return x}
function pa(){let x=pm();while(at('+','-')){let o=T[p++][1];x=['add',o,x,pm()]}return x}
function pm(){let x=pw();while(at('*','/')){let o=T[p++][1];x=['mul',o,x,pw()]}return x}
function pw(){let x=pu();while(at('^')){p++;x=['pow',x,pu()]}return x}
function pu(){if(at('-')){p++;return['neg',pu()]}if(at('+')){p++;return pu()}return pp()}
function pp(){let x=pf();while(at('%')){p++;x=['pct',x]}return x}
function pf(){let t=T[p++];if(!t)return['name','?'];
if(t[0]==='num')return['num',t[1]];if(t[0]==='str')return['str',t[1]];
if(t[0]==='ref'){if(at(':')){p++;let u=T[p++];let c1=t[1].charCodeAt(0)-64,r1=t[2],c2=u[1].charCodeAt(0)-64,r2=u[2];return['range',Math.min(c1,c2),Math.min(r1,r2),Math.max(c1,c2),Math.max(r1,r2)]}return['ref',t[1],t[2]]}
if(t[0]==='id'){if(at('(')){p++;let a=[];if(!at(')')){for(;;){a.push(pc());if(at(',')){p++;continue}break}}p++;return['call',t[1],a]}if(t[1]==='TRUE')return['bool',true];if(t[1]==='FALSE')return['bool',false];return['name',t[1]]}
if(t[1]==='('){let x=pc();p++;return['paren',x]}return['name','?']}
return pc()}
function walk(n,a){if(!Array.isArray(n))return;if(n[0]==='ref'){a.push(n[1]+n[2]);return}if(n[0]==='range'){for(let r=n[2];r<=n[4];r++)for(let c=n[1];c<=n[3];c++)a.push(L(c)+r);return}for(let i=1;i<n.length;i++){let x=n[i];if(Array.isArray(x)){if(typeof x[0]==='string')walk(x,a);else for(const y of x)walk(y,a)}}}
function solve(txt){let M=new Map(),ord=[];
for(const l of txt.split('\n')){if(!l)continue;let t=l.indexOf('\t'),r=l.slice(0,t),c=l.slice(t+1);
if(c[0]==='='){M.set(r,{f:parse(c.slice(1))});ord.push(r)}
else if(c[0]==="'")M.set(r,{v:S(c.slice(1))});
else if(c==='TRUE')M.set(r,{v:B(true)});
else if(c==='FALSE')M.set(r,{v:B(false)});
else if(/^-?\d+(\.\d+)?$/.test(c))M.set(r,{v:N(+c)});
else M.set(r,{v:S(c)})}
let F=new Set(ord),G=new Map();
for(const k of F){let a=[];walk(M.get(k).f,a);G.set(k,a.filter(x=>F.has(x)))}
let C=new Set();
for(const k of F){let s=new Set(),q=[...G.get(k)];while(q.length){let x=q.pop();if(x===k){C.add(k);break}if(s.has(x))continue;s.add(x);q.push(...G.get(x))}}
let V=new Map();
function cell(k){if(V.has(k))return V.get(k);let c=M.get(k);if(!c)return Z;if(!c.f)return c.v;if(C.has(k)){let e=E(CI);V.set(k,e);return e}let v;try{v=ev(c.f)}catch(e){v=e}V.set(k,v);return v}
function E1(x){let v=ev(x);if(v[0]==='e')throw v;return v}
function ck(x){if(x[0]==='ref')return[x[1]+x[2]];let ks=[];for(let r=x[2];r<=x[4];r++)for(let c=x[1];c<=x[3];c++)ks.push(L(c)+r);return ks}
function iv(x){let v=E1(x);v=tn(v);if(bad(v))return v;return Math.trunc(v)}
function lk(v,cs,ty){let b=-1;for(let i=0;i<cs.length;i++){let c=cs[i];if(c[0]==='z'||c[0]==='e'||c[0]!==v[0])continue;let d=cmp(c,v);if(ty===0){if(d===0)return i}else if(ty===1){if(d>0)break;b=i}else{if(d<0)break;b=i}}return b}
function rg(t){if(t[0]==='ref'){let c=t[1].charCodeAt(0)-64;return[c,t[2],c,t[2]]}return[t[1],t[2],t[3],t[4]]}
function ev(n){let k=n[0];
if(k==='num')return N(n[1]);if(k==='str')return S(n[1]);if(k==='bool')return B(n[1]);if(k==='name')return E(NM);
if(k==='ref')return cell(n[1]+n[2]);if(k==='range')return E(ER);if(k==='paren')return ev(n[1]);
if(k==='pct'){let v=tn(E1(n[1]));return bad(v)?v:N(v/100)}
if(k==='neg'){let v=tn(E1(n[1]));return bad(v)?v:N(v===0?0:-v)}
if(k==='pow'){let a=tn(E1(n[1])),b=tn(E1(n[2]));if(bad(a))return a;if(bad(b))return b;if(a===0&&b===0)return E(NU);if(a===0&&b<0)return E(DI);let p=a**b;if(p!==p||!isFinite(p))return E(NU);return N(p)}
if(k==='add'||k==='mul'){let a=tn(E1(n[2])),b=tn(E1(n[3]));if(bad(a))return a;if(bad(b))return b;let o=n[1],r;if(o==='+')r=a+b;else if(o==='-')r=a-b;else if(o==='*')r=a*b;else{if(b===0)return E(DI);r=a/b}if(!isFinite(r))return E(NU);return N(r)}
if(k==='cat')return S(tt(E1(n[1]))+tt(E1(n[2])));
if(k==='cmp'){let a=E1(n[2]),b=E1(n[3]);
if(a[0]==='z')a=b[0]==='n'?N(0):b[0]==='s'?S(''):b[0]==='b'?B(false):Z;
if(b[0]==='z')b=a[0]==='n'?N(0):a[0]==='s'?S(''):a[0]==='b'?B(false):Z;
let c=a[0]==='z'&&b[0]==='z'?0:cmp(a,b),o=n[1];
return B(o==='='?c===0:o==='<>'?c!==0:o==='<'?c<0:o==='>'?c>0:o==='<='?c<=0:c>=0)}
if(k==='call'){let nm=n[1],a=n[2];
if(nm==='SUM'||nm==='AVERAGE'||nm==='MIN'||nm==='MAX'){if(!a.length)return E(ER);let vs=[];for(const x of a){let r=agg(x,vs);if(r)return r}let s=0;for(const v of vs)s+=v;if(!isFinite(s))return E(NU);if(nm==='SUM')return N(s);if(nm==='AVERAGE'){if(!vs.length)return E(DI);let q=s/vs.length;return isFinite(q)?N(q):E(NU)}if(nm==='MIN')return N(vs.length?Math.min(...vs):0);return N(vs.length?Math.max(...vs):0)}
if(nm==='COUNT'){if(!a.length)return E(ER);let c=0;for(const x of a){if(x[0]==='ref'||x[0]==='range'){for(const kk of ck(x))if(cell(kk)[0]==='n')c++;continue}let v=ev(x);if(v[0]==='e')continue;if(v[0]==='n'||v[0]==='b')c++;else if(v[0]==='s'&&!bad(tn(v)))c++}return N(c)}
if(nm==='CONCAT'){if(!a.length)return E(ER);let s='';for(const x of a){if(x[0]==='ref'||x[0]==='range'){for(const kk of ck(x)){let v=cell(kk);if(v[0]==='e')return v;s+=tt(v)}continue}s+=tt(E1(x))}return S(s)}
if(nm==='IF'){if(a.length<2||a.length>3)return E(ER);let c=tb(E1(a[0]));if(bad(c))return c;return ev(c?a[1]:a[2]||['bool',false])}
if(nm==='VLOOKUP'){if(a.length<3||a.length>4)return E(ER);let v=E1(a[0]);if(v[0]==='z')return E(NA);let t=a[1];if(t[0]!=='ref'&&t[0]!=='range')return E(ER);let col=iv(a[2]);if(bad(col))return col;let ap=true;if(a.length>3){ap=tb(E1(a[3]));if(bad(ap))return ap}if(col<1)return E(ER);let g=rg(t),w=g[2]-g[0]+1;if(col>w)return E(RF);let cs=[];for(let r=g[1];r<=g[3];r++)cs.push(cell(L(g[0])+r));let f=lk(v,cs,ap?1:0);if(f<0)return E(NA);return cell(L(g[0]+col-1)+(g[1]+f))}
if(nm==='INDEX'){if(a.length<2||a.length>3)return E(ER);let t=a[0];if(t[0]!=='ref'&&t[0]!=='range')return E(ER);let g=rg(t),h=g[3]-g[1]+1,w=g[2]-g[0]+1,r,c;if(a.length===2){let q=iv(a[1]);if(bad(q))return q;if(h===1&&w>1){c=q;r=1}else{r=q;c=1}}else{r=iv(a[1]);if(bad(r))return r;c=iv(a[2]);if(bad(c))return c}if(r<1||c<1)return E(ER);if(r>h||c>w)return E(RF);return cell(L(g[0]+c-1)+(g[1]+r-1))}
if(nm==='MATCH'){if(a.length<2||a.length>3)return E(ER);let v=E1(a[0]);if(v[0]==='z')return E(NA);let t=a[1];if(t[0]!=='ref'&&t[0]!=='range')return E(ER);let ty=1;if(a.length>2){ty=iv(a[2]);if(bad(ty))return ty;ty=ty>0?1:ty<0?-1:0}let g=rg(t);if(g[3]-g[1]>0&&g[2]-g[0]>0)return E(NA);let cs=ck(t).map(cell),f=lk(v,cs,ty);if(f<0)return E(NA);return N(f+1)}
if(nm==='LEFT'||nm==='RIGHT'){if(a.length<1||a.length>2)return E(ER);let v=E1(a[0]),s=tt(v),nn=1;if(a.length>1){nn=iv(a[1]);if(bad(nn))return nn}if(nn<0)return E(ER);return S(nm==='LEFT'?s.slice(0,nn):nn===0?'':s.slice(-nn))}
if(nm==='LEN'){if(a.length!==1)return E(ER);return N(tt(E1(a[0])).length)}
if(nm==='DATE'){if(a.length!==3)return E(ER);let y=iv(a[0]);if(bad(y))return y;let m=iv(a[1]);if(bad(m))return m;let d=iv(a[2]);if(bad(d))return d;if(y<1900||y>9999)return E(NU);let days=(Date.UTC(y,m-1,d)-D0)/864e5;if(!isFinite(days))return E(NU);let s=days+(days>=60?1:0);if(s<61||s>2958465)return E(NU);return N(s)}
if(nm==='YEAR'||nm==='MONTH'||nm==='DAY'){if(a.length!==1)return E(ER);let v=tn(E1(a[0]));if(bad(v))return v;v=Math.floor(v);if(v<61||v>2958465)return E(NU);let d=new Date(D0+(v-1)*864e5);return N(nm==='YEAR'?d.getUTCFullYear():nm==='MONTH'?d.getUTCMonth()+1:d.getUTCDate())}
return E(NM)}
return E(NM)}
function agg(x,vs){if(x[0]==='ref'||x[0]==='range'){for(const kk of ck(x)){let v=cell(kk);if(v[0]==='e')return v;if(v[0]==='n')vs.push(v[1])}return null}let v=tn(E1(x));if(bad(v))return v;vs.push(v);return null}
function fmt(v){if(v[0]==='n')return String(v[1]);if(v[0]==='s')return JSON.stringify(v[1]);if(v[0]==='b')return v[1]?'TRUE':'FALSE';if(v[0]==='e')return v[1];return'0'}
return ord.map(r=>r+'\t'+fmt(cell(r))+'\n').join('')}
for(const id of readdirSync(I).sort()){let txt;try{txt=readFileSync(I+'/'+id+'/workbook.txt','utf8')}catch{continue}mkdirSync(O+'/'+id,{recursive:true});writeFileSync(O+'/'+id+'/values.txt',solve(txt))}
