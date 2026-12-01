import fs from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR||'/input',O=process.env.MAKEFUN_OUTPUT_DIR||'/output';
const N=v=>['n',v],S=v=>['s',v],B=v=>['b',v];
const ER='#VALUE!',NU='#NUM!',DI='#DIV/0!',NA='#N/A',RF='#REF!',NM='#NAME?';
const L=c=>String.fromCharCode(64+c),D0=-2209075200000;
let REFS=[];
const T=c=>{throw['e',c]}
const TN=v=>{if(v[0]==='e')throw v;if(v[0]!=='s')return v[0]==='n'?v[1]:v[0]==='b'?+v[1]:0;let s=v[1].trim();if(!/^[+-]?(\d*\.?\d+)([eE][+-]?\d+)?%?$/.test(s))T(ER);let x=parseFloat(s.replace(/%$/,''));return s.endsWith('%')?x/100:x}
const tt=v=>{if(v[0]==='e')throw v;if(v[0]!=='n')return v[0]==='s'?v[1]:v[0]==='z'?'':v[1]?'TRUE':'FALSE';return''+(+v[1].toPrecision(15))}
const tb=v=>{if(v[0]==='e')throw v;if(v[0]!=='s')return v[0]==='b'?v[1]:v[0]==='n'?!!v[1]:false;return{'true':true,'false':false}[v[1].toLowerCase()]??T(ER)}
const zb=y=>({'n':N(0),'s':S(''),'b':B(false)}[y[0]]||['z'])
const cmp=(a,b)=>{if(a[0]==='z')a=zb(b);if(b[0]==='z')b=zb(a);if(a[0]!==b[0])return 'nsb'.indexOf(a[0])-'nsb'.indexOf(b[0]);if(a[0]==='n')return Math.sign(a[1]-b[1]);if(a[0]==='s')return a[1].toLowerCase().localeCompare(b[1].toLowerCase());return a[1]===b[1]?0:a[1]?1:-1}
const tok=s=>{let T=[];
for(let m of s.matchAll(/(\d*\.?\d+)|"((?:""|[^"])*)"|(\$?[A-Za-z]+\$?\d*)|(<=|>=|<>|.)/g)){
if(m[1]!==undefined)T.push(N(+m[1]));
else if(m[2]!==undefined)T.push(S(m[2].replace(/""/g,'"')));
else if(m[3]!==undefined){let w=m[3].replace(/\$/g,'').toUpperCase();if(/\d$/.test(w))T.push(['ref',w.charCodeAt(0)-64,+w.slice(1)]);else T.push(['id',w])}
else if(m[4]!==' ')T.push(['op',m[4]])}
return T}
const parse=s=>{let T=tok(s),p=0;
const atOp=o=>(T[p]||[])[0]==='op'&&T[p][1]===o
const X=m=>{let t=T[p++]||['name','?'],x;
if(t[0]==='n'||t[0]==='s')x=t;
else if(t[0]==='ref'){if(atOp(':')){p++;let w=T[p++],A=Math.min(t[1],w[1]),B=Math.min(t[2],w[2]),C=Math.max(t[1],w[1]),D=Math.max(t[2],w[2]);for(let r=B;r<=D;r++)for(let c=A;c<=C;c++)REFS.push(L(c)+r);x=['range',A,B,C,D]}else{REFS.push(L(t[1])+t[2]);x=['ref',t[1],t[2]]}}
else if(t[0]==='id'){if(atOp('(')){p++;let a=[];if(!atOp(')')){for(;;){a.push(X(0));if(atOp(',')){p++;continue}break}}p++;x=['call',t[1],a]}else x=t[1]==='TRUE'?B(true):t[1]==='FALSE'?B(false):['name',t[1]]}
else if(t[0]==='op'&&t[1]==='('){x=X(0);p++;x=['paren',x]}
else if(t[0]==='op'&&t[1]==='-')x=['neg',X(6)];
else if(t[0]==='op'&&t[1]==='+')x=X(6);
else x=['name','?'];
for(;;){let u=T[p];if(!u||u[0]!=='op')break;if(u[1]==='%'){p++;x=['pct',x];continue}let i='=<>&+-*/^'.indexOf(u[1][0]),b=i<0?0:1+(i>2)+(i>3)+(i>5)+(i>7);if(!b||b<m)break;p++;let y=X(b+1);x=[u[1],x,y]}
return x}
return X(0)}
const fmt=v=>v[0]==='n'?''+v[1]:v[0]==='s'?JSON.stringify(v[1]):v[0]==='b'?v[1]?'TRUE':'FALSE':v[0]==='e'?v[1]:'0';
const solve=txt=>{let M={},ord=[];
for(const l of txt.split('\n')){if(!l)continue;let[r,c]=l.split('\t');
if(c[0]==='='){REFS=[];M[r]={f:parse(c.slice(1)),e:REFS};ord.push(r)}
else M[r]={v:c[0]==="'"?S(c.slice(1)):({'TRUE':B(1),'FALSE':B(0)})[c]||(/^-?\d*\.?\d+$/.test(c)?N(+c):S(c))}}
for(const k of ord){let s={},q=[...M[k].e];while(q.length){let x=q.pop();if(x===k){M[k].cyc=1;break}if(s[x])continue;s[x]=1;q.push(...M[x]?.e||[])}}
let V={};
const cell=k=>{let v=V[k];if(v)return v;let c=M[k];if(!c)return['z'];if(!c.f)return c.v;if(c.cyc)return['e','#CIRC!'];try{v=ev(c.f)}catch(e){v=e}V[k]=v;return v}
const ck=x=>{if(x[0]==='ref')return[L(x[1])+x[2]];let ks=[];for(let r=x[2];r<=x[4];r++)for(let c=x[1];c<=x[3];c++)ks.push(L(c)+r);return ks}
const iv=x=>Math.trunc(TN(ev(x)))
const lk=(v,ks,ty)=>{let b=-1;for(let i=0;i<ks.length;i++){let c=cell(ks[i]);if(c[0]!==v[0])continue;let d=cmp(c,v);if(!d&&!ty)return i;if(d*ty>0)break;if(ty)b=i}return b}
const GT=t=>{if(t[0]!=='ref'&&t[0]!=='range')T(ER);if(t[0]==='ref')return[t[1],t[2],t[1],t[2]];return[t[1],t[2],t[3],t[4]]}
const col=(a,m)=>{let ns=[],c=0,s='';
for(const x of a){
if(x[0]==='ref'||x[0]==='range'){for(const k of ck(x)){let v=cell(k);if(v[0]==='e'){if(m===1)continue;throw v}if(v[0]==='n'){ns.push(v[1]);c++}if(m===2)s+=tt(v)}continue}
let v=ev(x);
if(m===0)ns.push(TN(v));
else if(m===1){if(v[0]==='e')continue;if(v[0]==='n'||v[0]==='b')c++;else if(v[0]==='s'){try{TN(v);c++}catch{}}}
else s+=tt(v)}
return[ns,c,s]}
const AR=(a,l,h)=>{if(a.length<l||a.length>h)T(ER)}
const ev=n=>{let k=n[0];
if(k==='n'||k==='s'||k==='b')return n;
if(k==='name')T(NM);
if(k==='ref')return cell(L(n[1])+n[2]);if(k==='range')T(ER);if(k==='paren')return ev(n[1]);
if(k==='pct')return N(TN(ev(n[1]))/100);
if(k==='neg')return N(-TN(ev(n[1]))||0);
if(k==='^'){let a=TN(ev(n[1])),b=TN(ev(n[2]));if(a===0){if(b===0)T(NU);if(b<0)T(DI)}if(!isFinite(a**b))T(NU);return N(a**b)}
if('+-*/'.includes(k)){let a=TN(ev(n[1])),b=TN(ev(n[2])),r=k==='+'?a+b:k==='-'?a-b:k==='*'?a*b:b===0?T(DI):a/b;if(!isFinite(r))T(NU);return N(r)}
if(k==='&')return S(tt(ev(n[1]))+tt(ev(n[2])));
if('<=><>='.includes(k)){let a=ev(n[1]),b=ev(n[2]);if(a[0]==='e')throw a;if(b[0]==='e')throw b;let c=cmp(a,b);return B({'=':c===0,'<>':c!==0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[k])}
if(k==='call'){let nm=n[1],a=n[2];
if(['SUM','AVERAGE','MIN','MAX'].includes(nm)){AR(a,1,99);let ns=col(a,0)[0],s=0;ns.forEach(v=>s+=v);if(!isFinite(s))T(NU);if(nm==='SUM')return N(s);if(nm==='AVERAGE'){if(!ns.length)T(DI);return N(s/ns.length)}return N(ns.length?Math[nm==='MIN'?'min':'max'](...ns):0)}
if(nm==='COUNT'){AR(a,1,99);return N(col(a,1)[1])}
if(nm==='CONCAT'){AR(a,1,99);return S(col(a,2)[2])}
if(nm==='IF'){AR(a,2,3);let c=tb(ev(a[0]));return ev(c?a[1]:a[2]||B(false))}
if(nm==='VLOOKUP'){AR(a,3,4);let v=ev(a[0]);if(v[0]==='e')throw v;if(v[0]==='z')T(NA);let col=iv(a[2]),ap=true;if(a.length>3)ap=tb(ev(a[3]));if(col<1)T(ER);let g=GT(a[1]),w=g[2]-g[0]+1;if(col>w)T(RF);let f=lk(v,ck(['range',g[0],g[1],g[0],g[3]]),ap?1:0);if(f<0)T(NA);return cell(L(g[0]+col-1)+(g[1]+f))}
if(nm==='INDEX'){AR(a,2,3);let g=GT(a[0]),h=g[3]-g[1]+1,w=g[2]-g[0]+1,r,c;if(a.length===2){let q=iv(a[1]);h===1&&w>1?(c=q,r=1):(r=q,c=1)}else{r=iv(a[1]);c=iv(a[2])}if(r<1||c<1)T(ER);if(r>h||c>w)T(RF);return cell(L(g[0]+c-1)+(g[1]+r-1))}
if(nm==='MATCH'){AR(a,2,3);let v=ev(a[0]);if(v[0]==='e')throw v;if(v[0]==='z')T(NA);let ty=1;if(a.length>2)ty=Math.sign(iv(a[2]));let g=GT(a[1]);if(g[3]-g[1]>0&&g[2]-g[0]>0)T(NA);let f=lk(v,ck(a[1]),ty);if(f<0)T(NA);return N(f+1)}
if(nm==='LEFT'||nm==='RIGHT'){AR(a,1,2);let s=tt(ev(a[0])),nn=1;if(a.length>1)nn=iv(a[1]);if(nn<0)T(ER);return S(nm==='LEFT'?s.slice(0,nn):s.slice(s.length-nn))}
if(nm==='LEN'){AR(a,1,1);return N(tt(ev(a[0])).length)}
if(nm==='DATE'){AR(a,3,3);let[y,m,d]=a.map(iv);if(y<1900||y>9999)T(NU);let days=(Date.UTC(y,m-1,d)-D0)/864e5,s=days+(days>=60?1:0);if(!(s>=61&&s<=2958465))T(NU);return N(s)}
if(nm==='YEAR'||nm==='MONTH'||nm==='DAY'){AR(a,1,1);let v=iv(a[0]);if(v<61||v>2958465)T(NU);let d=new Date(D0+(v-1)*864e5);return N(d['getUTC'+(nm[0]==='Y'?'FullYear':nm[0]==='M'?'Month':'Date')]()+(nm[0]==='M'?1:0))}
T(NM)}}
return ord.map(r=>r+'\t'+fmt(cell(r))+'\n').join('')}
for(const id of fs.readdirSync(I)){let txt;try{txt=fs.readFileSync(I+'/'+id+'/workbook.txt','utf8')}catch{continue}fs.mkdirSync(O+'/'+id,{recursive:!0});fs.writeFileSync(O+'/'+id+'/values.txt',solve(txt))}
