import{mkdirSync as mk,readdirSync as rd,readFileSync as rf,writeFileSync as wf}from'node:fs';
import{join}from'node:path';
const{MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env,
[D,V,R,Q,A,U,C]=['#DIV/0!','#VALUE!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'].map(e=>({e})),
M=Math,{floor:fl,trunc:tr,min:mn,max:mx}=M,E0=-22091616e5,
N=v=>typeof v=='number',S=v=>typeof v=='string',B=v=>typeof v=='boolean',J=v=>typeof v=='object',th=e=>{throw e},
TOK=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![\w.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y,
NRE=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/,
at=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function parse(src){
const ts=[];let m,i=0;
for(TOK.lastIndex=0;TOK.lastIndex<src.length&&(m=TOK.exec(src));)ts.push(m);
const op=v=>ts[i]?.[5]==v,bin=(nx,ops)=>()=>{let a=nx();while(ts[i]&&ops.includes(ts[i][5]))a=[ts[i++][5],a,nx()];return a;},
prim=()=>{
const t=ts[i++];
if(t[1])return+t[1];if(t[2])return t[2].slice(1,-1).replaceAll('""','"');
if(t[3]){const[a,b]=t[3].replaceAll('$','').split(':').map(at);return b?['g',mn(a[0],b[0]),mn(a[1],b[1]),mx(a[0],b[0]),mx(a[1],b[1])]:['r',...a];}
if(t[4]){const w=t[4].toUpperCase(),a=[];if(!op('('))return w=='TRUE'||w!='FALSE'&&['w'];for(i++;!op(')');op(',')&&i++)a.push(cmp());return i++,['f',w,a];}
const e=cmp();return i++,e;
},
un=()=>op('-')||op('+')?[ts[i++][5],un()]:prim(),
pct=()=>{let a=un();for(;op('%');i++)a=['%',a];return a;},
cmp=['^','*/','+-','&','= <> <= >='].reduce(bin,pct);
return cmp();
}
const fin=x=>isFinite(x)?x:th(U),ok=s=>s>=61&&s<=2958465?s:th(U),
toN=(v,m)=>N(v)?v:J(v)?v?th(v):0:B(v)?+v:(m=NRE.exec(v))?+m[1]/(m[2]?100:1):th(V),
toS=v=>S(v)?v:J(v)?v?th(v):'':B(v)?v?'TRUE':'FALSE':v?String(+v.toPrecision(15)):'0',
toB=(v,u)=>B(v)?v:J(v)?false:N(v)?!!v:(u=v.toUpperCase())=='TRUE'||(u=='FALSE'?false:th(V)),
rnk=v=>N(v)?0:S(v)?1:2,
ord=(a,b)=>{
const d=v=>N(v)?0:S(v)?'':false;a??=d(b);b??=d(a);
const r=rnk(a)-rnk(b);if(r)return r;
if(S(a))a=a.toLowerCase(),b=b.toLowerCase();
return a<b?-1:a>b?1:0;
},
look=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(x==null||x?.e||rnk(x)-rnk(v))continue;const o=ord(x,v);if(!t){if(!o)return k;}else if(t>0?o<=0:o>=0)f=k;else break;}return f;},
rect=n=>J(n)?n[0]=='g'?n:n[0]=='r'?['g',n[1],n[2],n[1],n[2]]:null:null,
rq=n=>rect(n)??th(V),ar=(a,l,h=l)=>{if(a.length<l||a.length>h)th(V);};
function run(text,asts){
const cells=new Map(),order=[],fs=[];
for(const line of text.split('\n')){
if(!line)continue;
const tab=line.indexOf('\t'),ref=line.slice(0,tab),s=line.slice(tab+1),[c,r]=at(ref),x={c,r};
if(s[0]=='='){const k=s.slice(1);x.ast=asts.get(k)??asts.set(k,parse(k)).get(k);order.push([ref,c,r]);fs.push(x);}
else x.v=s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
cells.set(r*32+c,x);
}
for(const f of fs){
const out=new Set(),walk=(n,g)=>{if(J(n))(g=n[0])=='r'?(g=cells.get(n[2]*32+n[1]))?.ast&&out.add(g):g=='g'?fs.forEach(g=>g.c>=n[1]&&g.c<=n[3]&&g.r>=n[2]&&g.r<=n[4]&&out.add(g)):(g=='f'?n[2]:n.slice(1)).forEach(walk);};
walk(f.ast);f.d=[...out];
}
let idx=0;const st=[],vis=v=>{
v.i=v.l=idx++;st.push(v);v.o=1;
for(const w of v.d)!('i'in w)?(vis(w),v.l=mn(v.l,w.l)):w.o&&(v.l=mn(v.l,w.i));
if(v.l==v.i){const cp=[];let w;do{w=st.pop();w.o=0;cp.push(w);}while(w!=v);if(cp[1]||v.d.includes(v))for(const x of cp)x.circ=1;}
};
for(const f of fs)!('i'in f)&&vis(f);
const get=(c,r)=>{
const x=cells.get(r*32+c);if(!x)return null;if(!x.ast)return x.v;if(x.circ)return C;
if(!('v'in x))try{x.v=ev(x.ast)??0;}catch(e){if(!e?.e)throw e;x.v=e;}
return x.v;
},
gv=(c,r,v=get(c,r))=>v?.e?th(v):v,
all=([,a,b,c,d])=>{const o=[];for(let r=b;r<=d;r++)for(let x=a;x<=c;x++)o.push(get(x,r));return o;},
nums=a=>{const o=[];for(const n of a){const q=rect(n);if(q)for(const v of all(q)){if(v?.e)th(v);if(N(v))o.push(v);}else o.push(toN(ev(n)));}return o;},
Z=n=>tr(toN(ev(n))),
sm=(a,d,x=nums(a))=>d&&!x.length?th(D):fin(x.reduce((s,y)=>s+y,0)/(d?x.length:1)),
ex=(a,h,x=nums(a))=>x.reduce((m,y)=>(h?y>m:y<m)?y:m,x.length?x[0]:0),
sd=(a,l)=>{ar(a,1,2);const t=toS(ev(a[0])),n=1 in a?Z(a[1]):1;return n<0?th(V):l?t.slice(0,n):n?t.slice(-n):'';},
pt=(a,k)=>{ar(a,1);const n=ok(fl(toN(ev(a[0])))),d=new Date(n*864e5+E0);return d['getUTC'+(k?k<2?'Month':'Date':'FullYear')]()+(k==1);},
F={__proto__:null,
SUM:sm,AVERAGE:a=>sm(a,1),MIN:ex,MAX:a=>ex(a,1),
COUNT:a=>{let n=0;for(const x of a){const q=rect(x);if(q)for(const v of all(q))N(v)&&n++;else try{const v=ev(x);(N(v)||B(v)||S(v)&&(toN(v),1))&&n++;}catch{}}return n;},
IF:a=>(ar(a,2,3),toB(ev(a[0]))?ev(a[1]):2 in a?ev(a[2]):false),
VLOOKUP:a=>{ar(a,3,4);const v=ev(a[0]);if(v==null)th(A);const[,x,y,z,w]=rq(a[1]),c=Z(a[2]),p=3 in a?toB(ev(a[3])):1;if(c<1)th(V);if(c>z-x+1)th(R);const k=look(v,all([0,x,y,x,w]),p?1:0);return k<0?th(A):gv(x+c-1,y+k);},
INDEX:a=>{ar(a,2,3);const[,x,y,z,w]=rq(a[0]);let r=Z(a[1]),c=1;if(2 in a)c=Z(a[2]);else if(y==w&&z>x)c=r,r=1;return r<1||c<1?th(V):r>w-y+1||c>z-x+1?th(R):gv(x+c-1,y+r-1);},
MATCH:a=>{ar(a,2,3);const v=ev(a[0]);if(v==null)th(A);const q=rq(a[1]),[,x,y,z,w]=q,t=2 in a?M.sign(Z(a[2])):1;if(y!=w&&x!=z)th(A);const k=look(v,all(q),t);return k<0?th(A):k+1;},
CONCAT:a=>a.map(n=>{const q=rect(n);return(q?all(q):[ev(n)]).map(toS).join('');}).join(''),
LEFT:a=>sd(a,1),RIGHT:sd,LEN:a=>(ar(a,1),toS(ev(a[0])).length),
DATE:a=>{ar(a,3);const[y,m,d]=a.map(Z);return y<1900||y>9999?th(U):ok((Date.UTC(y,m-1,d)-E0)/864e5);},
YEAR:a=>pt(a,0),MONTH:a=>pt(a,1),DAY:a=>pt(a,2),
};
function ev(n){
if(!J(n))return n;const k=n[0];
if(k=='r')return gv(n[1],n[2]);if(k=='g')th(V);if(k=='w')th(Q);
if(k=='f')return(F[n[1]]??th(Q))(n[2]);
if(!(2 in n)){if(k=='+')return ev(n[1]);const x=toN(ev(n[1]));return k=='%'?x/100:x?-x:0;}
let a=ev(n[1]),b=ev(n[2]),x,y;
return k=='&'?toS(a)+toS(b):'=<>'.includes(k[0])?(x=ord(a,b),k.includes(x<0?'<':x>0?'>':'=')):(x=toN(a),y=toN(b),fin(k=='+'?x+y:k=='-'?x-y:k=='*'?x*y:k=='/'?y?x/y:th(D):!x&&!y?th(U):!x&&y<0?th(D):isNaN(a=M.pow(x,y))?th(U):a));
}
const fmt=v=>v?.e??(B(v)?v?'TRUE':'FALSE':S(v)?JSON.stringify(v):String(v||0));
return order.map(([ref,c,r])=>`${ref}\t${fmt(get(c,r))}\n`).join('');
}
const asts=new Map();
for(const id of rd(I).sort()){mk(join(O,id),{recursive:true});wf(join(O,id,'values.txt'),run(rf(join(I,id,'workbook.txt'),'utf8'),asts));}
