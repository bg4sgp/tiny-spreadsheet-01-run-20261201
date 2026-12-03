import*as fs from'node:fs';
const IN='/input',OUT='/output',[D,V,R,N,A,U,C]=['#DIV/0!','#VALUE!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'].map(e=>({e})),iE=v=>v!==null&&typeof v=='object',F=x=>isFinite(x)?x:U,Y=/(?:\d+(?:\.\d+)?|"(?:[^"]|"")*"|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|[A-Za-z_][A-Za-z0-9_.]*|<>|<=|>=|[-+*/^&=<>%(),])/y,cc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function T(src){const ts=[];let i=0;
while(i<src.length){while(/\s/.test(src[i]))i++;if(i>=src.length)break;
Y.lastIndex=i;const m=Y.exec(src);if(!m)throw 0;
const s=m[0];i=Y.lastIndex;const c=s[0];
if(/\d/.test(c))ts.push([0,+s]);
else if(c=='"')ts.push([1,s.slice(1,-1).replaceAll('""','"')]);
else if('+-*/^&=<>%(),'.includes(c))ts.push([4,s]);
else if(m[1]){const[p,q]=s.replaceAll('$','').split(':');
if(!q)ts.push([2,...cc(p)]);
else{const a=cc(p),b=cc(q);ts.push([3,[Math.min(a[0],b[0]),Math.min(a[1],b[1]),Math.max(a[0],b[0]),Math.max(a[1],b[1])]]);}
}else ts.push([5,s.toUpperCase()]);
}return ts;}
function P(src){const ts=T(src),rf=[],rc=[];let i=0;
const IO=v=>ts[i]?.[0]==4&&ts[i][1]==v;
function PM(){const t=ts[i++];if(!t)throw 0;
if(t[0]<2)return['l',t[1]];
if(t[0]==2){const n=['r',t[1],t[2]];rf.push(n);return n;}
if(t[0]==3){rc.push(t[1]);return['g',t[1]];}
if(t[0]==5){if(IO('(')){i++;const a=[];
if(!IO(')')){a.push(EX(0));while(IO(',')){i++;a.push(EX(0));}}
if(!IO(')'))throw 0;i++;return['f',t[1],a];}
return t[1]=='TRUE'||t[1]=='FALSE'?['l',t[1]=='TRUE']:['n',t[1]];}
if(t[1]=='('){const e=EX(0);if(!IO(')'))throw 0;i++;return e;}
throw 0;}
const PR=()=>IO('-')||IO('+')?['u',ts[i++][1],PR()]:PM();
function EX(mp){let a=PR();
for(;;){if(IO('%')){i++;a=['p',a];continue;}
const t=ts[i];if(!t||t[0]!=4)break;
const o=t[1],p=o=='&'?2:o=='+'||o=='-'?3:o=='*'||o=='/'?4:o=='^'?5:'=<>'.includes(o[0])?1:0;
if(!p||p<mp)break;i++;a=['b',o,a,EX(p+1)];}
return a;}
const tr=EX(0);if(i<ts.length)throw 0;return[tr,rf,rc];}
function W(text){const AT={};
for(const line of text.split('\n'))if(line){
const tab=line.indexOf('\t'),ref=line.slice(0,tab),ct=line.slice(tab+1),f=ct.startsWith('=');
const v=f?void 0:ct[0]=="'"?ct.slice(1):ct=='TRUE'?true:ct=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(ct)?+ct:ct;
let ast=null,rf=[],rc=[];if(f)try{[ast,rf,rc]=P(ct.slice(1));}catch{ast=['l',V];}
const[c1,r1]=cc(ref);AT[r1*32+c1]=[ref,c1,r1,f,ast,v,null,rf,rc];}
const AV=Object.values(AT),FO=AV.filter(x=>x[3]);
for(const f of FO){const out=new Set();
for(const s of f[7]){const w=AT[s[2]*32+s[1]];if(w&&w[3])out.add(w);}
for(const q of f[8])for(const w of FO)if(w[1]>=q[0]&&w[1]<=q[2]&&w[2]>=q[1]&&w[2]<=q[3])out.add(w);
f[6]=out;}
const CR=new Set();
for(const f of FO){const seen=new Set(),st=[...f[6]];
while(st.length){const x=st.pop();if(x==f){CR.add(f);break;}
if(!seen.has(x)){seen.add(x);for(const y of x[6])st.push(y);}}}
const K=v=>typeof v=='number'?0:typeof v=='string'?1:2,J=v=>{
if(K(v)==0)return v;if(v==null)return 0;if(K(v)==2)return v?1:0;
const m=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/.exec(v);
if(!m)throw V;return m[2]=='%'?+m[1]/100:+m[1];},X=v=>{
if(K(v)==1)return v;if(v==null)return '';if(iE(v))throw v;
if(K(v)==2)return v?'TRUE':'FALSE';return v==0?'0':''+(+v.toPrecision(15));},B=v=>{
if(K(v)==2)return v===true;if(K(v)==0)return v!=0;
const u=v.toUpperCase();if(u=='TRUE')return true;if(u=='FALSE')return false;throw V;},O=(a,b)=>{
if(a===b)return 0;
if(a==null)a=K(b)==0?0:K(b)==1?'':false;else if(b==null)b=K(a)==0?0:K(a)==1?'':false;
const ra=K(a),rb=K(b);if(ra!=rb)return ra<rb?-1:1;
if(ra==1){const la=a.toLowerCase(),lb=b.toLowerCase();return la<lb?-1:la>lb?1:0;}
return a<b?-1:a>b?1:0;},G=(a,i)=>Math.trunc(J(e(a[i])));
function S(c,r){const x=AT[r*32+c];if(!x)return null;if(!x[3])return x[5];
if(CR.has(x))return C;
if(x[5]==null){let v;try{v=e(x[4]);}catch(er){v=iE(er)?er:V;}x[5]=v??0;}
return x[5];}
const M=t=>t[0]=='g'?t[1]:t[0]=='r'?[t[1],t[2],t[1],t[2]]:null,I=(a,i)=>{const q=M(a[i]);if(!q)throw V;return q;};
function L(q){const out=[];
for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)out.push(S(c,r));
return out;}
function l(v,list,t){let f=-1;
for(let k=0;k<list.length;k++){const x=list[k];
if(x==null||iE(x)||K(x)!=K(v))continue;const o=O(x,v);
if(t==0){if(o==0)return k;}else if(t==1?o<=0:o>=0)f=k;else break;}
return f;}
function g(args,mode){const xs=[];
for(const a of args){const q=M(a);
if(q){for(const v of L(q)){if(iE(v))throw v;if(K(v)==0)xs.push(v);}}
else xs.push(J(e(a)));}
if(mode==1&&!xs.length)throw D;
const s=mode<2?xs.reduce((a,b)=>a+b,0):mode==2?xs.reduce((a,b)=>b<a?b:a,xs[0]??0):xs.reduce((a,b)=>b>a?b:a,xs[0]??0);
return mode==0?F(s):mode==1?F(s/xs.length):s;}
function d(args,left){const t=X(e(args[0])),n=args.length==2?G(args,1):1;
if(n<0)throw V;return left?t.slice(0,n):n==0?'':t.slice(-n);}
function p(args,k){const n=Math.floor(J(e(args[0])));
if(n<61||n>2958465)throw U;const dt=new Date((n-25569)*864e5);
return[dt.getUTCFullYear(),dt.getUTCMonth()+1,dt.getUTCDate()][k];}
const FN={SUM:a=>g(a,0),AVERAGE:a=>g(a,1),MIN:a=>g(a,2),MAX:a=>g(a,3),
COUNT:args=>{let n=0;
for(const a of args){const q=M(a);
if(q){for(const v of L(q))if(K(v)==0)n++;continue;}
let v;try{v=e(a);}catch{v=null;}
if(K(v)==1){try{J(v);n++;}catch{}}else if(v!=null)n++;}
return n;},
IF:args=>B(e(args[0]))?e(args[1]):args.length==3?e(args[2]):false,
VLOOKUP:args=>{const v=e(args[0]);if(v==null)throw A;
const q=I(args,1),col=G(args,2),ap=args.length==4?B(e(args[3])):true;
if(col<1)throw V;if(col>q[2]-q[0]+1)throw R;
const k=l(v,L([q[0],q[1],q[0],q[3]]),ap?1:0);if(k<0)throw A;
return S(q[0]+col-1,q[1]+k);},
INDEX:args=>{const q=I(args,0);let row=G(args,1),col=1;
if(args.length==3)col=G(args,2);else if(q[1]==q[3]&&q[2]>q[0]){col=row;row=1;}
if(row<1||col<1)throw V;if(row>q[3]-q[1]+1||col>q[2]-q[0]+1)throw R;
return S(q[0]+col-1,q[1]+row-1);},
MATCH:args=>{const v=e(args[0]);if(v==null)throw A;
const q=I(args,1),t=args.length==3?Math.sign(G(args,2)):1;
if(q[1]!=q[3]&&q[0]!=q[2])throw A;const k=l(v,L(q),t);
if(k<0)throw A;return k+1;},
CONCAT:args=>{let s='';
for(const a of args){const q=M(a);for(const v of q?L(q):[e(a)])s+=X(v);}
return s;},
LEFT:a=>d(a,1),RIGHT:a=>d(a,0),LEN:args=>X(e(args[0])).length,
DATE:args=>{const y=G(args,0),m=G(args,1),dd=G(args,2);
if(y<1900||y>9999)throw U;const s=Date.UTC(y,m-1,dd)/864e5+25569;
if(s<61||s>2958465)throw U;return s;},
YEAR:a=>p(a,0),MONTH:a=>p(a,1),DAY:a=>p(a,2),};
function e(t){const v=w(t);if(iE(v))throw v;return v;}
function w(t){switch(t[0]){
case 'l':return t[1];
case 'r':return S(t[1],t[2]);
case 'g':return V;
case 'n':return N;
case 'u':{const v=e(t[2]);return t[1]=='+'?v:(x=>x?-x:0)(J(v));}
case 'p':return J(e(t[1]))/100;
case 'f':{const f=FN[t[1]];return typeof f=='function'?f(t[2]):N;}
case 'b':{const op=t[1],a=e(t[2]),b2=e(t[3]);
if(op=='&')return X(a)+X(b2);
if('=<>'.includes(op[0])){const o=O(a,b2);
return{'=':o==0,'<>':o!=0,'<':o<0,'>':o>0,'<=':o<=0,'>=':o>=0}[op];}
const x=J(a),y=J(b2);
if(op=='/')return y==0?D:F(x/y);
if(op=='^'){if(x==0&&y==0)return U;if(x==0&&y<0)return D;
const pw=x**y;return isNaN(pw)?U:F(pw);}
return F(op=='+'?x+y:op=='-'?x-y:x*y);}}
throw 0;}
let out='';
for(const cell of AV)if(cell[3]){const v=S(cell[1],cell[2]);
out+=cell[0]+'\t'+(iE(v)?v.e:v==null?'0':K(v)==2?(v?'TRUE':'FALSE'):K(v)==1?JSON.stringify(v):v==0?'0':''+v)+'\n';}
return out;}
for(const id of fs.readdirSync(IN)){
const text=fs.readFileSync(IN+'/'+id+'/workbook.txt','utf8');
fs.mkdirSync(OUT+'/'+id,{recursive:true});
let ans;try{ans=W(text);}catch{ans=text.split('\n').filter(l=>l.includes('\t=')).map(l=>l.split('\t')[0]+'\t0\n').join('');}
fs.writeFileSync(OUT+'/'+id+'/values.txt',ans);}
