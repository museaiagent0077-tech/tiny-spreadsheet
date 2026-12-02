// Spreadsheet evaluator — original, written from SPEC.md.
import{readFileSync,writeFileSync,mkdirSync}from'node:fs';
const E=c=>({e:c}),isE=v=>v&&typeof v=='object';
const VE=E('#VALUE!'),DE=E('#DIV/0!'),NE=E('#NUM!'),AE=E('#N/A'),RE=E('#REF!'),ME=E('#NAME?'),CE=E('#CIRC!');
let V,F,M,G,T,p,RL;
const K=(c,r)=>String.fromCharCode(65+c)+r;
function tok(s){
  T=[];let R=/\s+|"((?:\"\"|[^"])*)"|\$?([a-z])\$?(\d+):\$?([a-z])\$?(\d+)|\$?([a-z])\$?(\d+)|[a-z][a-z0-9_.]*|\d+(?:\.\d+)?(?:[e][+-]?\d+)?|\.\d+(?:[e][+-]?\d+)?|<>|<=|>=|[=+\-*/^&%(),<>]/gi,m;
  while(m=R.exec(s)){
    if(m[1]!==undefined){let v=m[1].replace(/""/g,'"');T.push(()=>v);}
    else if(m[2]){
      let a=[(m[2].charCodeAt(0)&31)-1,+m[3]],b=[(m[4].charCodeAt(0)&31)-1,+m[5]];
      if(a[0]>b[0])[a[0],b[0]]=[b[0],a[0]];
      if(a[1]>b[1])[a[1],b[1]]=[b[1],a[1]];
      let cs=[];
      for(let r=a[1];r<=b[1];r++)for(let c=a[0];c<=b[0];c++){RL.push(K(c,r));cs.push([c,r]);}
      let f=()=>{throw VE};f.cells=cs;f.dims=[a[0],a[1],b[0]-a[0]+1,b[1]-a[1]+1];T.push(f);
    }
    else if(m[6]){let t=[(m[6].charCodeAt(0)&31)-1,+m[7]];RL.push(K(t[0],t[1]));let f=()=>rr(t);f.cells=[t];f.dims=[t[0],t[1],1,1];T.push(f);}
    else T.push(m[0]);
  }
}
const bin=(nxt,ops,cb)=>{let l=nxt();while(ops.includes(T[p])){let o=T[p++],r=nxt(),a=l;l=()=>cb(o,a,r);}return l;};
const cmp=()=>bin(cat,['=','<>','<','>','<=','>='],(o,a,b)=>cV(a(),o,b()));
const cat=()=>bin(add,'&',(o,a,b)=>S(a())+S(b()));
const add=()=>bin(mul,'+-',arith);
const mul=()=>bin(pow,'*/',arith);
const pow=()=>bin(prim,'^',arith);
function prim(){
  let t=T[p];
  if(t=='-'||t=='+'){p++;let x=prim();return t=='+'?x:()=>fin(-N(x()));}
  t=T[p++];
  let x;
  if(typeof t=='function')x=t;
  else if(t=='('){x=cmp();p++;}
  else if(/^[0-9.]/.test(t))x=()=>+t;
  else{
    let w=t.toUpperCase();
    if(w=='TRUE'||w=='FALSE')x=()=>w=='TRUE';
    else if(T[p]=='('){
      p++;let a=[];
      for(;T[p]!=')';){a.push(cmp());if(T[p]==',')p++;}
      p++;
      x=()=>fn(w,a);
    }
    else x=()=>{throw ME};
  }
  while(T[p]=='%'){p++;let y=x;x=()=>fin(N(y())/100);}
  return x;
}
function arith(o,a,b){
  a=N(a());b=N(b());
  if(o=='+'||o=='-'||o=='*')return fin(o=='+'?a+b:o=='-'?a-b:a*b);
  if(o=='/'){if(!b)throw DE;return fin(a/b);}
  if(!a&&!b)throw NE;
  if(!a&&b<0)throw DE;
  return fin(Math.pow(a,b));
}
function N(v){
  if(typeof v!='string')return v===null?0:typeof v=='number'?v:v?1:0;
  let m=/^\s*([+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?)(%?)\s*$/.exec(v);
  if(!m)throw VE;
  return+m[1]/(m[2]?100:1);
}
const S=v=>v===null?'':typeof v=='string'?v:typeof v=='boolean'?(v?'TRUE':'FALSE'):''+ +v.toPrecision(15);
function B(v){
  if(typeof v!='string')return typeof v=='boolean'?v:v===null?false:v!==0;
  let b={true:true,false:false}[v.toLowerCase()];
  if(b===undefined)throw VE;
  return b;
}
function fin(x){if(!isFinite(x))throw NE;return x;}
const bl=v=>typeof v=='number'?0:typeof v=='string'?'':false;
function c2(a,b){
  let ra=typeof a=='number'?0:typeof a=='string'?1:2,rb=typeof b=='number'?0:typeof b=='string'?1:2;
  if(ra!=rb)return ra<rb?-1:1;
  if(typeof a=='string')a=a.toLowerCase(),b=b.toLowerCase();
  return a<b?-1:a>b?1:0;
}
function cV(a,o,b){
  if(a===null)a=bl(b);
  if(b===null)b=bl(a);
  let c=c2(a,b);
  return{'=':c==0,'<>':c!=0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[o];
}
function rd(t){let k=K(t[0],t[1]);return F[k]?evF(k):(V[k]??null);}
function rr(t){let v=rd(t);if(isE(v))throw v;return v;}
function evF(k){let v=M[k];if(v===undefined){try{v=F[k]()}catch(e){v=e}M[k]=v;}return v;}
function lk(v,cs,ty){
  let r=-1;
  for(let i=0;i<cs.length;i++){
    let x=rd(cs[i]);
    if(isE(x)||x===null||typeof x!=typeof v)continue;
    let c=c2(x,v);
    if(ty==0){if(!c)return i;}
    else if(ty*c<=0)r=i;
    else break;
  }
  if(r<0)throw AE;
  return r;
}
const na=a=>Math.trunc(N(a())),ta=a=>S(a());
const argc=(a,l,h)=>{if(a.length<l||a.length>h)throw VE;},isRef=a=>{if(a.cells===undefined)throw VE;};
function agg(nm,A){
  let s=0,n=0;
  const put=(v,ref)=>{
    if(isE(v)){if(nm=='COUNT')return;throw v;}
    if(nm=='COUNT'){
      if(typeof v=='number'||!ref&&typeof v=='boolean')return n++;
      if(!ref&&typeof v=='string'){try{N(v);n++;}catch(e){}}
      return;
    }
    if(ref&&typeof v!='number')return;
    let x=N(v);
    if(nm=='SUM')s+=x;
    else if(nm=='AVERAGE'){s+=x;n++;}
    else{s=n?Math[nm=='MIN'?'min':'max'](s,x):x;n++;}
  };
  for(let a of A){
    if(a.cells)for(let t of a.cells)put(rd(t),1);
    else put(a(),0);
  }
  if(nm=='AVERAGE'&&!n)throw DE;
  return nm=='SUM'?fin(s):nm=='AVERAGE'?fin(s/n):nm=='COUNT'?n:s;
}
function fn(nm,A){
  if('SUM AVERAGE MIN MAX COUNT'.includes(nm))return agg(nm,A);
  if(nm=='IF'){argc(A,2,3);return B(A[0]())?A[1]():(A.length>2?A[2]():false);}
  if(nm=='VLOOKUP'){
    argc(A,3,4);
    let v=A[0]();
    if(v===null)throw AE;
    isRef(A[1]);
    let d=A[1].dims,col=na(A[2]),ap=A.length>3?B(A[3]()):true;
    if(col<1)throw VE;
    if(col>d[2])throw RE;
    let cs=[];for(let i=0;i<d[3];i++)cs.push([d[0],d[1]+i]);
    let i=lk(v,cs,ap?1:0);
    return rd([d[0]+col-1,d[1]+i]);
  }
  if(nm=='INDEX'){
    argc(A,2,3);
    isRef(A[0]);
    let d=A[0].dims,r=na(A[1]),c=1;
    if(A.length>2)c=na(A[2]);
    else if(d[3]==1&&d[2]>1){c=r;r=1;}
    if(r<1||c<1)throw VE;
    if(r>d[3]||c>d[2])throw RE;
    return rd([d[0]+c-1,d[1]+r-1]);
  }
  if(nm=='MATCH'){
    argc(A,2,3);
    let v=A[0]();
    if(v===null)throw AE;
    isRef(A[1]);
    let d=A[1].dims,ty=Math.sign(A.length>2?na(A[2]):1);
    if(d[3]>1&&d[2]>1)throw AE;
    let i=lk(v,A[1].cells,ty);
    return i+1;
  }
  if(nm=='CONCAT'){
    let o='';
    for(let a of A){
      if(a.cells)for(let t of a.cells)o+=S(rr(t));
      else o+=S(a());
    }
    return o;
  }
  if(nm=='LEFT'||nm=='RIGHT'){
    argc(A,1,2);
    let s=ta(A[0]),n=A.length>1?na(A[1]):1;
    if(n<0)throw VE;
    return nm=='LEFT'?s.slice(0,n):s.slice(s.length-n);
  }
  if(nm=='LEN'){argc(A,1,1);return ta(A[0]).length;}
  if(nm=='DATE'){
    argc(A,3,3);
    let[y,m,d]=A.map(na);
    if(y<1900||y>9999)throw NE;
    let s=Math.floor(Date.UTC(y,m-1,d)/864e5)+25569;
    if(s<61||s>2958465)throw NE;
    return s;
  }
  if('YEAR MONTH DAY'.includes(nm)){
    argc(A,1,1);
    let s=Math.floor(N(A[0]()));
    if(s<61||s>2958465)throw NE;
    let dt=new Date((s-25569)*864e5);
    return{YEAR:dt.getUTCFullYear(),MONTH:dt.getUTCMonth()+1,DAY:dt.getUTCDate()}[nm];
  }
  throw ME;
}
function cyc(k){
  let s={};
  const d=x=>{
    for(let f of G[x]){
      if(f==k)return 1;
      if(F[f]&&!s[f]){s[f]=1;if(d(f))return 1;}
    }
    return 0;
  };
  return d(k);
}
const fmt=v=>v===null?'0':isE(v)?v.e:typeof v=='number'?String(v):typeof v=='string'?JSON.stringify(v):v?'TRUE':'FALSE';
function parseWB(txt){
  V={};F={};M={};G={};
  for(let m of txt.matchAll(/([A-Za-z]\d+)\t([^\n]*)/g)){
    let ref=m[1],c=m[2];
    if(c[0]=='='){RL=[];tok(c.slice(1));p=0;F[ref]=cmp();G[ref]=RL;}
    else V[ref]=c[0]=="'"?c.slice(1):c=='TRUE'?true:c=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(c)?+c:c;
  }
  for(let k in F)if(cyc(k))F[k]=()=>{throw CE};
}
const{MAKEFUN_INPUT_DIR:IN='/input',MAKEFUN_OUTPUT_DIR:OUT='/output'}=process.env;
for(let i=1;i<=10;i++){
  let id='i'+('00'+i).slice(-3);
  parseWB(readFileSync(IN+'/'+id+'/workbook.txt','utf8'));
  let o='';
  for(let k in F)o+=k+'\t'+fmt(evF(k))+'\n';
  let d=OUT+'/'+id;
  mkdirSync(d,{recursive:true});
  writeFileSync(d+'/values.txt',o);
}
