import F from'fs';
const IN=process.env.MAKEFUN_INPUT_DIR||'/input';
const OUT=process.env.MAKEFUN_OUTPUT_DIR||'/output';
function err(c){throw {e:c}}
function E(v){return {e:v}}
const VAL=E('#VALUE!'),NUM=E('#NUM!'),DIV=E('#DIV/0!'),NA=E('#N/A'),REF=E('#REF!'),NAME=E('#NAME?'),CIRC=E('#CIRC!');
function isBool(v){return typeof v==='boolean'}
function isNum(v){return typeof v==='number'}
function finite(v){return isFinite(v)?v:err(NUM)}
function toNum(v){
  if(v==null)return 0;
  if(v.e)err(v);
  if(isBool(v))return v?1:0;
  if(isNum(v))return v;
  const m=String(v).match(/^\s*([+-]?[\d.]+)\s*(%?)\s*$/);
  if(m)return +m[1]/(m[2]?100:1);
  err(VAL);
}
function toText(v){
  if(v&&v.e)err(v);
  if(v==null)return '';
  if(isBool(v))return v?'TRUE':'FALSE';
  if(isNum(v))return +v.toPrecision(15)+'';
  return v;
}
function toBool(v){
  if(v==null)return false;
  if(v&&v.e)err(v);
  if(isBool(v))return v;
  if(isNum(v))return !!v;
  const t={'TRUE':true,'FALSE':false}[String(v).toUpperCase()];
  if(t===undefined)err(VAL);
  return t;
}
function rank(v){return isNum(v)?0:typeof v==='string'?1:2}
function cmp(a,b){
  if(a&&a.e)err(a);
  if(b&&b.e)err(b);
  if(a==null)a=[0,'',false][rank(b)];
  if(b==null)b=[0,'',false][rank(a)];
  const d=rank(a)-rank(b);
  if(d)return d;
  if(rank(a)===1){a=a.toLowerCase();b=b.toLowerCase();return (a>b)-(a<b)}
  return a-b;
}
function binop(op,a,b){
  const c=cmp(a,b);
  if(op==='&')return toText(a)+toText(b);
  if(op==='='||op==='<>'||op==='<'||op==='<='||op==='>'||op==='>='){
    if(op==='=')return !c;
    if(op==='<>')return !!c;
    return eval('c'+op+'0');
  }
  a=toNum(a);b=toNum(b);
  if(op==='/')return b?finite(a/b):err(DIV);
  if(op==='^'){
    if(!a&&b<=0)err(b?DIV:NUM);
    return finite(a**b);
  }
  return finite(eval('a'+op+'b'));
}
let M,A;
function cell(c,r){
  const o=M[r*32+c];
  if(!o)return null;
  if(o.p)err(CIRC);
  if(o.f){
    o.p=1;
    try{o.v=o.f();if(o.v&&o.v.pop)err(VAL)}catch(x){o.v=x}
    o.p=0;o.f=0;
  }
  return o.v;
}
function range(a,b,c,d){
  const o=[];
  for(let r=b;r<=d;r++)for(let q=a;q<=c;q++)o.push(cell(q,r));
  o.e=VAL;o.w=c-a+1;o.h=d-b+1;
  return o;
}
function nums(a){
  return a.flatMap(z=>z&&z.pop?z.filter(v=>{if(v&&v.e)err(v);return isNum(v)}):[toNum(z)]);
}
function match(v,a,t){
  if(t===undefined)t=1;
  if(v&&v.e)err(v);
  if(!a||!a.pop)err(VAL);
  let best=-1,i=0;
  for(const u of a){
    i++;
    if(rank(u)!==rank(v))continue;
    const c=cmp(u,v);
    if(!t&&!c)return i;
    if(t){if(c*t>0)break;best=i}
  }
  if(~best)return best;
  err(NA);
}
function lr(a,left,n){
  if(n===undefined)n=1;
  const s=toText(a);n=toNum(n);
  return left?s.slice(0,n):s.slice(-n);
}
function ymd(a,p){
  const v=toNum(a);
  if(v<61||v>2958465)err(NUM);
  return +new Date((v-25569)*864e5).toISOString().slice([0,5,8][p],[4,7,10][p]);
}
function agg(a,div){
  const s=nums(a);
  return s.reduce((x,y)=>x+y,0)/(div?s.length||err(DIV):1);
}
function ext(a,f){
  const s=nums(a);
  return s.length?Math[f](...s):0;
}
const FN={
  SUM:(...a)=>agg(a),
  AVERAGE:(...a)=>agg(a,1),
  MIN:(...a)=>ext(a,'min'),
  MAX:(...a)=>ext(a,'max'),
  COUNT:(...a)=>{
    let c=0;
    for(const z of a)try{c+=z&&z.pop?z.filter(isNum).length:z==null?0:(toNum(z),1)}catch{}
    return c;
  },
  VLOOKUP:(v,z,n,p)=>FN.INDEX(z,match(v,z.filter((_,i)=>i%z.w===0),p),n),
  INDEX:(z,r,n)=>{
    if(n===undefined)n=1;
    if(!z||!z.pop)err(VAL);
    r=toNum(r)|0;n=toNum(n)|0;
    if(r<1||n<1)err(VAL);
    if(r>z.h||n>z.w)err(REF);
    return z[(r-1)*z.w+n-1];
  },
  MATCH:(v,a,t)=>match(v,a,t),
  CONCAT:(...a)=>a.flat().map(toText).join(''),
  LEFT:(a,n)=>lr(a,1,n),
  RIGHT:(a,n)=>lr(a,0,n),
  LEN:a=>toText(a).length,
  DATE:(y,m,d)=>{
    y=toNum(y);
    const s=Date.UTC(y,toNum(m)-1,toNum(d))/864e5+25569;
    if(y<1900||s<61||s>2958465)err(NUM);
    return s;
  },
  YEAR:a=>ymd(a,0),
  MONTH:a=>ymd(a,1),
  DAY:a=>ymd(a,2)
};
function tok(s){
  s=s.replace(/\$/g,'');
  return [...s.matchAll(/\s*(?:(\d+\.?\d*)|("[^"]*")|([A-Z]\d+(?::[A-Z]\d+)?)|([A-Z]\w*)|(<>|<=|>=|[-+*/^&=<>%(),]))/g)].map(m=>{
    if(m[3]){
      const parts=m[3].split(':');
      const ref=u=>(u.charCodeAt(0)&31)+','+ +u.slice(1);
      const d=ref(parts[0]);
      return [0,parts[1]?('range('+d+','+ref(parts[1])+')'):('cell('+d+')')];
    }
    if(m[1])return [0,m[1]];
    if(m[2])return [0,JSON.stringify(m[2].slice(1,-1))];
    if(m[4])return ['w',m[4]];
    return m[5];
  });
}
function parse(s){
  const a=tok(s);
  let i=0;
  const NM="err(NAME)";
  function P(m){
    let o=a[i++],x;
    if(o==='-')x='(-toNum('+P(7)+'))';
    else if(o==='('){x=P(0);if(a[i]===')')i++}
    else if(o&&o[0]==='w'){
      const n=o[1];
      if(a[i]==='('){
        i++;
        const z=[];
        while(a[i]!==')'){z.push(P(0));if(a[i]===',')i++}
        i++;
        if(n==='IF')x='(toBool('+z[0]+')?'+z[1]+':'+z[2]+')';
        else if(FN[n])x='FN.'+n+'('+z+')';
        else x=NM;
      }else{
        if(n==='TRUE')x='true';
        else if(n==='FALSE')x='false';
        else x=NM;
      }
    }else x=o&&o.map?o[1]:'null';
    for(;;){
      const o=a[i];
      const p=o?+'1112334456'['=<>&+-*/^%'.indexOf(o[0])]:0;
      if(!p||p<m)break;
      i++;
      if(o==='%')x='binop("/",'+x+',100)';
      else x='binop("'+o+'",'+x+','+P(p+1)+')';
    }
    return x;
  }
  return P(0);
}
for(const id of F.readdirSync(IN)){
  M=[];A=[];
  const lines=F.readFileSync(IN+'/'+id+'/workbook.txt','utf8').trim().split('\n');
  for(const s of lines){
    const [u,w]=s.split('\t');
    let o,v;
    if(w[0]==="'")v=w.slice(1);
    else if(w==='TRUE'||w==='FALSE')v=w==='TRUE';
    else if(+w==w)v=+w;
    else v=w;
    const c=u.charCodeAt(0)&31,r=+u.slice(1);
    if(w[0]==='='){
      o={c,r,u,f:eval('()=>'+parse(w.slice(1)))};
      A.push(o);
    }else o={c,r,v};
    M[r*32+c]=o;
  }
  let s='';
  for(const o of A){
    const v=cell(o.c,o.r);
    s+=o.u+'\t'+(v&&v.e?v.e:v==null?'0':isBool(v)?toText(v):JSON.stringify(v))+'\n';
  }
  const d=OUT+'/'+id;
  F.mkdirSync(d,{recursive:true});
  F.writeFileSync(d+'/values.txt',s);
}
