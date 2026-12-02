import * as fs from 'node:fs';
const fail=(e='#VALUE!')=>{throw e}, finite=x=>Number.isFinite(x)?x:fail('#NUM!');
const num=x=>{if(x==null)return 0;if(typeof x!=='string')return +x;let s=x.trim();if(!/^[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?%?$/i.test(s))return fail();return finite(parseFloat(s)/(s.endsWith('%')?100:1))};
const str=x=>x==null?'':typeof x==='number'?String(Number(x.toPrecision(15))):typeof x==='boolean'?(x?'TRUE':'FALSE'):x;
const bool=x=>{if(typeof x==='string'){if(!/^(true|false)$/i.test(x))return fail();return x.toLowerCase()==='true'}return !!x};
const cmp=(a,b)=>{if(a==null)a=typeof b==='string'?'':typeof b==='boolean'?false:0;if(b==null)b=typeof a==='string'?'':typeof a==='boolean'?false:0;let t=x=>typeof x==='number'?0:typeof x==='string'?1:2;if(t(a)!==t(b))return Math.sign(t(a)-t(b));if(typeof a==='string'){a=a.toLowerCase();b=b.toLowerCase()}return a<b?-1:a>b?1:0};
const xy=s=>[s.replaceAll('$','').toUpperCase().charCodeAt(0)-65,+s.replaceAll('$','').slice(1)];
function parse(s){
let t=s.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[A-Za-z]\$?\d+(?![\w.(])|[A-Za-z_][\w.]*|<>|<=|>=|[^\s]/g)||[],i=0;
const priority={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5};
function expr(p=0){let a,q=t[i++];
if(q==='+'||q==='-')a=['u',q,expr(6)];
else if(q==='('){a=expr();i++}
else if(q[0]==='"')a=['l',q.slice(1,-1).replaceAll('""','"')];
else if(/^\d/.test(q))a=['l',+q];
else if(/^\$?[a-z]\$?\d+$/i.test(q)){
let [c,r]=xy(q),[d,z]=t[i]===':'?(i++,xy(t[i++])):[c,r],keys=[];
for(let y=Math.min(r,z);y<=Math.max(r,z);y++)for(let x=Math.min(c,d);x<=Math.max(c,d);x++)keys.push(String.fromCharCode(65+x)+y);
a=['r',keys,Math.abs(c-d)+1,Math.abs(r-z)+1,false];a[4]=keys.length===1&&t[i-2]!==':';
}else{q=q.toUpperCase();if(t[i]==='('){i++;let args=[];if(t[i]!==')'){do{args.push(expr())}while(t[i++ ]===',');i--}i++;a=['f',q,args]}else a=q==='TRUE'||q==='FALSE'?['l',q==='TRUE']:['f',q,[]]}
while(i<t.length){q=t[i];if(q==='%'&&p<7){i++;a=['p',a];continue}let n=priority[q];if(!n||n<=p)break;i++;a=['o',q,a,expr(n)]}return a;
}return expr();
}
function solve(text){
const ast=new Map(),values=new Map(),order=[];
for(let line of text.trimEnd().split('\n')){let j=line.indexOf('\t'),k=line.slice(0,j),s=line.slice(j+1);if(s[0]==='='){ast.set(k,parse(s.slice(1)));order.push(k)}else values.set(k,s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s)}
const edges=new Map();function refs(n,out){if(n[0]==='r')out.push(...n[1].filter(k=>ast.has(k)));else for(let x of n.slice(1))if(Array.isArray(x)){if(typeof x[0]==='string')refs(x,out);else x.forEach(y=>refs(y,out))}}
for(let [k,a]of ast){let e=[];refs(a,e);edges.set(k,e)}
for(let k of order){let seen=new Set();function cycle(v){if(seen.has(v))return false;seen.add(v);return edges.get(v).some(w=>w===k||cycle(w))}if(cycle(k))values.set(k,{e:'#CIRC!'})}
function get(k){if(!values.has(k)&&!ast.has(k))return null;if(!values.has(k)){try{values.set(k,ev(ast.get(k)))}catch(e){values.set(k,{e})}}let v=values.get(k)??null;if(v&&typeof v==='object')fail(v.e);return v}
const integer=n=>Math.trunc(num(ev(n))),rect=n=>n?.[0]==='r'?n:null;
function cells(n){return rect(n)?n[1].map(get):[ev(n)]}
function pick(q,r,c){if(r<1||c<1)fail();if(r>q[3]||c>q[2])fail('#REF!');return get(q[1][(r-1)*q[2]+c-1])}
function lookup(v,keys,t){let found=-1;for(let i=0;i<keys.length;i++){let x;try{x=get(keys[i])}catch{continue}if(x==null||typeof x!==typeof v)continue;let c=cmp(x,v);if(!t){if(!c)return i}else if(t*c<=0)found=i;else break}return found}
function call(name,a){
let arity={IF:[2,3],VLOOKUP:[3,4],INDEX:[2,3],MATCH:[2,3],LEFT:[1,2],RIGHT:[1,2],LEN:[1,1],DATE:[3,3],YEAR:[1,1],MONTH:[1,1],DAY:[1,1]},many=['SUM','AVERAGE','MIN','MAX','COUNT','CONCAT'];
if(!arity[name]&&!many.includes(name))fail('#NAME?');if(arity[name]&&(a.length<arity[name][0]||a.length>arity[name][1]))fail();
if(name==='IF')return bool(ev(a[0]))?ev(a[1]):a[2]?ev(a[2]):false;
if(many.includes(name)){
let ns=[],out='',count=0;
for(let n of a){let keys=rect(n)?n[1]:[null];for(let k of keys){let x;try{x=k===null?ev(n):get(k);if(name==='CONCAT'){out+=str(x);continue}if(name==='COUNT'){if(k!==null?typeof x==='number':typeof x==='number'||typeof x==='boolean'||typeof x==='string'&&Number.isFinite(num(x)))count++;continue}if(k!==null){if(typeof x==='number')ns.push(x)}else ns.push(num(x))}catch(e){if(name!=='COUNT')throw e}}}
if(name==='CONCAT')return out;if(name==='COUNT')return count;
let total=0;if(name==='SUM'||name==='AVERAGE'){for(let x of ns)total+=x;finite(total);if(name==='AVERAGE'){if(!ns.length)fail('#DIV/0!');total/=ns.length}return finite(total)}return ns.length?(name==='MIN'?Math.min(...ns):Math.max(...ns)):0;
}
if(name==='INDEX'){let q=rect(a[0]);if(!q)fail();let r=integer(a[1]),c=a[2]?integer(a[2]):1;if(a.length===2&&q[3]===1&&q[2]>1){c=r;r=1}return pick(q,r,c)}
if(name==='VLOOKUP'||name==='MATCH'){
let v=ev(a[0]);if(v==null)fail('#N/A');let q=rect(a[1]);if(!q)fail();let n=a[2]?integer(a[2]):1,t=name==='MATCH'?Math.sign(n):a[3]?+bool(ev(a[3])):1;
if(name==='VLOOKUP'){if(n<1)fail();if(n>q[2])fail('#REF!')}else if(q[2]>1&&q[3]>1)fail('#N/A');
let keys=name==='MATCH'?q[1]:q[1].filter((_,i)=>i%q[2]===0),i=lookup(v,keys,t);if(i<0)fail('#N/A');return name==='MATCH'?i+1:pick(q,i+1,n);
}
if(name==='LEFT'||name==='RIGHT'||name==='LEN'){let s=str(ev(a[0]));if(name==='LEN')return s.length;let n=a[1]?integer(a[1]):1;if(n<0)fail();return name==='LEFT'?s.slice(0,n):n?s.slice(-n):''}
if(name==='DATE'){let y=integer(a[0]),m=integer(a[1]),d=integer(a[2]);if(y<1900||y>9999)fail('#NUM!');let z=new Date(0);z.setUTCFullYear(y,m-1,d);z.setUTCHours(0,0,0,0);let n=z.getTime()/86400000+25569;if(!Number.isFinite(n)||n<61||n>2958465)fail('#NUM!');return n}
let s=Math.floor(num(ev(a[0])));if(s<61||s>2958465)fail('#NUM!');let date=new Date((s-25569)*86400000);return name==='YEAR'?date.getUTCFullYear():name==='MONTH'?date.getUTCMonth()+1:date.getUTCDate();
}
function ev(n){let [tag,a,b,c]=n;if(tag==='l')return a;if(tag==='r'){if(!n[4])fail();return get(a[0])}if(tag==='f')return call(a,b);if(tag==='u'){let v=ev(b);return a==='+'?v:finite(-num(v))}if(tag==='p')return num(ev(a))/100;
let x=ev(b),y=ev(c);if(a==='&')return str(x)+str(y);if(['=','<>','<','>','<=','>='].includes(a)){let z=cmp(x,y);return a==='='?z===0:a==='<>'?z!==0:a==='<'?z<0:a==='>'?z>0:a==='<='?z<=0:z>=0}
x=num(x);y=num(y);if((a==='/'&&y===0)||(a==='^'&&x===0&&y<0))fail('#DIV/0!');if(a==='^'&&x===0&&y===0)fail('#NUM!');return finite(a==='+'?x+y:a==='-'?x-y:a==='*'?x*y:a==='/'?x/y:Math.pow(x,y));
}
return order.map(k=>{let v;try{v=get(k);v=v==null?'0':typeof v==='string'?JSON.stringify(v):typeof v==='boolean'?(v?'TRUE':'FALSE'):String(v||0)}catch(e){v=e}return k+'\t'+v+'\n'}).join('');
}
const input=process.env.MAKEFUN_INPUT_DIR??'/input',output=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for(let id of fs.readdirSync(input).sort()){fs.mkdirSync(output+'/'+id,{recursive:true});fs.writeFileSync(output+'/'+id+'/values.txt',solve(fs.readFileSync(input+'/'+id+'/workbook.txt','utf8')))}
