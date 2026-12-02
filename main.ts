import fs from 'node:fs'
const err=s=>{throw Symbol.for(s)}
const bad=()=>err('#VALUE!')
const name=()=>err('#NAME?')
const div=()=>err('#DIV/0!')
const na=()=>err('#N/A')
const numErr=()=>err('#NUM!')
const rank=x=>typeof x=='number'?0:typeof x=='string'?1:2
const text=x=>rank(x)==0?String(+x.toPrecision(15)):typeof x=='boolean'?String(x).toUpperCase():x??''
const bool=x=>rank(x)!=1?!!x:/^true$/i.test(x)?true:/^false$/i.test(x)?false:bad()
const finite=x=>isFinite(x)?x:numErr()
const serial=x=>x>=61&&x<=2958465?x:numErr()
const {min,max,sign,floor,trunc}=Math
function num(x){
 if(rank(x)!=1)return +x
 let m=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)\s*$/i.exec(x)
 return m?+m[1]/(m[2]?100:1):bad()
}
function cmp(a,b){
 let zero=[0,'',false]
 a??=zero[rank(b)]
 b??=zero[rank(a)]
 if(rank(a)!=rank(b))return sign(rank(a)-rank(b))
 if(rank(a)==1)return cmpText(a.toLowerCase(),b.toLowerCase())
 return cmpText(a,b)
}
const cmpText=(a,b)=>+(a>b)-+(a<b)
function attempt(f){
 try{return f()}catch(e){
  if(typeof e!='symbol')throw e
  return e
 }
}
const ops='= <> < > <= >= & + - * / ^ %'.split(' ')
const prec=[1,1,1,1,1,1,2,3,3,4,4,5,6]
function binary(i,l,r){
 if(i<6){
  let c=cmp(l(),r())
  return [!c,!!c,c<0,c>0,c<=0,c>=0][i]
 }
 if(i==6)return text(l())+text(r())
 let a=num(l()),b=num(r())
 if(i==10&&!b||i==11&&!a&&b<0)return div()
 return finite(i==7?a+b:i==8?a-b:i==9?a*b:i==10?a/b:!a&&!b?NaN:a**b)
}
function fold(fn,args,get){
 let n=0,sum=0,s=''
 for(let f of args)for(let id of f.ids??[0]){
  let read=()=>id?get(id):f()
  if(fn=='COUNT'){
   attempt(()=>{
    let x=read()
    if(rank(x)==0||!id&&x!==null&&!Number.isNaN(num(x)))n++
   })
   continue
  }
  let x=read()
  if(fn=='CONCAT')s+=text(x)
  else if(!id||rank(x)==0){
   x=num(x)
   sum=fn=='MIN'?min(n?sum:x,x):fn=='MAX'?max(n?sum:x,x):sum+x
   n++
  }
 }
 if(fn=='AVERAGE')return n?finite(sum/n):div()
 return fn=='CONCAT'?s:fn=='COUNT'?n:fn=='SUM'?finite(sum):sum
}
const int=f=>trunc(num(f()))
function date(y,m,d){
 if(y<1900||y>9999)return numErr()
 let months=y*12+(m-1)
 y=floor(months/12)
 m=months-y*12+1
 y-=+(m<=2)
 let era=floor(y/400)
 y-=era*400
 return serial(era*146097+365*y+(y>>2)-floor(y/100)+floor((153*(m+(m>2?-3:9))+2)/5)-693899+(d-1))
}
const arity={IF:[2,3],LEN:[1,1],LEFT:[1,2],RIGHT:[1,2],DATE:[3,3],YEAR:[1,1],MONTH:[1,1],DAY:[1,1],INDEX:[2,3],MATCH:[2,3],VLOOKUP:[3,4]}
function call(fn,args,get){
 let [a,b,c,d]=args
 if(['SUM','MIN','MAX','AVERAGE','COUNT','CONCAT'].includes(fn))return fold(fn,args,get)
 let limits=arity[fn]
 if(!limits)return name()
 if(args.length<limits[0]||args.length>limits[1])return bad()
 if(fn=='IF')return bool(a())?b():c?c():false
 if(fn=='LEN')return text(a()).length
 if(fn=='LEFT'||fn=='RIGHT'){
  let s=text(a()),n=b?int(b):1
  return n<0?bad():fn=='LEFT'?s.slice(0,n):n?s.slice(-n):''
 }
 if(fn=='DATE')return date(int(a),int(b),int(c))
 if(['YEAR','MONTH','DAY'].includes(fn)){
  let t=new Date((serial(floor(num(a())))-25569)*86400000)
  return fn=='YEAR'?t.getUTCFullYear():fn=='MONTH'?t.getUTCMonth()+1:t.getUTCDate()
 }
 let idx=fn=='INDEX',v=fn=='VLOOKUP',key=idx?0:a()
 if(key===null)return na()
 let {ids,w}=idx?a:b
 if(!ids)return bad()
 let h=ids.length/w,row=idx?int(b):1,col=1
 if((idx||v)&&c)col=int(c)
 else if(idx&&h==1&&w>1){
  col=row
  row=1
 }
 let mode=v?(d?+bool(d()):1):!idx&&c?sign(int(c)):1
 if(row<1||col<1)return bad()
 if(row>h||col>w)return err('#REF!')
 if(!idx){
  if(!v&&h>1&&w>1)return na()
  row=0
  for(let i=0,step=v?w:1;i<ids.length;i+=step){
   let x=attempt(()=>get(ids[i]))
   if(typeof x!=typeof key)continue
   let k=cmp(x,key)
   if(mode&&k*mode>0)break
   if(mode||!k){
    row=i/step+1
    if(!mode)break
   }
  }
  if(!row)return na()
  if(!v)return row
 }
 return get(ids[(row-1)*w+col-1])
}
function addr(s){
 s=s.replaceAll('$','')
 return +s.slice(1)*32+s.charCodeAt(0)-64
}
function parse(src,get,deps){
 let ts=src.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[A-Z]\$?\d+(?![\w.(])|[a-zA-Z_][\w.]*|<>|<=|>=|[^\s]/g)
 let p=0
 function expr(level=1){
  let t=ts[p++],f
  if(t=='-'||t=='+'){
   let a=expr(7)
   f=()=>t=='+'?a():-num(a())
  }else if(t=='('){
   f=expr()
   p++
  }else if(t[0]=='"')f=()=>t.slice(1,-1).replaceAll('""','"')
  else if(/^\d/.test(t))f=()=>+t
  else if(ts[p]=='('){
   p++
   let args=[]
   while(ts[p]!=')'){
    args.push(expr())
    if(ts[p]==',')p++
   }
   p++
   f=()=>call(t.toUpperCase(),args,get)
  }else if(/^\$?[A-Z]\$?\d+$/.test(t)){
   let a=addr(t),range=ts[p]==':'
   if(range)p++
   let b=range?addr(ts[p++]):a,ids=[]
   let w=1+Math.abs(a%32-b%32)
   for(let r=min(a>>5,b>>5);r<=max(a>>5,b>>5);r++)for(let c=0;c<w;c++){
    let id=r*32+min(a%32,b%32)+c
    ids.push(id)
    deps.add(id)
   }
   f=Object.assign(()=>range?bad():get(a),{ids,w})
  }else f=()=>/^true$/i.test(t)?true:/^false$/i.test(t)?false:name()
  while(prec[ops.indexOf(ts[p])]>=level){
   let i=ops.indexOf(ts[p++]),l=f
   if(i==12)f=()=>num(l())/100
   else{
    let r=expr(prec[i]+1)
    f=()=>binary(i,l,r)
   }
  }
  return f
 }
 return expr()
}
const input=process.env.MAKEFUN_INPUT_DIR??'/input'
const output=process.env.MAKEFUN_OUTPUT_DIR??'/output'
for(let dir of fs.readdirSync(input)){
 let vals={},forms={},deps={},labels=new Map()
 function get(id){
  if(!(id in vals)&&forms[id])vals[id]=attempt(()=>forms[id]()??0)
  let x=vals[id]
  if(typeof x=='symbol')throw x
  return x??null
 }
 for(let line of fs.readFileSync(`${input}/${dir}/workbook.txt`,'utf8').split('\n')){
  if(!line)continue
  let [cell,s]=line.split('\t'),id=addr(cell)
  if(s[0]=='='){
   deps[id]=new Set()
   forms[id]=parse(s.slice(1),get,deps[id])
   labels.set(id,cell)
  }else vals[id]=s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s
 }
 for(let id of labels.keys()){
  let seen=new Set()
  function loops(k){
   if(k==id)return true
   if(!deps[k]||seen.has(k))return false
   seen.add(k)
   return [...deps[k]].some(loops)
  }
  if([...deps[id]].some(loops))vals[id]=Symbol.for('#CIRC!')
 }
 let out=''
 for(let [id,cell] of labels){
  let x=attempt(()=>get(id))
  let s=rank(x)==1?JSON.stringify(x):typeof x=='boolean'?text(x):x.description??x
  out+=`${cell}\t${s}\n`
 }
 fs.mkdirSync(`${output}/${dir}`,{recursive:true})
 fs.writeFileSync(`${output}/${dir}/values.txt`,out)
}
