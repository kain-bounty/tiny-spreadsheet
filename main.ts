import fs from 'node:fs';
const input=process.env.MAKEFUN_INPUT_DIR??'/input', output=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const fail=code=>{throw Symbol.for(code)}, value=()=>fail('#VALUE!'), div=()=>fail('#DIV/0!');
const finite=x=>Number.isFinite(x)?x:fail('#NUM!');
const number=x=>{
	if(typeof x!=='string') return +x;
	const m=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)\s*$/i.exec(x);
	return m?+m[1]/(m[2]?100:1):value();
};
const text=x=>typeof x==='number'?String(+x.toPrecision(15)):typeof x==='boolean'?String(x).toUpperCase():x??'';
const bool=x=>typeof x!=='string'?!!x:/^true$/i.test(x)?true:/^false$/i.test(x)?false:value();
const rank=x=>typeof x==='number'?0:typeof x==='string'?1:2;
function compare(a,b){
	const blank=[0,'',false];
	a??=blank[rank(b)]; b??=blank[rank(a)];
	if(rank(a)!==rank(b)) return Math.sign(rank(a)-rank(b));
	if(typeof a==='string'){a=a.toLowerCase(); b=b.toLowerCase()}
	return +(a>b)-+(a<b);
}
const levels=['= <> < > <= >=','&','+ -','* /','^'].map(s=>s.split(' '));
function binary(op,left,right){
	if(op==='&') return text(left())+text(right());
	if(levels[0].includes(op)){
		const c=compare(left(),right());
		return [c===0,c!==0,c<0,c>0,c<=0,c>=0][levels[0].indexOf(op)];
	}
	const a=number(left()), b=number(right());
	if(op==='/'&&!b || op==='^'&&!a&&b<0) return div();
	return finite(op==='+'?a+b:op==='-'?a-b:op==='*'?a*b:op==='/'?a/b:!a&&!b?NaN:a**b);
}
const serial=n=>n>=61&&n<=2958465?n:fail('#NUM!');
function call(name,args,get){
	const [a,b,c,d]=args, n=args.length;
	const arity=(lo,hi=lo)=>{if(n<lo||n>hi)value()};
	const int=f=>Math.trunc(number(f()));
	if(['SUM','MIN','MAX','AVERAGE','COUNT','CONCAT'].includes(name)){
		let count=0,sum=0,min,max,str='';
		for(const arg of args) for(const id of arg.ids??[0]){
			if(name==='COUNT'){
				try{const x=id?get(id):arg(); if(typeof x==='number')count++;else if(!id&&x!==null){number(x);count++}}catch(e){if(typeof e!=='symbol')throw e}
				continue;
			}
			const x=id?get(id):arg();
			if(name==='CONCAT'){str+=text(x);continue}
			if(id&&typeof x!=='number')continue;
			const y=number(x); min=Math.min(min??y,y); max=Math.max(max??y,y); sum+=y; count++;
		}
		if(name==='AVERAGE')return count?finite(sum/count):div();
		return name==='SUM'?finite(sum):name==='MIN'?min??0:name==='MAX'?max??0:name==='COUNT'?count:str;
	}
	if(name==='IF'){arity(2,3);return bool(a())?b():c?c():false}
	if(['LEFT','RIGHT','LEN'].includes(name)){
		arity(1,name==='LEN'?1:2);const s=text(a()), k=b?int(b):1;
		if(k<0)return value();
		return name==='LEN'?s.length:name==='LEFT'?s.slice(0,k):k?s.slice(-k):'';
	}
	if(name==='DATE'){
		arity(3);const [y,m,day]=args.map(int);
		if(y<1900||y>9999)return fail('#NUM!');
		const months=y*12+(m-1),year=Math.floor(months/12),month=months-year*12+1;
		const yr=year-(month<=2),era=Math.floor(yr/400),k=yr-era*400;
		return serial(era*146097+365*k+(k>>2)-Math.floor(k/100)+Math.floor((153*(month+(month>2?-3:9))+2)/5)-693899+(day-1));
	}
	if(['YEAR','MONTH','DAY'].includes(name)){
		arity(1);const date=new Date((serial(Math.floor(number(a())))-25569)*86400000);
		return name==='YEAR'?date.getUTCFullYear():name==='MONTH'?date.getUTCMonth()+1:date.getUTCDate();
	}
	const index=name==='INDEX', vertical=name==='VLOOKUP';
	if(!index&&!vertical&&name!=='MATCH')return fail('#NAME?');
	arity(vertical?3:2,vertical?4:3);
	const key=index?0:a(); if(key===null)return fail('#N/A');
	const {ids,width}=index?a:b; if(!ids)return value();
	const height=ids.length/width;
	let row=1,col=1;
	if(index){row=int(b);if(c)col=int(c);else if(height===1&&width>1){col=row;row=1}}
	if(vertical)col=int(c);
	const mode=vertical?(d?+bool(d()):1):!index&&c?Math.sign(int(c)):1;
	if(row<1||col<1)return value();
	if(row>height||col>width)return fail('#REF!');
	if(!index){
		if(!vertical&&height>1&&width>1)return fail('#N/A');
		let found=0,step=vertical?width:1;
		for(let i=0;i<ids.length;i+=step){
			let x;try{x=get(ids[i])}catch(e){if(typeof e!=='symbol')throw e;continue}
			if(typeof x!==typeof key)continue;
			const cmp=compare(x,key);
			if(mode?cmp*mode>0:cmp!==0){if(mode)break;continue}
			found=i/step+1;if(!mode)break;
		}
		if(!found)return fail('#N/A');
		if(!vertical)return found;
		row=found;
	}
	return get(ids[(row-1)*width+col-1]);
}
const addr=s=>+s.slice(1)*32+s.charCodeAt(0)-64;
function parse(src,get,deps){
	const tokens=src.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[A-Z]\$?\d+(?![\w.(])|[a-zA-Z_][\w.]*|<>|<=|>=|[^\s]/g);
	let i=0;
	function expr(level=0){
		if(level<5){let f=expr(level+1);
			while(levels[level].includes(tokens[i])){const op=tokens[i++],left=f,right=expr(level+1);f=()=>binary(op,left,right)}
			return f;
		}
		if(level===5){let f=expr(6);while(tokens[i]==='%'){i++;const x=f;f=()=>number(x())/100}return f}
		const t=tokens[i++];
		if(t==='-'||t==='+'){const x=expr(6);return ()=>t==='+'?x():-number(x())}
		if(t==='('){const f=expr();i++;return f}
		if(t[0]==='"')return ()=>t.slice(1,-1).replaceAll('""','"');
		if(/^\d/.test(t))return ()=>+t;
		if(tokens[i]==='('){i++;const args=[];while(tokens[i]!==')'){args.push(expr());if(tokens[i]===',')i++}i++;return ()=>call(t.toUpperCase(),args,get)}
		if(/^\$?[A-Z]\$?\d+$/.test(t)){
			const p=addr(t.replaceAll('$','')),range=tokens[i]===':';
			if(range)i++;
			const q=range?addr(tokens[i++].replaceAll('$','')):p,ids=[];
			for(let r=Math.min(p>>5,q>>5);r<=Math.max(p>>5,q>>5);r++)for(let c=Math.min(p%32,q%32);c<=Math.max(p%32,q%32);c++){ids.push(r*32+c);deps.add(r*32+c)}
			return Object.assign(()=>range?value():get(p),{ids,width:1+Math.abs(p%32-q%32)});
		}
		return ()=>/^true$/i.test(t)?true:/^false$/i.test(t)?false:fail('#NAME?');
	}
	return expr();
}
function workbook(src){
	const cache=new Map(), forms=new Map(), edges=new Map(), refs=new Map();
	function get(id){
		if(!cache.has(id)&&forms.has(id)){
			try{cache.set(id,forms.get(id)()??0)}catch(e){if(typeof e!=='symbol')throw e;cache.set(id,e)}
		}
		const v=cache.get(id);if(typeof v==='symbol')throw v;return v??null;
	}
	for(const line of src.split('\n'))if(line){
		const [ref,s]=line.split('\t'),id=addr(ref);
		if(s[0]==='='){const deps=new Set();forms.set(id,parse(s.slice(1),get,deps));edges.set(id,deps);refs.set(id,ref)}
		else cache.set(id,s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s);
	}
	for(const [id,deps] of edges){
		const seen=new Set();function back(k){if(k===id)return true;if(seen.has(k)||!edges.has(k))return false;seen.add(k);return [...edges.get(k)].some(back)}
		if([...deps].some(back))cache.set(id,Symbol.for('#CIRC!'));
	}
	let out='';for(const [id,ref] of refs){let s;try{const x=get(id);s=typeof x==='string'?JSON.stringify(x):typeof x==='boolean'?text(x):String(x)}catch(e){if(typeof e!=='symbol')throw e;s=e.description}out+=ref+'\t'+s+'\n'}return out;
}
for(const id of fs.readdirSync(input)){
	fs.mkdirSync(output+'/'+id,{recursive:true});fs.writeFileSync(output+'/'+id+'/values.txt',workbook(fs.readFileSync(input+'/'+id+'/workbook.txt','utf8')));
}
