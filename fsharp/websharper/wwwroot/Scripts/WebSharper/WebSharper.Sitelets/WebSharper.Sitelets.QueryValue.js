import Route from "./WebSharper.Sitelets.Route.js"
import { OfArray } from "../WebSharper.StdLib/Microsoft.FSharp.Collections.MapModule.js"
import { ofSeq } from "../WebSharper.StdLib/Microsoft.FSharp.Collections.ArrayModule.js"
import { ofArray, forAll } from "../WebSharper.StdLib/Microsoft.FSharp.Collections.ListModule.js"
import { concat, SplitChars, IsNullOrEmpty } from "../WebSharper.StdLib/Microsoft.FSharp.Core.StringModule.js"
import { Some } from "../WebSharper.StdLib/Microsoft.FSharp.Core.FSharpOption`1.js"
import { filter, map } from "../WebSharper.StdLib/Microsoft.FSharp.Collections.SeqModule.js"
export function Write(key, item, value){
  const o=item.Write(value);
  if(o==null)return null;
  else {
    const _1=Route.Empty;
    let _2=[Route.New(_1.Segments, OfArray(ofSeq(ofArray([[key, concat("/", Route.Combine(o.$0).Segments)]]))), _1.FormData, _1.Method, _1.Body)];
    return Some(_2);
  }
}
export function Parse(item, q){
  const _1=Route.Empty;
  let _2=Route.New(ofArray(SplitChars(q, ["/"], 0)), _1.QueryArgs, _1.FormData, _1.Method, _1.Body);
  let _3=item.Parse(_2);
  let _4=filter((_5) => forAll(IsNullOrEmpty, _5[0].Segments), _3);
  return map((t) => t[1], _4);
}
