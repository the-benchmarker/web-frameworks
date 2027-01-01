import Object from "./System.Object.js"
import { EndPoint, makeHeaders, makePayload, AjaxProvider } from "./WebSharper.Remoting.js"
import { GetCT, FromContinuations, Register, Return, Bind, Delay, Start, StartAsTask } from "./WebSharper.Concurrency.js"
import OperationCanceledException from "./System.OperationCanceledException.js"
export default class AjaxRemotingProvider extends Object {
  get Headers(){
    return[];
  }
  get EndPoint(){
    return EndPoint();
  }
  AsyncBase(m, data){
    const f=() => {
      const headers=makeHeaders(this.Headers);
      const payload=makePayload(data);
      const x=GetCT();
      const f_1=(a) => {
        const x_1=FromContinuations((ok, err, cc) => {
          const waiting=[true];
          const reg=Register(a, () => {
            if(waiting[0]){
              waiting[0]=false;
              cc(new OperationCanceledException("New", a));
            }
          });
          return AjaxProvider().Async(this.EndPoint+"/"+m, headers, payload, (x_2) => {
            if(waiting[0]){
              waiting[0]=false;
              reg.Dispose();
              ok(x_2);
            }
          }, (e) => {
            if(waiting[0]){
              waiting[0]=false;
              reg.Dispose();
              err(e);
            }
          });
        });
        const f_2=(a_1) => Return(JSON.parse(a_1));
        return Bind(x_1, (_1, _2) =>(f_2(_1))(_2));
      };
      return Bind(x, (_1, _2) =>(f_1(_1))(_2));
    };
    return Delay((_1, _2) =>(f(_1))(_2));
  }
  Send(m, data){
    Start(this.AsyncBase(m, data), null);
  }
  Task(m, data){
    return StartAsTask(this.AsyncBase(m, data), null);
  }
  Async(m, data){
    return this.AsyncBase(m, data);
  }
  Sync(m, data){
    const a=this.EndPoint+"/"+m;
    const a_1=makeHeaders(this.Headers);
    const a_2=makePayload(data);
    let _1=AjaxProvider().Sync(a, a_1, a_2);
    return JSON.parse(_1);
  }
}
