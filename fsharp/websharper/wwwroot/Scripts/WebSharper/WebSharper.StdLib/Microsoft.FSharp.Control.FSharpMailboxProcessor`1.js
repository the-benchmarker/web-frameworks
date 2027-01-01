import Object from "./System.Object.js"
import { Start, Return, Bind, Delay, Zero, FromContinuations, TryWith, Register } from "./WebSharper.Concurrency.js"
import TimeoutException from "./System.TimeoutException.js"
import { Equals } from "./Microsoft.FSharp.Core.Operators.Unchecked.js"
import { Some } from "./Microsoft.FSharp.Core.FSharpOption`1.js"
import { FailWith } from "./Microsoft.FSharp.Core.Operators.js"
import FSharpEvent from "./Microsoft.FSharp.Control.FSharpEvent`1.js"
import LinkedList from "./System.Collections.Generic.LinkedList`1.js"
export default class FSharpMailboxProcessor extends Object {
  initial;
  token;
  started;
  errorEvent;
  mailbox;
  savedCont;
  DefaultTimeout;
  static Start(initial, token){
    const mb=new FSharpMailboxProcessor(initial, token);
    mb.Start();
    return mb;
  }
  dequeue(){
    const f=this.mailbox.n.v;
    this.mailbox.RemoveFirst();
    return f;
  }
  resume(){
    const m=this.savedCont;
    if(m!=null&&m.$==1){
      const c=m.$0;
      this.savedCont=null;
      this.startAsync(c);
    }
    else void 0;
  }
  startAsync(a){
    Start(a, this.token);
  }
  Scan(scanner, timeout){
    const f=() => {
      const x=this.TryScan(scanner, timeout);
      const f_1=(a) => {
        let _1;
        if(a!=null&&a.$==1)_1=a.$0;
        else throw new TimeoutException("New");
        return Return(_1);
      };
      return Bind(x, (_1, _2) =>(f_1(_1))(_2));
    };
    return Delay((_1, _2) =>(f(_1))(_2));
  }
  TryScan(scanner, timeout){
    const this_1=this;
    const d=this.DefaultTimeout_1;
    const timeout_1=timeout==null?d:timeout.$0;
    const f=() => {
      let m, found;
      m=this.mailbox.n;
      found=null;
      while(!Equals(m, null))
        {
          const m_1=scanner(m.v);
          if(m_1==null)m=m.n;
          else {
            this.mailbox.Remove_1(m);
            m=null;
            found=m_1;
          }
        }
      const m_2=found;
      if(m_2!=null&&m_2.$==1){
        const x=m_2.$0;
        const f_1=(a) => Return(Some(a));
        return Bind(x, (_1, _2) =>(f_1(_1))(_2));
      }
      else {
        const c=(ok) => {
          if(timeout_1<0){
            function scanNext(){
              const f_2=() => {
                const m_3=scanner(this_1.mailbox.n.v);
                if(m_3!=null&&m_3.$==1){
                  const c_1=m_3.$0;
                  this_1.mailbox.RemoveFirst();
                  const f_3=(a) => {
                    ok(Some(a));
                    return Zero();
                  };
                  return Bind(c_1, (_3, _4) =>(f_3(_3))(_4));
                }
                else {
                  scanNext();
                  return Zero();
                }
              };
              let _1=Delay((_3, _4) =>(f_2(_3))(_4));
              let _2=Some(_1);
              this_1.savedCont=_2;
            }
            scanNext();
          }
          else {
            const waiting=[true];
            const pending=setTimeout(() => {
              if(waiting[0]){
                waiting[0]=false;
                this.savedCont=null;
                ok(null);
              }
            }, timeout_1);
            function scanNext_1(){
              const f_2=() => {
                const m_3=scanner(this_1.mailbox.n.v);
                if(m_3!=null&&m_3.$==1){
                  const c_1=m_3.$0;
                  this_1.mailbox.RemoveFirst();
                  const f_3=(a) => waiting[0]?(waiting[0]=false,clearTimeout(pending),ok(Some(a)),Zero()):Zero();
                  return Bind(c_1, (_3, _4) =>(f_3(_3))(_4));
                }
                else {
                  scanNext_1();
                  return Zero();
                }
              };
              let _1=Delay((_3, _4) =>(f_2(_3))(_4));
              let _2=Some(_1);
              this_1.savedCont=_2;
            }
            scanNext_1();
          }
        };
        return FromContinuations((_1, _2, _3) => c.apply(null, [_1, _2, _3]));
      }
    };
    return Delay((_1, _2) =>(f(_1))(_2));
  }
  PostAndAsyncReply(msgf, timeout){
    const f=() => {
      const x=this.PostAndTryAsyncReply(msgf, timeout);
      const f_1=(a) => {
        let _1;
        if(a!=null&&a.$==1)_1=a.$0;
        else throw new TimeoutException("New");
        return Return(_1);
      };
      return Bind(x, (_1, _2) =>(f_1(_1))(_2));
    };
    return Delay((_1, _2) =>(f(_1))(_2));
  }
  PostAndTryAsyncReply(msgf, timeout){
    const d=this.DefaultTimeout_1;
    const timeout_1=timeout==null?d:timeout.$0;
    const c=(ok) => {
      if(timeout_1<0){
        this.mailbox.AddLast(msgf((x) => ok(Some(x))));
        this.resume();
      }
      else {
        const waiting=[true];
        this.mailbox.AddLast(msgf((res) => {
          if(waiting[0]){
            waiting[0]=false;
            ok(Some(res));
          }
        }));
        this.resume();
        setTimeout(() => {
          if(waiting[0]){
            waiting[0]=false;
            ok(null);
          }
        }, timeout_1);
      }
    };
    return FromContinuations((_1, _2, _3) => c.apply(null, [_1, _2, _3]));
  }
  get CurrentQueueLength(){
    return this.mailbox.c;
  }
  Receive(timeout){
    const f=() => {
      const x=this.TryReceive(timeout);
      const f_1=(a) => {
        let _1;
        if(a!=null&&a.$==1)_1=a.$0;
        else throw new TimeoutException("New");
        return Return(_1);
      };
      return Bind(x, (_1, _2) =>(f_1(_1))(_2));
    };
    return Delay((_1, _2) =>(f(_1))(_2));
  }
  TryReceive(timeout){
    const d=this.DefaultTimeout_1;
    const timeout_1=timeout==null?d:timeout.$0;
    const c=(ok) => {
      if(Equals(this.mailbox.n, null)){
        if(timeout_1<0){
          const f=() => {
            ok(Some(this.dequeue()));
            return Zero();
          };
          let _1=Delay((_5, _6) =>(f(_5))(_6));
          let _2=Some(_1);
          this.savedCont=_2;
        }
        else {
          const waiting=[true];
          const pending=setTimeout(() => {
            if(waiting[0]){
              waiting[0]=false;
              this.savedCont=null;
              ok(null);
            }
          }, timeout_1);
          const f_1=() => waiting[0]?(waiting[0]=false,clearTimeout(pending),ok(Some(this.dequeue())),Zero()):Zero();
          let _3=Delay((_5, _6) =>(f_1(_5))(_6));
          let _4=Some(_3);
          this.savedCont=_4;
        }
      }
      else ok(Some(this.dequeue()));
    };
    return FromContinuations((_1, _2, _3) => c.apply(null, [_1, _2, _3]));
  }
  Start(){
    if(this.started)FailWith("The MailboxProcessor has already been started.");
    else {
      this.started=true;
      const f=() => {
        const f_1=() => {
          const x=this.initial(this);
          const f_3=() => Return(null);
          return Bind(x, (_2, _3) =>(f_3(_2))(_3));
        };
        const a=Delay((_2, _3) =>(f_1(_2))(_3));
        const f_2=(a_1) => {
          this.errorEvent.event.Trigger(a_1);
          return Zero();
        };
        return TryWith(a, (_2, _3) =>(f_2(_2))(_3));
      };
      let _1=Delay((_2, _3) =>(f(_2))(_3));
      this.startAsync(_1);
    }
  }
  set DefaultTimeout_1(v){
    this.DefaultTimeout=v;
  }
  get DefaultTimeout_1(){
    return this.DefaultTimeout;
  }
  remove_Error(handler){
    this.errorEvent.event.RemoveHandler(handler);
  }
  add_Error(handler){
    this.errorEvent.event.AddHandler(handler);
  }
  get Error(){
    return this.errorEvent.event;
  }
  constructor(initial, token){
    super();
    this.initial=initial;
    this.token=token;
    this.started=false;
    this.errorEvent=new FSharpEvent();
    this.mailbox=new LinkedList("New");
    this.savedCont=null;
    const m=this.token;
    if(m==null){ }
    else Register(m.$0, () => {
      this.resume();
    });
    this.DefaultTimeout=-1;
  }
}
