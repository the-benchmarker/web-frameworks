export default class FetchException extends Error {
  response;
  get Status(){
    return this.response.status;
  }
  get Response(){
    return this.response;
  }
  constructor(response){
    super("Response status is not successful: "+String(response.status)+" "+response.statusText);
    this.response=response;
  }
}
