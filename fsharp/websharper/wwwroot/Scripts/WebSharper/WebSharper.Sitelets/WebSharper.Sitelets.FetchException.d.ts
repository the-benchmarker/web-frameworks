export default class FetchException extends Error {
  response:Response;
  get Status():number
  get Response():Response
  constructor(response:Response)
}
