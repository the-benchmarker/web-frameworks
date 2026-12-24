import { AsyncLocalStorage } from 'node:async_hooks';
export const requests = new AsyncLocalStorage<Request>();
export function currentRequest() {
  const request = requests.getStore();
  if (!request) throw new Error('Missing request context');
  return request;
}
