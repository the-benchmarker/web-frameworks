import { wrap } from 'vixeny';
import * as contract from './contract.ts';
export default wrap()()
  .petitionWithoutCTX({ path: '/', method: 'GET', r: () => contract.home() })
  .petitionWithoutCTX({ path: '/user/:id', method: 'GET', r: (r) => contract.user(decodeURIComponent(new URL(r.url).pathname.split('/').pop() ?? '')) })
  .petitionWithoutCTX({ path: '/user', method: 'POST', r: () => contract.createUser() })
  .petitionWithoutCTX({ path: '/serialization', method: 'GET', r: contract.serialize })
  .petitionWithoutCTX({ path: '/deserialization', method: 'POST', r: contract.deserialize })
  .petitionWithoutCTX({ path: '/upload', method: 'POST', r: contract.upload });
