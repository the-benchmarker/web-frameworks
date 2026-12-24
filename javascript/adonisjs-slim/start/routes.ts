import router from '@adonisjs/core/services/router';
import { home, user, serialize, deserialize, upload } from '../app/contract.js';

router.get('/', home);
router.get('/user/:id', user);
router.post('/user', home);
router.get('/serialization', serialize);
router.post('/deserialization', deserialize);
router.post('/upload', upload);
