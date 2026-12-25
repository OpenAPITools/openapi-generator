export * from './pet.service.js';
import { PetService } from './pet.service.js';
export * from './pet.serviceInterface.js'
export * from './store.service.js';
import { StoreService } from './store.service.js';
export * from './store.serviceInterface.js'
export * from './user.service.js';
import { UserService } from './user.service.js';
export * from './user.serviceInterface.js'
export const APIS = [PetService, StoreService, UserService];
