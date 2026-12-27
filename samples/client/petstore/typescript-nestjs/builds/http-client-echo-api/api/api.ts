export * from './auth.service';
import { AuthService } from './auth.service';
export * from './auth.serviceInterface'
export * from './body.service';
import { BodyService } from './body.service';
export * from './body.serviceInterface'
export * from './form.service';
import { FormService } from './form.service';
export * from './form.serviceInterface'
export * from './header.service';
import { HeaderService } from './header.service';
export * from './header.serviceInterface'
export * from './path.service';
import { PathService } from './path.service';
export * from './path.serviceInterface'
export * from './query.service';
import { QueryService } from './query.service';
export * from './query.serviceInterface'
export const APIS = [AuthService, BodyService, FormService, HeaderService, PathService, QueryService];
