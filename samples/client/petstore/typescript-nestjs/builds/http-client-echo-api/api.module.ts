import { Module, Global } from '@nestjs/common';
import { HttpClientModule } from '@nestjs/http-client';
import type { DynamicModule, Provider } from '@nestjs/common';
import { Configuration } from './configuration';
import type { AsyncConfiguration, ConfigurationFactory } from './configuration';

import { AuthService } from './api/auth.service';
import { BodyService } from './api/body.service';
import { FormService } from './api/form.service';
import { HeaderService } from './api/header.service';
import { PathService } from './api/path.service';
import { QueryService } from './api/query.service';

@Global()
@Module({
  imports:      [ HttpClientModule.register() ],
  exports:      [
    AuthService,
    BodyService,
    FormService,
    HeaderService,
    PathService,
    QueryService
  ],
  providers: [
    AuthService,
    BodyService,
    FormService,
    HeaderService,
    PathService,
    QueryService
  ]
})
export class ApiModule {
    public static forRoot(configurationFactory: () => Configuration): DynamicModule {
        return {
            module: ApiModule,
            providers: [ { provide: Configuration, useFactory: configurationFactory } ]
        };
    }

    /**
     * Register the module asynchronously.
     */
    static forRootAsync(options: AsyncConfiguration): DynamicModule {
        const providers = [...this.createAsyncProviders(options)];
        return {
            module: ApiModule,
            imports: options.imports || [],
            providers,
            exports: providers,
        };
    }

    private static createAsyncProviders(options: AsyncConfiguration): Provider[] {
        if (options.useClass) {
            return [
                this.createAsyncConfigurationProvider(options),
                {
                    provide: options.useClass,
                    useClass: options.useClass,
                },
            ];
        }
        return [this.createAsyncConfigurationProvider(options)];
    }

    private static createAsyncConfigurationProvider(
        options: AsyncConfiguration,
    ): Provider {
        if (options.useFactory) {
            return {
                provide: Configuration,
                useFactory: options.useFactory,
                inject: options.inject || [],
            };
        }
        return {
            provide: Configuration,
            useFactory: async (optionsFactory: ConfigurationFactory) =>
                await optionsFactory.createConfiguration(),
            inject: (options.useExisting && [options.useExisting]) || (options.useClass && [options.useClass]) || [],
        };
    }
}
