- unreleased
    - Disable Swagger UI online validator calls by setting `validatorUrl: null`.
    - Add `swaggerSchemaUIServerWithOAuth` variants to pass options to Swagger UI
      `initOAuth`.

- 0.3.5.4.14.0
    - Update to `swagger-ui-4.14.0`

- 0.3.5.3.47.1
    - Update to `swagger-ui-3.47.1`
    - Generalize `swaggerSchemaUIServer` to support arbitrary `Value` instead of hardcoded `Swagger`
      type.

- 0.3.4.3.46.0
    - Update to `swagger-ui-3.46.0`

- 0.3.4.3.37.2
    - Update to `swagger-ui-3.37.2`
	- Add `swaggerSchemaUIServerT` and `swaggerSchemaUIServerT'`

- 0.3.4.3.36.1
    - Update to `swagger-ui-3.36.1`

- 0.3.4.3.23.11
    - Update to `swagger-ui-3.23.11`

- 0.3.4.3.22.2
    - Fix #67: We didn't use served `swagger.json`

- 0.3.3.3.22.2
    - Update to `swagger-ui-3.22.2`
    - Add `swaggerSchemaUIServer'`

- 0.3.2.3.19.3
    - Update to `swagger-ui-3.19.3`
    - Add GHC-8.6 support
    - Drop `servant<0.14` support

- 0.3.0.3.13.2
    - Update to `swagger-ui-3.13.2`
    - Split package into multiple packages:
        - [`servant-swagger-ui-core`](http://hackage.haskell.org/package/servant-swagger-ui-core)
        - [`servant-swagger-ui-redoc`](http://hackage.haskell.org/package/servant-swagger-ui-redoc)
        - [`servant-swagger-ui-jensoleg`](http://hackage.haskell.org/package/servant-swagger-ui-jensoleg)

- 0.2.5.3.9.1
    - Support `servant-0.13`
    - Update to `swagger-ui-3.9.1`

- 0.2.4.3.4.0
    - Update to `swagger-ui-3.4.0`

- 0.2.4.3.0.20
    - Update to `swagger-ui-3.0.20`

- 0.2.3.2.2.8
    - Support `servant-0.11`

- 0.2.2.2.2.8
    - Support `servant-0.10`

- 0.2.1.2.2.8
    - Update to `swagger-ui-2.2.8`
    - Add support for [jensoleg](https://github.com/jensoleg/swagger-ui>) theme

- 0.2.0.2.1.5

    - Introduce `SwaggerSchemaUI`, this fixes
      [Swagger UI does not work when nested](https://github.com/phadej/servant-swagger-ui/issues/8) issue
      by sacrificing some subjective flexibility.
    - update bundled swagger-ui to version 2.1.5

- 0.1.1.2.1.4

    - Documentation and example improvements
