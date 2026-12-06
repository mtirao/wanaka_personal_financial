# wanaka-personal-financial-backend

Single Haskell (Servant + Warp + hasql/Rel8) backend for the Wanaka Personal Financial app: cookie sign-in, profile, assets and debts with dated valuations, daily expenses, preferences, exchange rates and net worth. It replaces wanaka_bff, wanaka_authentication, wanaka_profiles and wanaka_financial.

```bash
createdb wanaka_personal_financial
psql -d wanaka_personal_financial -f db/schema.sql
cp application.conf.example application.conf        # set the DB user/password
scripts/migrate_from_microservices.sh               # optional: import data from the old services' databases
stack build
stack exec wanaka-personal-financial-backend -- user add you@example.com   # if you didn't import users
stack exec wanaka-personal-financial-backend        # http://localhost:4000, API under /api
```

See [CLAUDE.md](CLAUDE.md) for the API, auth model and conventions; `openapi.json` is the generated spec.
