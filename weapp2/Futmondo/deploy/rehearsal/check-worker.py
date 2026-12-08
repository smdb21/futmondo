"""Run with the application root on PYTHONPATH. Only the database Store is used."""
import asyncio
import os
import uuid

import httpx

from worker.main import Store


async def main():
    url = os.environ["REHEARSAL_REST_URL"].rstrip("/")
    jwt = os.environ["REHEARSAL_SERVICE_JWT"]
    account = "rehearsal_" + uuid.uuid4().hex
    async with httpx.AsyncClient(timeout=15, trust_env=False) as client:
        store = Store(client, url, jwt)
        result = await store.read_cached({"p_account": account, "p_versions": {}})
        assert result["account"] is None
        assert result["resources"] == [] and result["jobs"] == []
        anonymous = await client.get(store.url + "user_page_preferences", params={"limit": 0})
        assert anonymous.status_code == 401
        bare = await client.get(store.url.removesuffix("rest/v1/") + "user_page_preferences")
        assert bare.status_code == 404
    print("PASS worker cache RPC, anonymous rejection and prefix routing")


if __name__ == "__main__":
    asyncio.run(main())
