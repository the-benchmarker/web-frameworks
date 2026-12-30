from hashlib import sha256

from micropie import App


class Root(App):
    def index(self):
        return b""

    def user(self):
        request = self.request
        if request.method == "POST":
            return b""

        path = request.path_params
        if len(path) != 1:
            return 400, ""
        user_id = path[0]
        if len(user_id) != 8 or not user_id.isascii() or not user_id.isdigit():
            return 400, ""
        return {"id": user_id}

    def serialization(self, seed):
        if len(self.request.query_params) != 1 or not (
            len(seed) == 8 and seed.isascii() and seed.isalpha() and seed.islower()
        ):
            return 400, ""
        return [{"seed": seed}] * 100

    def deserialization(self, items):
        if (self.request.query_params or not isinstance(items, list) or len(items) != 100):
            return 400, ""

        checksum = 0
        try:
            for item in items:
                value = item["id"]
                if type(value) is not int and not (type(value) is float and value.is_integer()):
                    return 400, ""
                if not 0 <= value <= 1_000_000:
                    return 400, ""
                checksum += value
        except (KeyError, TypeError):
            return 400, ""
        return {"count": len(items), "checksum": int(checksum)}

    async def upload(self, file):
        if file is not self.request.files.get("file"):
            return 400, ""

        digest = sha256()
        first = last = None
        content = file["content"]
        while (chunk := await content.get()) is not None:
            if first is None:
                first = chunk[0]
            last = chunk[-1]
            digest.update(chunk)
        return {"first_byte": first, "last_byte": last, "checksum": digest.hexdigest()}


app = Root(
    keep_blank_query_values=True,
    body_types={"/deserialization": "json", "/upload": "multipart"},
)
