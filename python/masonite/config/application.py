from masonite.environment import env

KEY = env("APP_KEY", "-RkDOqXojJIlsF_I8wWiUq_KRZ0PtGWTOZ676u5HtLg=")

# Production mode: HTTP exceptions (404, 405, ...) must keep their status
# instead of being rendered as debug exception pages with a 500 status.
DEBUG = env("APP_DEBUG", False)

HASHING = {
    "default": env("HASHING_FUNCTION", "bcrypt"),
    "bcrypt": {"rounds": 10},
    "argon2": {"memory": 1024, "threads": 2, "time": 2},
}

APP_URL = env("APP_URL", "http://0.0.0.0:3000/")
