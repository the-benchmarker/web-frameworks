/**
 * @file main.c
 * @brief the-benchmarker/web-frameworks v2 contract app with CWIST full GC.
 *
 *   GET  /                 -> 200, empty body
 *   GET  /user/:id         -> 200, {"id":"<8 digits>"}
 *   POST /user             -> 200, empty body
 *   GET  /serialization    -> 200, 100 x {"seed":"<8 lowercase letters>"}
 *   POST /deserialization  -> 200, {"count":100,"checksum":<sum of ids>}
 *   POST /upload           -> 200, {"first_byte":..,"last_byte":..,"checksum":"<sha256>"}
 *
 * See SCENARIO.md (v2 six-route scenario) for the full contract.
 */

#include <cwist/app.h>
#include <cwist/core/mem/alloc.h>
#include <cwist/core/mem/gc.h>
#include <cwist/core/utils/json_builder.h>
#include <cwist/net/http/multipart.h>
#include <cwist/net/http/query.h>

#include <cJSON.h>
#include <openssl/sha.h>

#include <math.h>
#include <stdbool.h>
#include <stdio.h>
#include <string.h>
#include <strings.h>

#define ID_LEN 8
#define SEED_LEN 8
#define SERIALIZATION_ITEMS 100
#define DESERIALIZATION_ITEMS 100
#define MAX_ITEM_ID 1000000

static void set_status(cwist_http_response *res, cwist_http_status_t status) {
    res->status_code = status;
}

/** Send a JSON body built with the framework's JSON builder. */
static void send_json(cwist_http_response *res, cwist_json_builder *jb) {
    const char *json = jb ? cwist_json_get_raw(jb) : NULL;
    if (!json) {
        set_status(res, CWIST_HTTP_INTERNAL_ERROR);
        return;
    }
    cwist_http_response_header_add(res, "Content-Type", "application/json");
    cwist_sstring_assign(res->body, json);
}

static bool has_query(const cwist_http_request *req) {
    return req->query && req->query->data && req->query->size > 0;
}

/**
 * Count the raw '&'-separated query parameters before the framework collapses
 * repeated names into one map entry.
 */
static size_t raw_query_param_count(const cwist_http_request *req) {
    if (!has_query(req)) return 0;
    size_t count = 1;
    for (size_t i = 0; i < req->query->size; i++) {
        if (req->query->data[i] == '&') count++;
    }
    return count;
}

/** Copy the media type (before any ';') lowercased and trimmed into @p out. */
static bool media_type(const cwist_http_request *req, char *out, size_t out_size) {
    const char *ct = cwist_http_header_get(req->headers, "Content-Type");
    if (!ct) return false;
    while (*ct == ' ' || *ct == '\t') ct++;
    size_t len = strcspn(ct, ";");
    while (len > 0 && (ct[len - 1] == ' ' || ct[len - 1] == '\t')) len--;
    if (len == 0 || len >= out_size) return false;
    for (size_t i = 0; i < len; i++) {
        char c = ct[i];
        out[i] = (c >= 'A' && c <= 'Z') ? (char)(c - 'A' + 'a') : c;
    }
    out[len] = '\0';
    return true;
}

static bool is_json_media_type(const char *type) {
    if (strcmp(type, "application/json") == 0 || strcmp(type, "text/x-json") == 0 ||
        strcmp(type, "application/jsonrequest") == 0)
        return true;
    /* Structured syntax suffix: type/subtype+json (RFC 6839). */
    const char *slash = strchr(type, '/');
    if (!slash || slash == type) return false;
    size_t sub_len = strlen(slash + 1);
    return sub_len > 5 && strcmp(slash + 1 + sub_len - 5, "+json") == 0;
}

static void empty(cwist_http_request *req, cwist_http_response *res) {
    (void)req;
    (void)res;
}

static void user_id(cwist_http_request *req, cwist_http_response *res) {
    const char *id = cwist_query_map_get(req->path_params, "id");
    if (!id || strlen(id) != ID_LEN) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }
    for (size_t i = 0; i < ID_LEN; i++) {
        if (id[i] < '0' || id[i] > '9') {
            set_status(res, CWIST_HTTP_BAD_REQUEST);
            return;
        }
    }

    cwist_json_builder *jb = cwist_json_builder_create();
    cwist_json_begin_object(jb);
    cwist_json_add_string(jb, "id", id);
    cwist_json_end_object(jb);
    send_json(res, jb);
    cwist_json_builder_destroy(jb);
}

static void serialization(cwist_http_request *req, cwist_http_response *res) {
    if (raw_query_param_count(req) != 1) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }
    const char *seed = cwist_query_map_get(req->query_params, "seed");
    if (!seed || strlen(seed) != SEED_LEN) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }
    for (size_t i = 0; i < SEED_LEN; i++) {
        if (seed[i] < 'a' || seed[i] > 'z') {
            set_status(res, CWIST_HTTP_BAD_REQUEST);
            return;
        }
    }

    cwist_json_builder *jb = cwist_json_builder_create();
    cwist_json_begin_array(jb, NULL);
    for (int i = 0; i < SERIALIZATION_ITEMS; i++) {
        cwist_json_begin_object(jb);
        cwist_json_add_string(jb, "seed", seed);
        cwist_json_end_object(jb);
    }
    cwist_json_end_array(jb);
    send_json(res, jb);
    cwist_json_builder_destroy(jb);
}

/** Sum the item IDs, or return -1 if the document does not match the schema. */
static long long checksum_items(const cJSON *root) {
    if (!cJSON_IsObject(root)) return -1;
    const cJSON *items = cJSON_GetObjectItemCaseSensitive(root, "items");
    if (!cJSON_IsArray(items) || cJSON_GetArraySize(items) != DESERIALIZATION_ITEMS) return -1;

    long long sum = 0;
    const cJSON *item;
    cJSON_ArrayForEach(item, items) {
        if (!cJSON_IsObject(item)) return -1;
        const cJSON *id = cJSON_GetObjectItemCaseSensitive(item, "id");
        if (!cJSON_IsNumber(id)) return -1;
        double v = id->valuedouble;
        if (v < 0 || v > MAX_ITEM_ID || floor(v) != v) return -1;
        sum += (long long)v;
    }
    return sum;
}

static void deserialization(cwist_http_request *req, cwist_http_response *res) {
    char type[128];
    if (!media_type(req, type, sizeof(type)) || !is_json_media_type(type)) {
        set_status(res, CWIST_HTTP_UNSUPPORTED_MEDIA_TYPE);
        return;
    }
    if (has_query(req) || !req->body || !req->body->data || req->body->size == 0) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }

    /* Reject trailing data after the document (e.g. two objects or garbage). */
    const char *end = NULL;
    cJSON *root = cJSON_ParseWithLengthOpts(req->body->data, req->body->size, &end, false);
    if (root) {
        const char *limit = req->body->data + req->body->size;
        while (end < limit && (*end == ' ' || *end == '\t' || *end == '\n' || *end == '\r')) end++;
        if (end != limit) {
            cJSON_Delete(root);
            root = NULL;
        }
    }
    long long sum = root ? checksum_items(root) : -1;
    cJSON_Delete(root);
    if (sum < 0) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }

    cwist_json_builder *jb = cwist_json_builder_create();
    cwist_json_begin_object(jb);
    cwist_json_add_int(jb, "count", DESERIALIZATION_ITEMS);
    cwist_json_add_int(jb, "checksum", (int)sum);
    cwist_json_end_object(jb);
    send_json(res, jb);
    cwist_json_builder_destroy(jb);
}

static void upload(cwist_http_request *req, cwist_http_response *res) {
    char type[128];
    if (!media_type(req, type, sizeof(type)) || strcmp(type, "multipart/form-data") != 0) {
        set_status(res, CWIST_HTTP_UNSUPPORTED_MEDIA_TYPE);
        return;
    }

    char *boundary =
        cwist_multipart_extract_boundary(cwist_http_header_get(req->headers, "Content-Type"));
    cwist_multipart_result *form = NULL;
    if (boundary && req->body && req->body->data) {
        form = cwist_multipart_parse(req->body->data, req->body->size, boundary);
    }
    cwist_free(boundary);
    if (!form) {
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }

    /* Exactly one uploaded file named "file". Parts with filename="" are
     * unselected file inputs; a "file" part without a filename is a text field. */
    const cwist_multipart_field *file = NULL;
    int files = 0;
    bool text_file_field = false;
    for (const cwist_multipart_field *f = form->fields; f; f = f->next) {
        if (!f->name || strcmp(f->name, "file") != 0) continue;
        if (!f->filename) {
            text_file_field = true;
        } else if (f->filename[0] != '\0') {
            file = f;
            files++;
        }
    }
    if (text_file_field || files != 1) {
        cwist_multipart_result_destroy(form);
        set_status(res, CWIST_HTTP_BAD_REQUEST);
        return;
    }

    unsigned char digest[SHA256_DIGEST_LENGTH];
    char hex[SHA256_DIGEST_LENGTH * 2 + 1];
    SHA256((const unsigned char *)file->data, file->data_len, digest);
    for (size_t i = 0; i < SHA256_DIGEST_LENGTH; i++) {
        snprintf(hex + i * 2, 3, "%02x", digest[i]);
    }

    cwist_json_builder *jb = cwist_json_builder_create();
    cwist_json_begin_object(jb);
    if (file->data_len > 0) {
        const unsigned char *bytes = (const unsigned char *)file->data;
        cwist_json_add_int(jb, "first_byte", bytes[0]);
        cwist_json_add_int(jb, "last_byte", bytes[file->data_len - 1]);
    } else {
        cwist_json_add_null(jb, "first_byte");
        cwist_json_add_null(jb, "last_byte");
    }
    cwist_json_add_string(jb, "checksum", hex);
    cwist_json_end_object(jb);
    cwist_multipart_result_destroy(form);
    send_json(res, jb);
    cwist_json_builder_destroy(jb);
}

int main(void) {
    cwist_full_gc(true);
    cwist_app *app = cwist_app_create();
    cwist_app_get(app, "/", empty);
    cwist_app_get(app, "/user/:id", user_id);
    cwist_app_post(app, "/user", empty);
    cwist_app_get(app, "/serialization", serialization);
    cwist_app_post(app, "/deserialization", deserialization);
    cwist_app_post(app, "/upload", upload);
    cwist_app_listen(app, 3000);
    cwist_app_destroy(app);
    return 0;
}
