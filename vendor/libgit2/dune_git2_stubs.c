#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#ifdef _WIN32
# include <windows.h>
# include <direct.h>
# include <io.h>
# ifndef O_BINARY
#  define O_BINARY _O_BINARY
# endif
#else
# include <unistd.h>
# ifndef O_BINARY
#  define O_BINARY 0
# endif
#endif

#include <git2.h>

/* Exposed from vendor/libgit2/src/libgit2/dune_git2_disabled.c */
typedef int (*dune_git2_config_entry_cb)(
	const char *section,
	const char *var_name,
	const char *var_value,
	void *payload);

extern int dune_git2_config_parse_memory(
	const char *data,
	size_t len,
	dune_git2_config_entry_cb cb,
	void *payload);

#define MAX_TREE_DEPTH 512

static char *dune_strdup(const char *s)
{
	size_t n = strlen(s) + 1;
	char *p = (char *)malloc(n);
	if (p)
		memcpy(p, s, n);
	return p;
}

static void dune_strerror(int errnum, char *buf, size_t buflen)
{
	if (buflen == 0)
		return;
#if defined(_WIN32)
	if (strerror_s(buf, buflen, errnum) != 0)
		snprintf(buf, buflen, "errno %d", errnum);
#elif defined(_GNU_SOURCE) && defined(__GLIBC__)
	char *msg = strerror_r(errnum, buf, buflen);
	if (msg != buf)
		snprintf(buf, buflen, "%s", msg);
#else
	if (strerror_r(errnum, buf, buflen) != 0)
		snprintf(buf, buflen, "errno %d", errnum);
#endif
}

static value alloc_tag1(int tag, value v)
{
	CAMLparam1(v);
	CAMLlocal1(res);
	res = caml_alloc_small(1, tag);
	Field(res, 0) = v;
	CAMLreturn(res);
}

#define val_ok(v)    alloc_tag1(0, (v))
#define val_some(v)  alloc_tag1(0, (v))
#define val_error(v) alloc_tag1(1, (v))

static value val_cons_pair(value v_a, value v_b, value v_tail)
{
	CAMLparam3(v_a, v_b, v_tail);
	CAMLlocal2(v_pair, v_cons);
	v_pair = caml_alloc_small(2, 0);
	Field(v_pair, 0) = v_a;
	Field(v_pair, 1) = v_b;
	v_cons = caml_alloc_small(2, 0);
	Field(v_cons, 0) = v_pair;
	Field(v_cons, 1) = v_tail;
	CAMLreturn(v_cons);
}

static value val_git_error(const char *fallback)
{
	const git_error *err = git_error_last();
	const char *msg = (err && err->message) ? err->message : fallback;
	return val_error(caml_copy_string(msg));
}

static void oid_of_val(git_oid *out, value v)
{
	if (caml_string_length(v) != GIT_OID_SHA1_SIZE)
		caml_invalid_argument("Dune_git2.Oid: expected 20-byte OID");
	memcpy(out->id, Bytes_val(v), GIT_OID_SHA1_SIZE);
}

static value val_of_oid(const git_oid *oid)
{
	value v = caml_alloc_string(GIT_OID_SHA1_SIZE);
	memcpy(Bytes_val(v), oid->id, GIT_OID_SHA1_SIZE);
	return v;
}

static int is_root_path(const char *p)
{
	return p[0] == '\0' || (p[0] == '.' && p[1] == '\0');
}

#define PKGS_TREE_CACHE_SLOTS 4

typedef struct {
	int valid;
	git_oid root_oid;
	git_tree *pkgs_tree; /* NULL if root has no "packages" subtree */
} pkgs_tree_slot;

typedef struct {
	git_repository *repo;
	git_odb *odb;
	pkgs_tree_slot pkgs_cache[PKGS_TREE_CACHE_SLOTS];
	unsigned int pkgs_cache_next;
} dune_git2_repo;

#define Repo_val(v) ((dune_git2_repo *)Data_custom_val(v))

static void clear_pkgs_cache(dune_git2_repo *r)
{
	for (int i = 0; i < PKGS_TREE_CACHE_SLOTS; i++) {
		if (r->pkgs_cache[i].valid && r->pkgs_cache[i].pkgs_tree) {
			git_tree_free(r->pkgs_cache[i].pkgs_tree);
			r->pkgs_cache[i].pkgs_tree = NULL;
		}
		r->pkgs_cache[i].valid = 0;
	}
}

static void repo_finalize(value v)
{
	dune_git2_repo *r = Repo_val(v);
	clear_pkgs_cache(r);
	if (r->odb) {
		git_odb_free(r->odb);
		r->odb = NULL;
	}
	if (r->repo) {
		git_repository_free(r->repo);
		r->repo = NULL;
	}
}

static struct custom_operations repo_ops = {
	"dune.git2.repo",
	repo_finalize,
	custom_compare_default,
	custom_hash_default,
	custom_serialize_default,
	custom_deserialize_default,
	custom_compare_ext_default,
	custom_fixed_length_default
};

static value finish_repo_open(git_repository *repo)
{
	CAMLparam0();
	CAMLlocal1(v_repo);
	git_odb *odb = NULL;
	if (git_repository_odb(&odb, repo) < 0) {
		git_repository_free(repo);
		CAMLreturn(val_git_error("failed to open git odb"));
	}
	v_repo = caml_alloc_custom(&repo_ops, sizeof(dune_git2_repo), 1, 64);
	dune_git2_repo *r = Repo_val(v_repo);
	memset(r, 0, sizeof(*r));
	r->repo = repo;
	r->odb = odb;
	CAMLreturn(val_ok(v_repo));
}

#define BARE_OPEN_FLAGS \
	(GIT_REPOSITORY_OPEN_NO_SEARCH | GIT_REPOSITORY_OPEN_BARE | GIT_REPOSITORY_OPEN_NO_DOTGIT)

CAMLprim value dune_git2_init(value v_unit)
{
	CAMLparam1(v_unit);
	int rc = git_libgit2_init();
	if (rc < 0)
		caml_failwith("git_libgit2_init failed");
	if (rc == 1) {
		/* opam-repository's packages/ tree is ~200KB; libgit2's default 4KB tree
		 * cache cap would otherwise re-inflate and re-parse it on every lookup. */
		git_libgit2_opts(GIT_OPT_SET_CACHE_OBJECT_LIMIT, GIT_OBJECT_TREE,
		                 (size_t)(4 * 1024 * 1024));
		git_libgit2_opts(GIT_OPT_ENABLE_STRICT_HASH_VERIFICATION, 0);
		git_libgit2_opts(GIT_OPT_DISABLE_PACK_KEEP_FILE_CHECKS, 1);
		git_libgit2_opts(GIT_OPT_SET_OWNER_VALIDATION, 0);
		/* Skip global/system/XDG/ProgramData gitconfig probing on repo open. */
		git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_SYSTEM, "");
		git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_GLOBAL, "");
		git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_XDG, "");
		git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_PROGRAMDATA, "");
	}
	CAMLreturn(Val_unit);
}

CAMLprim value dune_git2_repo_open(value v_path)
{
	CAMLparam1(v_path);
	git_repository *repo = NULL;
	if (git_repository_open_ext(&repo, String_val(v_path), BARE_OPEN_FLAGS, NULL) < 0)
		CAMLreturn(val_git_error("failed to open git repository"));
	CAMLreturn(finish_repo_open(repo));
}

CAMLprim value dune_git2_repo_init_bare(value v_path)
{
	CAMLparam1(v_path);
	git_repository *repo = NULL;
	if (git_repository_init(&repo, String_val(v_path), 1) < 0)
		CAMLreturn(val_git_error("failed to initialize bare git repository"));
	CAMLreturn(finish_repo_open(repo));
}

CAMLprim value dune_git2_odb_refresh(value v_repo)
{
	CAMLparam1(v_repo);
	dune_git2_repo *r = Repo_val(v_repo);
	clear_pkgs_cache(r);
	(void)git_odb_refresh(r->odb);
	CAMLreturn(Val_unit);
}

CAMLprim value dune_git2_odb_exists(value v_repo, value v_oid)
{
	CAMLparam2(v_repo, v_oid);
	git_odb *odb = Repo_val(v_repo)->odb;
	git_oid oid;
	oid_of_val(&oid, v_oid);
	int exists = git_odb_exists(odb, &oid);
	CAMLreturn(Val_bool(exists > 0));
}

CAMLprim value dune_git2_revparse_commit(value v_repo, value v_spec)
{
	CAMLparam2(v_repo, v_spec);
	CAMLlocal1(v_oid);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_object *obj = NULL;
	git_object *peeled = NULL;
	if (git_revparse_single(&obj, repo, String_val(v_spec)) < 0)
		CAMLreturn(Val_int(0));
	if (git_object_peel(&peeled, obj, GIT_OBJECT_COMMIT) < 0) {
		git_object_free(obj);
		CAMLreturn(Val_int(0));
	}
	git_oid out_oid = *git_object_id(peeled);
	git_object_free(peeled);
	git_object_free(obj);
	v_oid = val_of_oid(&out_oid);
	CAMLreturn(val_some(v_oid));
}

CAMLprim value dune_git2_reference_create_force(value v_repo, value v_name, value v_target)
{
	CAMLparam3(v_repo, v_name, v_target);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_oid oid;
	oid_of_val(&oid, v_target);
	git_reference *ref = NULL;
	if (git_reference_create(&ref, repo, String_val(v_name), &oid, 1, NULL) < 0)
		CAMLreturn(val_git_error("failed to create reference"));
	git_reference_free(ref);
	CAMLreturn(val_ok(Val_unit));
}

CAMLprim value dune_git2_commit_tree_id(value v_repo, value v_rev_oid)
{
	CAMLparam2(v_repo, v_rev_oid);
	CAMLlocal1(v_tree_oid);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_oid oid;
	oid_of_val(&oid, v_rev_oid);
	git_object *obj = NULL;
	git_object *tree = NULL;
	if (git_object_lookup(&obj, repo, &oid, GIT_OBJECT_ANY) < 0)
		CAMLreturn(val_git_error("failed to look up object"));
	if (git_object_peel(&tree, obj, GIT_OBJECT_TREE) < 0) {
		git_object_free(obj);
		CAMLreturn(val_git_error("failed to peel object to tree"));
	}
	git_oid tree_oid = *git_object_id(tree);
	git_object_free(tree);
	git_object_free(obj);
	v_tree_oid = val_of_oid(&tree_oid);
	CAMLreturn(val_ok(v_tree_oid));
}

static int read_blob_to_ocaml(git_odb *odb, const git_oid *oid,
                              value *out_str, const char *ctx_name)
{
	git_odb_object *obj = NULL;
	if (git_odb_read(&obj, odb, oid) < 0)
		return -1;
	if (git_odb_object_type(obj) != GIT_OBJECT_BLOB) {
		git_odb_object_free(obj);
		return -1;
	}
	size_t sz = git_odb_object_size(obj);
	if (sz > (size_t)Max_wosize * sizeof(value) - 1) {
		git_odb_object_free(obj);
		caml_invalid_argument(ctx_name);
	}
	value v = caml_alloc_string(sz);
	if (sz > 0)
		memcpy(Bytes_val(v), git_odb_object_data(obj), sz);
	git_odb_object_free(obj);
	*out_str = v;
	return 0;
}

CAMLprim value dune_git2_read_blobs(value v_repo, value v_oids)
{
	CAMLparam2(v_repo, v_oids);
	CAMLlocal2(v_res, v_str);
	/* Copy C-heap pointer before OCaml allocations, which may move v_repo. */
	git_odb *odb = Repo_val(v_repo)->odb;
	mlsize_t n = Wosize_val(v_oids);
	v_res = caml_alloc(n, 0);
	/* Initialize every slot before any allocating call to keep GC roots valid. */
	for (mlsize_t i = 0; i < n; i++)
		Field(v_res, i) = Val_unit;
	for (mlsize_t i = 0; i < n; i++) {
		git_oid oid;
		oid_of_val(&oid, Field(v_oids, i));
		if (read_blob_to_ocaml(odb, &oid, &v_str,
		                       "Dune_git2.Repo.read_blobs: blob exceeds Max_string_length") < 0)
			CAMLreturn(val_error(Val_long((long)i)));
		Store_field(v_res, i, v_str);
	}
	CAMLreturn(val_ok(v_res));
}

static int lookup_subtree(git_tree **out, git_repository *repo,
                          const git_oid *root_oid, const char *path)
{
	git_tree *root = NULL;
	if (git_tree_lookup(&root, repo, root_oid) < 0)
		return -1;
	if (is_root_path(path)) {
		*out = root;
		return 0;
	}
	git_tree_entry *ent = NULL;
	if (git_tree_entry_bypath(&ent, root, path) < 0) {
		git_tree_free(root);
		return -1;
	}
	git_tree_free(root);
	if (git_tree_entry_type(ent) != GIT_OBJECT_TREE) {
		git_tree_entry_free(ent);
		return -1;
	}
	git_oid sub_oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	return git_tree_lookup(out, repo, &sub_oid);
}

CAMLprim value dune_git2_tree_read_blob_bypath(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal1(v_str);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_odb *odb = Repo_val(v_repo)->odb;
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	if (is_root_path(path))
		CAMLreturn(Val_int(0));
	git_tree *root = NULL;
	if (git_tree_lookup(&root, repo, &tree_oid) < 0)
		CAMLreturn(Val_int(0));
	git_tree_entry *ent = NULL;
	int err = git_tree_entry_bypath(&ent, root, path);
	git_tree_free(root);
	if (err < 0)
		CAMLreturn(Val_int(0));
	if (git_tree_entry_type(ent) != GIT_OBJECT_BLOB) {
		git_tree_entry_free(ent);
		CAMLreturn(Val_int(0));
	}
	git_oid blob_oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	if (read_blob_to_ocaml(odb, &blob_oid, &v_str,
	                       "Dune_git2.Repo.tree_read_blob_bypath: blob exceeds Max_string_length") < 0)
		CAMLreturn(Val_int(0));
	CAMLreturn(val_some(v_str));
}

/* Matches [type entry_kind = Blob of Oid.t | Tree | Commit of Oid.t]:
 * constant constructor Tree -> Val_int(0), non-constant Blob -> tag 0, Commit -> tag 1. */
static value val_entry_kind(git_object_t type, const git_oid *oid)
{
	CAMLparam0();
	CAMLlocal1(v_oid);
	if (type == GIT_OBJECT_TREE)
		CAMLreturn(Val_int(0));
	v_oid = val_of_oid(oid);
	int tag = (type == GIT_OBJECT_COMMIT) ? 1 : 0;
	CAMLreturn(alloc_tag1(tag, v_oid));
}

CAMLprim value dune_git2_tree_entry_kind(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal1(v_kind);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	if (is_root_path(path)) {
		v_kind = val_entry_kind(GIT_OBJECT_TREE, &tree_oid);
		CAMLreturn(val_some(v_kind));
	}
	git_tree *root = NULL;
	if (git_tree_lookup(&root, repo, &tree_oid) < 0)
		CAMLreturn(Val_int(0));
	git_tree_entry *ent = NULL;
	int err = git_tree_entry_bypath(&ent, root, path);
	git_tree_free(root);
	if (err < 0)
		CAMLreturn(Val_int(0));
	git_object_t type = git_tree_entry_type(ent);
	git_oid oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	if (type != GIT_OBJECT_BLOB && type != GIT_OBJECT_TREE && type != GIT_OBJECT_COMMIT)
		CAMLreturn(Val_int(0));
	v_kind = val_entry_kind(type, &oid);
	CAMLreturn(val_some(v_kind));
}

/* Direct reverse-order build with zero C heap allocations per entry. */
CAMLprim value dune_git2_tree_list_immediate(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal3(v_list, v_name, v_kind);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	git_tree *dir = NULL;
	if (lookup_subtree(&dir, repo, &tree_oid, String_val(v_path)) < 0)
		CAMLreturn(Val_emptylist);

	v_list = Val_emptylist;
	size_t count = git_tree_entrycount(dir);
	for (size_t i = count; i > 0; i--) {
		const git_tree_entry *e = git_tree_entry_byindex(dir, i - 1);
		git_object_t t = git_tree_entry_type(e);
		if (t == GIT_OBJECT_BLOB || t == GIT_OBJECT_TREE || t == GIT_OBJECT_COMMIT) {
			v_name = caml_copy_string(git_tree_entry_name(e));
			v_kind = val_entry_kind(t, git_tree_entry_id(e));
			v_list = val_cons_pair(v_name, v_kind, v_list);
		}
	}
	git_tree_free(dir);
	CAMLreturn(v_list);
}

typedef struct {
	value *v_prefix;
	size_t prefix_len;
	value *v_blobs;
	value *v_commits;
} tree_walk_state;

static int tree_walk_cb(const char *root, const git_tree_entry *entry, void *payload)
{
	tree_walk_state *st = (tree_walk_state *)payload;
	git_object_t t = git_tree_entry_type(entry);
	if (t != GIT_OBJECT_BLOB && t != GIT_OBJECT_COMMIT)
		return 0;

	const char *name = git_tree_entry_name(entry);
	size_t rlen = strlen(root);
	size_t nlen = strlen(name);
	size_t sep = (st->prefix_len > 0) ? 1 : 0;
	size_t total = st->prefix_len + sep + rlen + nlen;

	CAMLparam0();
	CAMLlocal3(v_path, v_oid, v_cons);
	v_path = caml_alloc_string(total);
	unsigned char *dst = Bytes_val(v_path);
	if (st->prefix_len > 0) {
		memcpy(dst, String_val(*st->v_prefix), st->prefix_len);
		dst += st->prefix_len;
		*dst++ = '/';
	}
	if (rlen > 0) {
		memcpy(dst, root, rlen);
		dst += rlen;
	}
	memcpy(dst, name, nlen);

	if (t == GIT_OBJECT_BLOB) {
		v_oid = val_of_oid(git_tree_entry_id(entry));
		*st->v_blobs = val_cons_pair(v_path, v_oid, *st->v_blobs);
	} else {
		v_cons = caml_alloc_small(2, 0);
		Field(v_cons, 0) = v_path;
		Field(v_cons, 1) = *st->v_commits;
		*st->v_commits = v_cons;
	}
	CAMLreturnT(int, 0);
}

CAMLprim value dune_git2_tree_list_blobs_recursive(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal3(v_blobs, v_commits, v_pair);
	git_repository *repo = Repo_val(v_repo)->repo;
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	git_tree *dir = NULL;
	v_blobs = Val_emptylist;
	v_commits = Val_emptylist;
	if (lookup_subtree(&dir, repo, &tree_oid, path) == 0) {
		size_t prefix_len = is_root_path(path) ? 0 : strlen(path);
		while (prefix_len > 0 && path[prefix_len - 1] == '/')
			prefix_len--;
		tree_walk_state st = { &v_path, prefix_len, &v_blobs, &v_commits };
		(void)git_tree_walk(dir, GIT_TREEWALK_PRE, tree_walk_cb, &st);
		git_tree_free(dir);
	}
	v_pair = caml_alloc_small(2, 0);
	Field(v_pair, 0) = v_blobs;
	Field(v_pair, 1) = v_commits;
	CAMLreturn(v_pair);
}

/* Pin the "packages/" git_tree* per root tree OID so opam-repository's ~200KB
 * packages tree stays parsed in memory across all package lookups. Only cache
 * negative results when the root tree itself loaded cleanly without a
 * "packages" subtree, never on transient ODB/lookup errors. */
static git_tree *get_cached_packages_tree(dune_git2_repo *r, const git_oid *root_oid)
{
	for (int i = 0; i < PKGS_TREE_CACHE_SLOTS; i++) {
		if (r->pkgs_cache[i].valid && git_oid_equal(&r->pkgs_cache[i].root_oid, root_oid))
			return r->pkgs_cache[i].pkgs_tree;
	}

	git_tree *root = NULL;
	if (git_tree_lookup(&root, r->repo, root_oid) < 0)
		return NULL;

	git_tree *pkgs_tree = NULL;
	const git_tree_entry *pkgs_ent = git_tree_entry_byname(root, "packages");
	if (pkgs_ent && git_tree_entry_type(pkgs_ent) == GIT_OBJECT_TREE) {
		if (git_tree_lookup(&pkgs_tree, r->repo, git_tree_entry_id(pkgs_ent)) < 0) {
			git_tree_free(root);
			return NULL;
		}
	}
	git_tree_free(root);

	unsigned int slot = r->pkgs_cache_next % PKGS_TREE_CACHE_SLOTS;
	r->pkgs_cache_next++;
	if (r->pkgs_cache[slot].valid && r->pkgs_cache[slot].pkgs_tree)
		git_tree_free(r->pkgs_cache[slot].pkgs_tree);
	r->pkgs_cache[slot].valid = 1;
	r->pkgs_cache[slot].root_oid = *root_oid;
	r->pkgs_cache[slot].pkgs_tree = pkgs_tree;
	return pkgs_tree;
}

CAMLprim value dune_git2_opam_package_versions(value v_repo, value v_tree, value v_pkg_name)
{
	CAMLparam3(v_repo, v_tree, v_pkg_name);
	CAMLlocal3(v_list, v_name, v_oid);
	dune_git2_repo *r = Repo_val(v_repo);
	git_repository *repo = r->repo;
	git_oid root_oid;
	oid_of_val(&root_oid, v_tree);

	git_tree *pkgs_tree = get_cached_packages_tree(r, &root_oid);
	if (!pkgs_tree)
		CAMLreturn(Val_emptylist);

	const git_tree_entry *pkg_ent = git_tree_entry_byname(pkgs_tree, String_val(v_pkg_name));
	if (!pkg_ent || git_tree_entry_type(pkg_ent) != GIT_OBJECT_TREE)
		CAMLreturn(Val_emptylist);

	git_tree *pkg_tree = NULL;
	if (git_tree_lookup(&pkg_tree, repo, git_tree_entry_id(pkg_ent)) < 0)
		CAMLreturn(Val_emptylist);

	v_list = Val_emptylist;
	size_t count = git_tree_entrycount(pkg_tree);
	for (size_t i = count; i > 0; i--) {
		const git_tree_entry *ver_ent = git_tree_entry_byindex(pkg_tree, i - 1);
		if (git_tree_entry_type(ver_ent) != GIT_OBJECT_TREE)
			continue;
		git_tree *ver_tree = NULL;
		if (git_tree_lookup(&ver_tree, repo, git_tree_entry_id(ver_ent)) < 0)
			continue;
		const git_tree_entry *opam_ent = git_tree_entry_byname(ver_tree, "opam");
		if (opam_ent && git_tree_entry_type(opam_ent) == GIT_OBJECT_BLOB) {
			git_oid blob_oid = *git_tree_entry_id(opam_ent);
			git_tree_free(ver_tree);
			v_name = caml_copy_string(git_tree_entry_name(ver_ent));
			v_oid = val_of_oid(&blob_oid);
			v_list = val_cons_pair(v_name, v_oid, v_list);
		} else {
			git_tree_free(ver_tree);
		}
	}
	git_tree_free(pkg_tree);
	CAMLreturn(v_list);
}

/* ---- In-memory Git config blob parsing (.gitmodules) ---- */

typedef struct {
	char *section;
	char *key;
	char *val;
} cfg_entry;

typedef struct {
	cfg_entry *data;
	size_t len;
	size_t cap;
	int oom;
} cfg_vec;

static void cfg_vec_free(cfg_vec *v)
{
	for (size_t i = 0; i < v->len; i++) {
		free(v->data[i].section);
		free(v->data[i].key);
		free(v->data[i].val);
	}
	free(v->data);
}

static int cfg_collect_cb(const char *section, const char *key, const char *val, void *payload)
{
	cfg_vec *v = (cfg_vec *)payload;
	if (v->len == v->cap) {
		if (v->cap > SIZE_MAX / (2 * sizeof(cfg_entry))) {
			v->oom = 1;
			return -1;
		}
		size_t new_cap = v->cap ? v->cap * 2 : 16;
		cfg_entry *p = (cfg_entry *)realloc(v->data, new_cap * sizeof(cfg_entry));
		if (!p) {
			v->oom = 1;
			return -1;
		}
		v->data = p;
		v->cap = new_cap;
	}
	char *s = dune_strdup(section);
	char *k = dune_strdup(key);
	char *vl = dune_strdup(val);
	if (!s || !k || !vl) {
		free(s);
		free(k);
		free(vl);
		v->oom = 1;
		return -1;
	}
	v->data[v->len].section = s;
	v->data[v->len].key = k;
	v->data[v->len].val = vl;
	v->len++;
	return 0;
}

CAMLprim value dune_git2_parse_config_blob(value v_data)
{
	CAMLparam1(v_data);
	CAMLlocal5(v_list, v_cons, v_triple, v_sec, v_key);
	CAMLlocal1(v_val);
	cfg_vec vec = { NULL, 0, 0, 0 };
	int err = dune_git2_config_parse_memory(
		String_val(v_data), caml_string_length(v_data), cfg_collect_cb, &vec);
	if (vec.oom) {
		cfg_vec_free(&vec);
		caml_raise_out_of_memory();
	}
	if (err < 0) {
		cfg_vec_free(&vec);
		CAMLreturn(val_git_error("failed to parse git config blob"));
	}
	v_list = Val_emptylist;
	for (size_t i = vec.len; i > 0; i--) {
		cfg_entry *e = &vec.data[i - 1];
		v_sec = caml_copy_string(e->section);
		v_key = caml_copy_string(e->key);
		v_val = caml_copy_string(e->val);
		v_triple = caml_alloc_small(3, 0);
		Field(v_triple, 0) = v_sec;
		Field(v_triple, 1) = v_key;
		Field(v_triple, 2) = v_val;
		v_cons = caml_alloc_small(2, 0);
		Field(v_cons, 0) = v_triple;
		Field(v_cons, 1) = v_list;
		v_list = v_cons;
	}
	cfg_vec_free(&vec);
	CAMLreturn(val_ok(v_list));
}

/* ---- Direct in-process checkout (runtime lock released) ---- */

/* Growable path buffer to avoid large stack frames in recursive traversals. */
typedef struct {
	char *data;
	size_t len;
	size_t cap;
} path_buf;

static int pbuf_init(path_buf *b, const char *initial)
{
	size_t len = strlen(initial);
	if (len > SIZE_MAX - 256)
		return -1;
	size_t cap = len + 256;
	b->data = (char *)malloc(cap);
	if (!b->data)
		return -1;
	memcpy(b->data, initial, len + 1);
	b->len = len;
	b->cap = cap;
	return 0;
}

static void pbuf_free(path_buf *b)
{
	free(b->data);
	b->data = NULL;
	b->len = 0;
	b->cap = 0;
}

static int pbuf_push(path_buf *b, const char *comp, size_t *saved_len)
{
	size_t clen = strlen(comp);
	int trailing_sep = 0;
	if (b->len > 0) {
		char last = b->data[b->len - 1];
		trailing_sep = (last == '/'
#ifdef _WIN32
		                || last == '\\'
#endif
		               );
	}
	size_t sep = (b->len > 0 && !trailing_sep) ? 1 : 0;
	if (clen > SIZE_MAX - b->len - sep - 1)
		return -1;
	size_t need = b->len + sep + clen + 1;
	if (need > b->cap) {
		size_t new_cap = b->cap;
		while (new_cap < need) {
			if (new_cap > SIZE_MAX / 2) {
				new_cap = need;
				break;
			}
			new_cap *= 2;
		}
		char *p = (char *)realloc(b->data, new_cap);
		if (!p)
			return -1;
		b->data = p;
		b->cap = new_cap;
	}
	*saved_len = b->len;
	if (sep)
		b->data[b->len++] = '/';
	memcpy(b->data + b->len, comp, clen + 1);
	b->len += clen;
	return 0;
}

static void pbuf_pop(path_buf *b, size_t saved_len)
{
	b->len = saved_len;
	b->data[saved_len] = '\0';
}

static void set_errno_error(char *err_buf, size_t err_buf_sz, const char *op,
                            const char *path, int errnum)
{
	char ebuf[128];
	dune_strerror(errnum, ebuf, sizeof(ebuf));
	snprintf(err_buf, err_buf_sz, "%s(%.200s): %.120s", op, path, ebuf);
}

static void set_git_error(char *err_buf, size_t err_buf_sz, const char *op)
{
	const git_error *e = git_error_last();
	snprintf(err_buf, err_buf_sz, "%s: %.200s", op,
	         (e && e->message) ? e->message : "unknown error");
}

static int valid_entry_name(const char *name)
{
	if (!name || name[0] == '\0')
		return 0;
	if (name[0] == '.' && (name[1] == '\0' || (name[1] == '.' && name[2] == '\0')))
		return 0;
	for (const char *p = name; *p; p++) {
		if (*p == '/' || *p == '\\')
			return 0;
#ifdef _WIN32
		if (*p == ':' || (unsigned char)*p < 0x20)
			return 0;
#endif
	}
	return 1;
}

#ifdef _WIN32
static wchar_t *utf8_to_wide_path(const char *utf8)
{
	int wlen = MultiByteToWideChar(CP_UTF8, 0, utf8, -1, NULL, 0);
	if (wlen <= 0)
		return NULL;
	wchar_t *wbuf = (wchar_t *)malloc((size_t)wlen * sizeof(wchar_t));
	if (!wbuf)
		return NULL;
	if (MultiByteToWideChar(CP_UTF8, 0, utf8, -1, wbuf, wlen) <= 0) {
		free(wbuf);
		return NULL;
	}
	for (int i = 0; i < wlen; i++) {
		if (wbuf[i] == L'/')
			wbuf[i] = L'\\';
	}
	return wbuf;
}

static int dune_open_write(const char *path, int perm)
{
	(void)perm;
	wchar_t *wpath = utf8_to_wide_path(path);
	if (!wpath) {
		errno = ENOMEM;
		return -1;
	}
	int fd = _wopen(wpath, _O_WRONLY | _O_CREAT | _O_TRUNC | _O_BINARY, _S_IREAD | _S_IWRITE);
	free(wpath);
	return fd;
}

static int ensure_dir(const char *path, int nofollow)
{
	wchar_t *wpath = utf8_to_wide_path(path);
	if (!wpath) {
		errno = ENOMEM;
		return -1;
	}
	int rc = _wmkdir(wpath);
	if (rc == 0) {
		free(wpath);
		return 0;
	}
	int saved = errno;
	if (saved == EEXIST || (!nofollow && saved == EACCES)) {
		DWORD attrs = GetFileAttributesW(wpath);
		free(wpath);
		if (attrs != INVALID_FILE_ATTRIBUTES &&
		    (attrs & FILE_ATTRIBUTE_DIRECTORY) &&
		    (!nofollow || !(attrs & FILE_ATTRIBUTE_REPARSE_POINT)))
			return 0;
		errno = (saved == EEXIST) ? ENOTDIR : saved;
		return -1;
	}
	free(wpath);
	errno = saved;
	return -1;
}

#define dune_close _close
#else
static int dune_open_write(const char *path, int perm)
{
	int flags = O_WRONLY | O_CREAT | O_TRUNC | O_BINARY;
#ifdef O_NOFOLLOW
	flags |= O_NOFOLLOW;
#endif
	return open(path, flags, perm);
}

static int ensure_dir(const char *path, int nofollow)
{
	if (mkdir(path, 0755) == 0)
		return 0;
	int saved = errno;
	if (saved == EEXIST ||
	    (!nofollow && (saved == EACCES || saved == EROFS || saved == EISDIR))) {
		struct stat st;
		int ok = nofollow ? lstat(path, &st) : stat(path, &st);
		if (ok == 0 && S_ISDIR(st.st_mode))
			return 0;
		errno = (saved == EEXIST) ? ENOTDIR : saved;
	}
	return -1;
}

#define dune_close close
#endif

static int write_all(int fd, const char *buf, size_t len)
{
	while (len > 0) {
#ifdef _WIN32
		unsigned int chunk = (len > 1073741824) ? 1073741824U : (unsigned int)len;
		int n = _write(fd, buf, chunk);
#else
		size_t chunk = (len > 1073741824) ? 1073741824 : len;
		ssize_t n = write(fd, buf, chunk);
#endif
		if (n <= 0) {
			if (n < 0 && errno == EINTR)
				continue;
			if (n == 0)
				errno = EIO;
			return -1;
		}
		buf += n;
		len -= (size_t)n;
	}
	return 0;
}

static int write_file_buf(const char *path, int perm, const char *data, size_t len,
                          char *err_buf, size_t err_buf_sz)
{
	int fd = dune_open_write(path, perm);
	if (fd < 0) {
		set_errno_error(err_buf, err_buf_sz, "open", path, errno);
		return -1;
	}
	int rc = 0;
	if (write_all(fd, data, len) < 0) {
		set_errno_error(err_buf, err_buf_sz, "write", path, errno);
		rc = -1;
	}
	if (dune_close(fd) < 0 && rc == 0) {
		set_errno_error(err_buf, err_buf_sz, "close", path, errno);
		rc = -1;
	}
	return rc;
}

static int read_odb_blob(git_odb_object **out, git_odb *odb, const git_oid *oid,
                         const char *path, char *err_buf, size_t err_buf_sz)
{
	git_odb_object *obj = NULL;
	if (git_odb_read(&obj, odb, oid) < 0 || git_odb_object_type(obj) != GIT_OBJECT_BLOB) {
		if (obj)
			git_odb_object_free(obj);
		snprintf(err_buf, err_buf_sz, "git_odb_read failed for %.200s", path);
		return -1;
	}
	*out = obj;
	return 0;
}

static int mkdir_p(const char *path)
{
	if (!path || path[0] == '\0') {
		errno = EINVAL;
		return -1;
	}
	char *tmp = dune_strdup(path);
	if (!tmp) {
		errno = ENOMEM;
		return -1;
	}
	size_t len = strlen(tmp);
	while (len > 1 && (tmp[len - 1] == '/' || tmp[len - 1] == '\\'))
		tmp[--len] = '\0';

	char *p = tmp + 1;
#ifdef _WIN32
	/* Skip drive prefix (C:\) or UNC / extended prefix (\\server\share\ or \\?\C:\). */
	if ((tmp[0] == '\\' || tmp[0] == '/') && (tmp[1] == '\\' || tmp[1] == '/')) {
		p = tmp + 2;
		int skips = 2;
		while (*p && skips > 0) {
			if (*p == '\\' || *p == '/')
				skips--;
			p++;
		}
	} else if (len >= 2 && tmp[1] == ':') {
		p = tmp + 2;
		if (*p == '\\' || *p == '/')
			p++;
	}
#endif
	for (; *p; p++) {
		if (*p == '/' || *p == '\\') {
			char saved = *p;
			*p = '\0';
			if (ensure_dir(tmp, 0) < 0) {
				free(tmp);
				return -1;
			}
			*p = saved;
		}
	}
	int rc = ensure_dir(tmp, 0);
	free(tmp);
	return rc;
}

static int checkout_tree_rec(git_repository *repo, git_odb *odb,
                             const git_oid *tree_oid, path_buf *pbuf,
                             int depth, char *err_buf, size_t err_buf_sz)
{
	if (depth > MAX_TREE_DEPTH) {
		snprintf(err_buf, err_buf_sz, "tree depth exceeds limit at %.200s", pbuf->data);
		return -1;
	}
	if (ensure_dir(pbuf->data, depth > 0) < 0) {
		set_errno_error(err_buf, err_buf_sz, "mkdir", pbuf->data, errno);
		return -1;
	}
	git_tree *tree = NULL;
	if (git_tree_lookup(&tree, repo, tree_oid) < 0) {
		set_git_error(err_buf, err_buf_sz, "git_tree_lookup");
		return -1;
	}

	size_t count = git_tree_entrycount(tree);
	int rc = 0;
	for (size_t i = 0; i < count && rc == 0; i++) {
		const git_tree_entry *e = git_tree_entry_byindex(tree, i);
		const char *nm = git_tree_entry_name(e);
		if (!valid_entry_name(nm)) {
			snprintf(err_buf, err_buf_sz, "invalid git tree entry name: %.200s", nm ? nm : "");
			rc = -1;
			break;
		}
		size_t saved = 0;
		if (pbuf_push(pbuf, nm, &saved) < 0) {
			snprintf(err_buf, err_buf_sz, "out of memory");
			rc = -1;
			break;
		}

		git_filemode_t mode = git_tree_entry_filemode(e);
		const git_oid *oid = git_tree_entry_id(e);
		if (mode == GIT_FILEMODE_TREE) {
			rc = checkout_tree_rec(repo, odb, oid, pbuf, depth + 1, err_buf, err_buf_sz);
		} else if (mode == GIT_FILEMODE_COMMIT) {
			if (ensure_dir(pbuf->data, 1) < 0) {
				set_errno_error(err_buf, err_buf_sz, "mkdir", pbuf->data, errno);
				rc = -1;
			}
		} else if (mode == GIT_FILEMODE_LINK) {
			git_odb_object *obj = NULL;
			if (read_odb_blob(&obj, odb, oid, pbuf->data, err_buf, err_buf_sz) < 0) {
				rc = -1;
			} else {
				const char *data = (const char *)git_odb_object_data(obj);
				size_t sz = git_odb_object_size(obj);
#ifndef _WIN32
				if (sz > 0 && memchr(data, '\0', sz) != NULL) {
					snprintf(err_buf, err_buf_sz, "symlink target contains NUL byte: %.200s", pbuf->data);
					rc = -1;
				} else {
					char *target = (char *)malloc(sz + 1);
					if (!target) {
						snprintf(err_buf, err_buf_sz, "out of memory");
						rc = -1;
					} else {
						if (sz > 0)
							memcpy(target, data, sz);
						target[sz] = '\0';
						(void)unlink(pbuf->data);
						if (symlink(target, pbuf->data) < 0) {
							set_errno_error(err_buf, err_buf_sz, "symlink", pbuf->data, errno);
							rc = -1;
						}
						free(target);
					}
				}
#else
				rc = write_file_buf(pbuf->data, 0644, data, sz, err_buf, err_buf_sz);
#endif
				git_odb_object_free(obj);
			}
		} else if (mode == GIT_FILEMODE_BLOB || mode == GIT_FILEMODE_BLOB_EXECUTABLE) {
			git_odb_object *obj = NULL;
			if (read_odb_blob(&obj, odb, oid, pbuf->data, err_buf, err_buf_sz) < 0) {
				rc = -1;
			} else {
				int perm = (mode == GIT_FILEMODE_BLOB_EXECUTABLE) ? 0755 : 0644;
				rc = write_file_buf(pbuf->data, perm,
				                    (const char *)git_odb_object_data(obj),
				                    git_odb_object_size(obj),
				                    err_buf, err_buf_sz);
				git_odb_object_free(obj);
			}
		}
		pbuf_pop(pbuf, saved);
	}
	git_tree_free(tree);
	return rc;
}

typedef struct {
	char *dest;
	git_oid tree;
} checkout_item;

CAMLprim value dune_git2_checkout_trees(value v_repo_path, value v_items)
{
	CAMLparam2(v_repo_path, v_items);
	mlsize_t n = Wosize_val(v_items);
	/* Validate all OIDs before allocating C heap memory so exceptions cannot leak. */
	for (mlsize_t i = 0; i < n; i++) {
		git_oid tmp_oid;
		oid_of_val(&tmp_oid, Field(Field(v_items, i), 1));
	}
	char *repo_path = dune_strdup(String_val(v_repo_path));
	checkout_item *items = (checkout_item *)calloc(n ? n : 1, sizeof(checkout_item));
	if (!repo_path || !items) {
		free(repo_path);
		free(items);
		caml_raise_out_of_memory();
	}
	for (mlsize_t i = 0; i < n; i++) {
		value pair = Field(v_items, i);
		items[i].dest = dune_strdup(String_val(Field(pair, 0)));
		if (!items[i].dest) {
			for (mlsize_t j = 0; j < i; j++)
				free(items[j].dest);
			free(items);
			free(repo_path);
			caml_raise_out_of_memory();
		}
		oid_of_val(&items[i].tree, Field(pair, 1));
	}

	char err_buf[512];
	err_buf[0] = '\0';
	int rc = 0;

	caml_release_runtime_system();
	git_repository *repo = NULL;
	git_odb *odb = NULL;
	if (git_repository_open_ext(&repo, repo_path, BARE_OPEN_FLAGS, NULL) < 0) {
		set_git_error(err_buf, sizeof(err_buf), "git_repository_open_ext");
		rc = -1;
	} else if (git_repository_odb(&odb, repo) < 0) {
		set_git_error(err_buf, sizeof(err_buf), "git_repository_odb");
		rc = -1;
	} else {
		for (mlsize_t i = 0; i < n && rc == 0; i++) {
			if (mkdir_p(items[i].dest) < 0) {
				set_errno_error(err_buf, sizeof(err_buf), "mkdir_p", items[i].dest, errno);
				rc = -1;
				break;
			}
			path_buf pbuf;
			if (pbuf_init(&pbuf, items[i].dest) < 0) {
				snprintf(err_buf, sizeof(err_buf), "out of memory");
				rc = -1;
				break;
			}
			rc = checkout_tree_rec(repo, odb, &items[i].tree, &pbuf, 0, err_buf, sizeof(err_buf));
			pbuf_free(&pbuf);
		}
	}
	if (odb)
		git_odb_free(odb);
	if (repo)
		git_repository_free(repo);
	caml_acquire_runtime_system();

	for (mlsize_t i = 0; i < n; i++)
		free(items[i].dest);
	free(items);
	free(repo_path);

	if (rc < 0)
		CAMLreturn(val_error(caml_copy_string(err_buf)));
	CAMLreturn(val_ok(Val_unit));
}
