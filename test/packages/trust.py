"""Company-only distribution trial. Real TUF, no server or package downloads."""

from dataclasses import asdict, dataclass, field
from datetime import UTC, datetime, timedelta
import json
from pathlib import Path
import shutil
import subprocess
import sys
from tempfile import NamedTemporaryFile, TemporaryDirectory
import unittest

from freezegun import freeze_time
from securesystemslib.signer import CryptoSigner
from tuf.api import exceptions
from tuf.api.metadata import (
    DelegatedRole, Delegations, Metadata, MetaFile, Root, Snapshot, TargetFile,
    Targets, Timestamp,
)
from tuf.ngclient import Updater, UpdaterConfig
from tuf.ngclient.fetcher import FetcherInterface


BASE = "https://company.invalid/"
ROLES = ("root", "timestamp", "snapshot", "targets")
SCOPES = ("community", "garden", "idle")  # Jobs never uses idle.
DAY = timedelta(days=1)
OLD = "company:garden/stack@1.2.0"
PATCH = {
    "package": "company:garden/stack",
    "version": "1.2.1",
    "requires": [],
    "blake2b-256": "b19cd3fd257ee8b368e4860b303ec282f7883ad9b6671d824a6e82b6f14f9b2f",
}


def now():
    return datetime.now(UTC)


def pin(row):
    return f"{row['package']}@{row['version']}"


def pins(lock):
    return {pin(r) for r in json.loads(lock)["releases"]}


class Refused(Exception):
    """Local policy or selector rejection, distinct from TUF verification errors."""

    def __init__(self, message, subject=""):
        super().__init__(message)
        self.subject = subject


def invoke(*args, data=None, cwd=None):
    result = subprocess.run(
        [DRIVER, "company", *args], input=data, cwd=cwd, capture_output=True,
    )
    if result.returncode == 1:
        raise Refused(result.stderr.decode().strip(), result.stdout.decode())
    result.check_returncode()
    return result


def signed(role, signer):
    metadata = Metadata(role)
    metadata.sign(signer)
    return metadata.to_bytes()


class Mirror(FetcherInterface):
    """Only bytes and request history. No keys, verifier, sockets or fallback."""

    def __init__(self, files):
        self.files = files
        self.requests = []

    def _fetch(self, url):
        assert url.startswith(BASE), url
        path = url.removeprefix(BASE)
        self.requests.append(path)
        if path not in self.files:
            raise exceptions.DownloadHTTPError(path, 404)
        return iter([self.files[path]])


class Company:
    """Test issuer. Each publisher controls just one target, not company notices."""

    def __init__(self):
        self.keys = {r: CryptoSigner.generate_ed25519() for r in ROLES + SCOPES}
        root = Root(expires=now() + 365 * DAY)
        for role in ROLES:
            root.add_key(self.keys[role].public_key, role)
        self.bootstrap = signed(root, self.keys["root"])
        rows = json.loads(invoke("fixtures").stdout)
        self.records = {
            s: [r for r in rows if r["package"].startswith(f"company:{s}/")]
            for s in SCOPES
        }
        self.notices = {}
        self.withdrawn = set()

    def publish(
        self, version, *, garden_signer=None, publisher_lifetime=7 * DAY,
        short_scope="garden", direct_garden=False,
    ):
        files = {}

        def target(name, value):
            data = json.dumps(value).encode()
            info = TargetFile.from_data(name, data, ["sha256"])
            files[f"targets/{info.hashes['sha256']}.{name}"] = data
            return info

        def metadata(name, role, signer):
            data = signed(role, signer)
            files[f"metadata/{version}.{name}.json"] = data
            return MetaFile.from_data(version, data, ["sha256"])

        keys, roles, meta = {}, {}, {}
        for scope in SCOPES:
            name = f"{scope}.json"
            key = self.keys[scope].public_key
            keys[key.keyid] = key
            roles[scope] = DelegatedRole(
                scope, [key.keyid], threshold=1, terminating=True, paths=[name]
            )
            lifetime = publisher_lifetime if scope == short_scope else 7 * DAY
            publisher = Targets(
                version, expires=now() + lifetime,
                targets={name: target(name, self.records[scope])},
            )
            signer = garden_signer if scope == "garden" else None
            meta[name] = metadata(scope, publisher, signer or self.keys[scope])

        # The issuer carries permanent withdrawals forward, including to a
        # machine that has never seen an earlier version of the notice file.
        self.withdrawn.update(k for k, v in self.notices.items() if v == "withdrawn")
        notices = {**self.notices, **dict.fromkeys(self.withdrawn, "withdrawn")}
        company = {"notices.json": target("notices.json", notices)}
        if direct_garden:
            company["garden.json"] = target("garden.json", self.records["garden"] + [PATCH])
        targets = Targets(
            version, expires=now() + 30 * DAY, delegations=Delegations(keys, roles),
            targets=company,
        )
        meta["targets.json"] = metadata("targets", targets, self.keys["targets"])
        snapshot = Snapshot(version, expires=now() + 7 * DAY, meta=meta)
        info = metadata("snapshot", snapshot, self.keys["snapshot"])
        timestamp = Timestamp(version, expires=now() + DAY, snapshot_meta=info)
        files["metadata/timestamp.json"] = signed(timestamp, self.keys["timestamp"])
        return Mirror(files)


def unique_fields(items):
    fields = dict(items)
    if len(fields) != len(items):
        raise Refused("duplicate field in signed target")
    return fields


class Catalogue:
    """One TUF refresh. The trial requires direct delegation to each publisher."""

    def __init__(self, home, bootstrap, mirror):
        self.home = home
        self.updater = Updater(
            str(home / "metadata"), BASE + "metadata/", str(home / "targets"),
            BASE + "targets/", fetcher=mirror, bootstrap=bootstrap,
            config=UpdaterConfig(max_delegations=1),
        )
        self.updater.refresh()
        self.company = self.metadata("targets").signed
        self.expires = min(self.metadata(r).signed.expires for r in ROLES).timestamp()

    def metadata(self, role):
        # Read a role only after the updater verified it for this snapshot.
        return Metadata.from_file(str(self.home / "metadata" / f"{role}.json"))

    def target(self, name):
        info = self.updater.get_targetinfo(name)
        if info is None:
            raise Refused(f"no authorised target for {name}")
        data = Path(self.updater.download_target(info)).read_bytes()
        info.verify_length_and_hashes(data)
        return data

    def notices(self):
        if "notices.json" not in self.company.targets:
            raise Refused("expected company notices")
        body = self.target("notices.json")
        try:
            notices = json.loads(body, object_pairs_hook=unique_fields)
            if not isinstance(notices, dict):
                raise Refused("expected company notices")
            for key, status in notices.items():
                if status not in ("advisory", "delisted", "withdrawn"):
                    raise Refused("unknown company notice")
                issuer = invoke("check-pin", data=key.encode(), cwd=self.home)
                if issuer.stdout.decode() not in SCOPES:
                    raise Refused("expected a company release from a known publisher")
        except (ValueError, RecursionError) as e:
            raise Refused("invalid company notices") from e
        return notices

    def issuer(self, scope):
        name = f"{scope}.json"
        delegated = self.company.delegations
        if (name in self.company.targets or not delegated or not delegated.roles
                or list(delegated.get_roles_for_target(name)) != [(scope, True)]):
            raise Refused(f"expected delegation to {scope} for {name}")
        role = delegated.roles[scope]
        if role.threshold != 1 or len(role.keyids) != 1:
            raise Refused(f"expected one {scope} publisher key")
        key = delegated.keys.get(role.keyids[0])
        if key is None:
            raise Refused(f"missing {scope} publisher key")
        return key.to_dict()

    def releases(self, scope):
        name = f"{scope}.json"
        body = self.target(name)
        # With one permitted hop and one matching role, the updater must
        # have verified this publisher, not a subdelegation or a stale file.
        publisher = self.metadata(scope).signed
        checked = invoke("check-scope", scope, data=body, cwd=self.home)
        deadline = min(self.expires, publisher.expires.timestamp())
        return json.loads(checked.stdout), deadline


@dataclass
class State:
    """Installed decisions for replay. Fresh selection never uses these as an index."""

    bootstrap: str
    checked_at: float = 0
    expires: float | None = None
    notices: dict[str, str] = field(default_factory=dict)
    issuers: dict[str, dict] = field(default_factory=dict)
    seen: dict[str, dict] = field(default_factory=dict)
    approved: dict[str, float] = field(default_factory=dict)
    quarantined: dict[str, dict] = field(default_factory=dict)
    reviewed: str | None = None
    until: float = 0

    def forget_approvals(self, scope):
        prefix = f"company:{scope}/"
        self.approved = {k: v for k, v in self.approved.items() if not k.startswith(prefix)}

    def apply_notices(self, notices):
        for k, status in self.notices.items():
            if status == "withdrawn" and notices.get(k) != status:
                raise Refused(f"missing prior withdrawal: {k}")
        self.notices = notices
        for k, status in notices.items():
            if status == "withdrawn":
                self.approved.pop(k, None)
                self.quarantined.pop(k, None)

    def observe(self, rows, deadline):
        listed = []
        for row in rows:
            k = pin(row)
            if self.notices.get(k) == "withdrawn":
                continue
            if self.seen.setdefault(k, row) != row:
                self.approved.pop(k, None)
                self.quarantined[k] = row
                continue
            self.quarantined.pop(k, None)
            self.approved[k] = deadline
            if self.notices.get(k) != "delisted":
                listed.append(row)
        return listed

    def approvals(self, lock=None, *, use_grant=False):
        """A grant can relax expiry, never authorise a new release."""
        at = now().timestamp()
        if self.expires is None:
            raise Refused("refresh required")
        if use_grant and self.reviewed is not None:
            if lock == self.reviewed.encode() and at < self.until:
                return [self.seen[k] for k in pins(self.reviewed) if k in self.approved]
            if at >= self.expires:
                raise Refused("no current approval for these exact lock bytes")
        if at >= self.expires:
            raise Refused("catalogue expired")
        return [self.seen[k] for k, deadline in self.approved.items() if at < deadline]

    def advisories(self, lock):
        return {k for k in pins(lock) if self.notices.get(k) == "advisory"}

    def explain(self, refusal):
        # The selector gives us a rejected pin, or the packages on the paths
        # to a conflict. An excluded caller can also explain a failed choice.
        subject = refusal.subject
        if subject in self.approved and self.approved[subject] <= now().timestamp():
            return Refused(f"catalogue expired for {subject}")
        missing = {k: v for k, v in self.notices.items() if v != "advisory"}
        missing.update(dict.fromkeys(self.quarantined, "conflicting"))
        if missing.get(subject) in ("withdrawn", "conflicting"):
            return Refused(f"{missing[subject]} release: {subject}")
        packages = set(subject.splitlines())
        notes = [
            f"{v} release: {k}" for k, v in missing.items()
            if k.partition("@")[0] in packages
        ]
        if notes:
            return Refused("\n".join([str(refusal), *notes]))
        return refusal


@dataclass
class Choice:
    lock: bytes
    advisories: set[str]
    quarantined: set[str]
    unavailable: set[str]


class Installation:
    """One trusted clock and private state outside the mutable project and cache."""

    def __init__(self, home, bootstrap, work):
        self.home = home
        self.bootstrap = bootstrap
        self.work = work
        self.path = home / "state.json"
        if not home.exists():
            home.mkdir(mode=0o700)
            self.save(State(bootstrap.decode()))

    def save(self, state):
        if state.reviewed and not pins(state.reviewed) <= state.approved.keys():
            state.reviewed = None
        pending = self.home / "pending"
        pending.write_text(json.dumps(asdict(state)))
        pending.replace(self.path)

    def load(self):
        state = State(**json.loads(self.path.read_bytes()))
        if state.bootstrap.encode() != self.bootstrap:
            raise Refused("different trust root for this installation")
        at = now().timestamp()
        if at < state.checked_at:
            raise Refused("clock moved backwards")
        if at > state.checked_at:
            state.checked_at = at
            self.save(state)
        return state

    def refresh(self, mirror):
        state = self.load()
        # A failed connection isn't a new decision. TUF keeps its own rollback
        # history; no failure here authorises selection from a cached index.
        catalogue = Catalogue(self.home, self.bootstrap, mirror)
        unavailable = {}
        for scope in SCOPES:
            try:
                issuer = catalogue.issuer(scope)
            except Refused as e:
                unavailable[scope] = e
                state.forget_approvals(scope)
                continue
            if state.issuers.get(scope) != issuer:
                state.forget_approvals(scope)
                state.issuers[scope] = issuer
        self.save(state)

        try:
            state.apply_notices(catalogue.notices())
        except (Refused, exceptions.RepositoryError, exceptions.DownloadLengthMismatchError):
            state.expires = state.reviewed = None
            self.save(state)
            raise
        state.expires = catalogue.expires
        self.save(state)  # withdrawals apply even if the next download fails

        listed = []
        for scope in SCOPES:
            if scope in unavailable:
                continue
            try:
                rows, deadline = catalogue.releases(scope)
            except (Refused, exceptions.ExpiredMetadataError) as e:
                # A malformed or expired list grants nothing. Expiry alone
                # mustn't revoke an explicit exception to that very deadline.
                unavailable[scope] = e
            except (exceptions.RepositoryError, exceptions.DownloadLengthMismatchError) as e:
                state.forget_approvals(scope)
                unavailable[scope] = e
            except exceptions.DownloadError as e:
                unavailable[scope] = e
            else:
                listed.extend(state.observe(rows, deadline))
            self.save(state)
        return state, listed, unavailable

    def driver(self, state, action, approvals, lock=None, *, unavailable=None):
        if lock is not None:
            # Yojson accepts extensions (comments, unquoted keys) that the
            # advisory reader cannot parse. Require JSON before any cache I/O.
            try:
                json.loads(lock.decode())
            except (ValueError, RecursionError) as e:
                raise Refused("invalid experimental package lock") from e
        extra = [] if unavailable is None else [",".join(unavailable)]
        with NamedTemporaryFile("w", dir=self.home) as records:
            json.dump(approvals, records)
            records.flush()
            try:
                result = invoke(
                    action, "--test-records", records.name, *extra, data=lock, cwd=self.work,
                )
            except Refused as e:
                if unavailable and e.subject in unavailable:
                    raise unavailable[e.subject] from e
                if e.subject:
                    assert not any(s.startswith("cache ") for s in str(e).splitlines())
                    raise state.explain(e)
                raise
        if action == "replay":
            assert result.stdout == b"Checked company:shop/jobs: Main\n"
            assert b"catalogue" not in result.stderr
        return result.stdout

    def confirm(self, lock):
        # TUF's reference time is the start of the refresh. Don't issue a new
        # lock or exception if a required approval expired in the meantime.
        state = self.load()
        at = state.checked_at
        if state.expires is None or at >= state.expires or any(
            at >= state.approved.get(k, 0) for k in pins(lock)
        ):
            raise Refused("catalogue expired")
        return state

    def select(self, mirror):
        state, listed, unavailable = self.refresh(mirror)
        lock = self.driver(state, "select", listed, unavailable=unavailable)
        state = self.confirm(lock)
        return Choice(lock, state.advisories(lock), set(state.quarantined), set(unavailable))

    def approve_offline(self, lock):
        # Simulate an independent reviewer. An exception can't renew itself.
        state = self.load()
        self.driver(state, "replay", state.approvals(), lock)
        state = self.confirm(lock)
        state.reviewed = lock.decode()
        state.until = (now() + 3 * DAY).timestamp()
        self.save(state)

    def replay(self, lock, *, use_grant=False):
        state = self.load()
        approvals = state.approvals(lock, use_grant=use_grant)
        self.driver(state, "replay", approvals, lock)
        return state.advisories(lock)


class Trust(unittest.TestCase):
    def setUp(self):
        self.clock = self.enterContext(freeze_time("2030-01-01"))
        self.base = Path(self.enterContext(TemporaryDirectory())).resolve()
        self.work = self.base / "work"
        for package in ("jobs", "parser", "queue", "queue-batch", "stack"):
            sources = Path(package, "src").rglob("*.nite")
            for path in [Path(package, "midnite.toml"), *sources]:
                (self.work / path).parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(path, self.work / path)
        self.stack = self.work / "stack/src/Stack.nite"
        shutil.copytree(self.work / "stack", self.work / "stack-update")
        self.patch = self.work / "stack-update/src/Stack.nite"
        self.patch.write_bytes(self.stack.read_bytes().replace(b"items", b"values"))
        self.company = Company()
        self.client = self.install("developer")

    def install(self, name):
        return Installation(self.base / name, self.company.bootstrap, self.work)

    def test_only_the_installed_root_can_authorise_the_catalogue(self):
        other = Company()
        (self.work / "jobs/root.json").write_bytes(other.bootstrap)
        with self.assertRaises(exceptions.UnsignedMetadataError):
            self.client.select(other.publish(1))
        mirror = self.company.publish(1)
        lock = self.client.select(mirror).lock
        self.assertIn(OLD, pins(lock))
        calls = mirror.requests.copy()
        self.assertEqual(self.client.replay(lock), set())
        self.assertEqual(mirror.requests, calls)
        with self.assertRaisesRegex(Refused, "refresh required"):
            self.install("new").replay(lock, use_grant=True)
        with self.assertRaisesRegex(Refused, "different trust root"):
            wrong = Installation(self.base / "developer", other.bootstrap, self.work)
            wrong.replay(lock)

    def test_a_lock_is_not_evidence_of_which_root_approved_it(self):
        lock = self.client.select(self.company.publish(1)).lock
        other = Company()
        separate = Installation(self.base / "other", other.bootstrap, self.work)
        garden = other.records["garden"]
        garden.remove(next(r for r in garden if pin(r) == OLD))
        separate.refresh(other.publish(1))
        with self.assertRaisesRegex(Refused, "unapproved release"):
            separate.replay(lock)
        other.records["garden"] = self.company.records["garden"]
        separate.refresh(other.publish(2))
        separate.replay(lock)  # its own root independently authorised identical records

    def test_root_rotation_follows_the_chain_not_a_replaced_bootstrap(self):
        lock = self.client.select(self.company.publish(1)).lock
        retired = self.company.keys["root"]
        successor = CryptoSigner.generate_ed25519()
        self.company.keys["root"] = successor
        self.company.keys["timestamp"] = CryptoSigner.generate_ed25519()
        root = Root(version=2, expires=now() + 365 * DAY)
        for role in ROLES:
            root.add_key(self.company.keys[role].public_key, role)
        update = Metadata(root)
        update.sign(retired)
        update.sign(successor, append=True)
        mirror = self.company.publish(2)
        mirror.files["metadata/2.root.json"] = update.to_bytes()
        self.assertEqual(self.client.select(mirror).lock, lock)
        restarted = self.install("developer")
        self.assertEqual(restarted.select(self.company.publish(3)).lock, lock)
        changed = Installation(self.client.home, update.to_bytes(), self.work)
        with self.assertRaisesRegex(Refused, "different trust root"):
            changed.replay(lock)

    def test_a_company_target_is_not_a_publisher_signature(self):
        lock = self.client.select(self.company.publish(1)).lock
        mirror = self.company.publish(2, direct_garden=True)
        for client in (self.install("developer"), self.install("new")):
            with self.assertRaisesRegex(Refused, "expected delegation to garden"):
                client.select(mirror)
            with self.assertRaisesRegex(Refused, "unapproved release"):
                client.replay(lock)
        self.assertNotIn("metadata/2.garden.json", mirror.requests)
        self.assertEqual(self.client.select(self.company.publish(3)).lock, lock)

    def test_a_delegation_is_not_permission_to_name_another_publisher(self):
        names = ["public:garden/stack", "company:community/parser"]
        for version, name in enumerate(names, 1):
            with self.subTest(name=name):
                self.company.records["garden"].append(dict(PATCH, package=name))
                with self.assertRaisesRegex(Refused, "garden cannot publish"):
                    self.client.select(self.company.publish(version))
                self.company.records["garden"].pop()

    def test_malformed_records_do_not_claim_a_version(self):
        garden = self.company.records["garden"]
        garden.append(dict(PATCH, unknown="field"))
        with self.assertRaisesRegex(Refused, "invalid experimental release records"):
            self.client.select(self.company.publish(1))
        garden[-1] = PATCH
        lock = self.install("developer").select(self.company.publish(2)).lock
        self.assertIn(pin(PATCH), pins(lock))

    def test_a_signed_dependency_cannot_grant_access_to_another_authority(self):
        for row in self.company.records["community"]:
            row["requires"][0][0] = "public:garden/stack"
        with self.assertRaises(Refused) as error:
            self.client.select(self.company.publish(1))
        self.assertEqual(
            str(error.exception),
            "catalogue company:community/parser\n"
            "company:community/parser cannot use public:garden/stack "
            "under the current policy",
        )

    def test_connection_failure_neither_erases_nor_renews_prior_decisions(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.client.approve_offline(lock)
        self.clock.tick(DAY / 2)
        with self.assertRaises(exceptions.DownloadError):
            self.client.select(Mirror({}))
        self.install("developer").replay(lock)
        self.clock.tick(DAY / 2)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)
        self.install("developer").replay(lock, use_grant=True)
        self.clock.tick(2 * DAY)
        with self.assertRaisesRegex(Refused, "no current approval"):
            self.client.replay(lock, use_grant=True)

    def test_unrelated_publisher_failure_and_expiry_are_scoped(self):
        first = self.company.publish(1, publisher_lifetime=DAY / 24, short_scope="idle")
        lock = self.client.select(first).lock
        self.clock.tick(DAY / 24)
        self.install("developer").replay(lock)
        self.assertEqual(self.client.select(first).unavailable, {"idle"})
        self.company.records["idle"] = [{"package": "company:idle/broken"}]
        fresh = self.client.select(self.company.publish(2))
        self.assertEqual(fresh.unavailable, {"idle"})
        self.assertEqual(fresh.lock, lock)
        self.install("developer").replay(lock)
        self.company.records["idle"] = []
        broken = self.company.publish(3)
        del broken.files["metadata/3.idle.json"]
        self.assertEqual(self.client.select(broken).lock, lock)
        self.assertEqual(self.client.select(self.company.publish(4)).unavailable, set())

    def test_malformed_catalogue_cannot_renew_or_cancel_prior_approvals(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.clock.tick(DAY / 2)
        self.company.records["garden"].append(dict(PATCH, unknown="field"))
        with self.assertRaisesRegex(Refused, "invalid experimental release records"):
            self.client.select(self.company.publish(2))
        self.install("developer").replay(lock)
        self.clock.tick(DAY / 2)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)

    def test_expiry_is_not_permission_to_select_or_extend_an_exception(self):
        mirror = self.company.publish(1)
        lock = self.client.select(mirror).lock
        self.client.approve_offline(lock)
        calls = mirror.requests.copy()
        self.client = self.install("developer")
        self.clock.tick(DAY)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.approve_offline(lock)
        self.client.replay(lock, use_grant=True)
        with self.assertRaisesRegex(Refused, "exact lock bytes"):
            self.client.replay(lock + b" ", use_grant=True)
        shutil.copyfile(self.patch, self.stack)
        with self.assertRaisesRegex(Refused, "wrong contents for " + OLD):
            self.client.replay(lock, use_grant=True)
        self.clock.tick(2 * DAY)
        with self.assertRaisesRegex(Refused, "no current approval"):
            self.client.replay(lock, use_grant=True)
        self.assertEqual(mirror.requests, calls)
        with self.assertRaises(exceptions.ExpiredMetadataError):
            self.client.select(mirror)
        self.assertEqual(self.client.select(self.company.publish(2)).lock, lock)

    def test_an_observed_expiry_cannot_be_undone_by_moving_the_clock_back(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.clock.tick(DAY)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)
        self.clock.tick(-DAY)
        with self.assertRaisesRegex(Refused, "clock moved backwards"):
            self.install("developer").replay(lock)

    def test_expiry_during_refresh_cannot_issue_an_already_stale_lock(self):
        mirror = self.company.publish(1, publisher_lifetime=timedelta(seconds=30))
        fetch = mirror._fetch

        def slow(url):
            if "/targets/" in url and url.endswith(".idle.json"):
                self.clock.tick(timedelta(seconds=30))
            return fetch(url)

        mirror._fetch = slow
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.select(mirror)

    def test_publisher_approval_can_expire_before_the_timestamp(self):
        mirror = self.company.publish(1, publisher_lifetime=timedelta(hours=1))
        lock = self.client.select(mirror).lock
        self.client.approve_offline(lock)
        self.clock.tick(timedelta(hours=1))
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)
        with self.assertRaises(exceptions.ExpiredMetadataError):
            self.client.select(mirror)
        self.install("developer").replay(lock, use_grant=True)

    def test_key_rotation_preserves_pins_but_the_retired_key_cannot_sign(self):
        lock = self.client.select(self.company.publish(1)).lock
        retired = self.company.keys["garden"]
        self.company.keys["garden"] = CryptoSigner.generate_ed25519()
        self.assertEqual(self.client.select(self.company.publish(2)).lock, lock)
        self.client.approve_offline(lock)
        with self.assertRaises(exceptions.UnsignedMetadataError):
            self.client.select(self.company.publish(3, garden_signer=retired))
        with self.assertRaisesRegex(Refused, "unapproved release"):
            self.client.replay(lock, use_grant=True)

    def test_missing_publisher_after_rotation_cannot_use_the_previous_key(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.client.approve_offline(lock)
        self.company.keys["garden"] = CryptoSigner.generate_ed25519()
        mirror = self.company.publish(2)
        del mirror.files["metadata/2.garden.json"]
        with self.assertRaises(exceptions.DownloadError):
            self.client.select(mirror)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            self.install("developer").replay(lock, use_grant=True)

    def test_a_new_publisher_key_must_reapprove_the_old_record(self):
        lock = self.client.select(self.company.publish(1)).lock
        garden = self.company.records["garden"]
        original = next(r for r in garden if pin(r) == OLD)
        garden.remove(original)
        garden.append(PATCH)
        self.company.keys["garden"] = CryptoSigner.generate_ed25519()
        self.client.select(self.company.publish(2))
        with self.assertRaisesRegex(Refused, "unapproved release"):
            self.client.replay(lock)
        garden.append(original)
        self.client.refresh(self.company.publish(3))
        self.client.replay(lock)

    def test_omission_does_not_revoke_or_extend_an_earlier_approval(self):
        lock = self.client.select(self.company.publish(1)).lock
        garden = self.company.records["garden"]
        garden.remove(next(r for r in garden if pin(r) == OLD))
        garden.append(PATCH)
        self.clock.tick(DAY / 2)
        current = self.company.publish(2)
        self.assertIn(pin(PATCH), pins(self.client.select(current).lock))
        self.install("developer").replay(lock)
        fresh = self.install("new")
        fresh.refresh(current)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            fresh.replay(lock)
        self.clock.tick(DAY / 2)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)

    def test_delisted_but_still_authenticated_releases_are_replay_only(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.company.notices[OLD] = "delisted"
        mirror = self.company.publish(2)
        for client in (self.client, self.install("new")):
            with self.assertRaisesRegex(Refused, "delisted release: " + OLD):
                client.select(mirror)
            client.replay(lock)
        self.company.records["garden"].append(PATCH)
        self.assertIn(pin(PATCH), pins(self.client.select(self.company.publish(3)).lock))
        self.client.replay(lock)

    def test_the_review_and_advisory_readers_require_json_too(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.stack.unlink()  # the invalid lock should fail first
        for text in [b"/* comment */" + lock, lock.replace(b'"root":', b'root:')]:
            for operation in (self.client.replay, self.client.approve_offline):
                with self.assertRaisesRegex(Refused, "invalid experimental package lock"):
                    operation(text)

    def test_a_malformed_company_notice_is_not_an_empty_notice_list(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.client.approve_offline(lock)
        for version, key in enumerate([
            "garden/stack@1.2.0", "company:garden/stack@1.2",
            "company:garden/stack @1.2.0", "Company:garden/stack@1.2.0",
            "company:garden/stack@1.02.0", "public:garden/stack@1.2.0",
            "company:garedn/stack@1.2.0",
        ], 2):
            with self.subTest(key=key):
                self.company.notices = {key: "withdrawn"}
                with self.assertRaisesRegex(Refused, "expected a company release"):
                    self.client.select(self.company.publish(version))
                with self.assertRaisesRegex(Refused, "refresh required"):
                    self.install("developer").replay(lock, use_grant=True)
                self.company.withdrawn.clear()  # correct the malformed issuer fixture
        self.company.notices = {OLD: "withdrawn"}
        self.client.refresh(self.company.publish(version + 1))
        with self.assertRaisesRegex(Refused, "withdrawn release"):
            self.client.replay(lock)

    def test_advisories_are_reported_on_selection_without_changing_the_lock(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.company.notices[OLD] = "advisory"
        choice = self.client.select(self.company.publish(2))
        self.assertEqual(choice.lock, lock)
        self.assertEqual(choice.advisories, {OLD})
        self.company.records["garden"].append(PATCH)
        self.company.notices = {pin(PATCH): "advisory"}
        choice = self.client.select(self.company.publish(3))
        self.assertEqual(choice.advisories, {pin(PATCH)})
        self.assertEqual(self.client.replay(choice.lock), choice.advisories)

    def test_advisory_then_withdrawal_while_the_publisher_still_offers_the_release(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.company.notices[OLD] = "advisory"
        self.company.records["garden"].append(PATCH)
        update = self.client.select(self.company.publish(2)).lock
        self.assertIn(pin(PATCH), pins(update))
        self.assertEqual(self.client.replay(update), set())
        self.assertEqual(self.client.replay(lock), {OLD})
        self.client.approve_offline(lock)
        self.company.notices[OLD] = "withdrawn"
        self.assertEqual(self.client.select(self.company.publish(3)).lock, update)
        with self.assertRaises(Refused) as error:
            self.client.replay(lock, use_grant=True)
        # No cache trace before the refusal.
        self.assertEqual(str(error.exception), "withdrawn release: " + OLD)
        self.company.notices.clear()
        self.company.records["garden"].pop()
        later = self.company.publish(4)
        for client in (self.install("developer"), self.install("new")):
            with self.assertRaisesRegex(Refused, "withdrawn release: " + OLD):
                client.select(later)
            with self.assertRaisesRegex(Refused, "withdrawn release: " + OLD):
                client.replay(lock)
        self.company.withdrawn.clear()  # an inconsistent signed history
        with self.assertRaisesRegex(Refused, "missing prior withdrawal"):
            self.client.refresh(self.company.publish(5))

    def test_disconnected_approval_cannot_learn_about_a_withdrawal(self):
        lock = self.client.select(self.company.publish(1)).lock
        self.client.approve_offline(lock)
        self.clock.tick(DAY)
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        current = self.company.publish(2)
        online = self.install("online")
        online.select(current)
        with self.assertRaisesRegex(Refused, "withdrawn release"):
            online.replay(lock)
        self.install("developer").replay(lock, use_grant=True)
        self.client.select(current)
        with self.assertRaisesRegex(Refused, "withdrawn release"):
            self.client.replay(lock, use_grant=True)
        self.clock.tick(DAY)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.install("developer").replay(lock, use_grant=True)

    def test_partial_refresh_cannot_restore_older_approvals(self):
        first = self.company.publish(1)
        lock = self.client.select(first).lock
        self.client.approve_offline(lock)
        self.company.notices[OLD] = "withdrawn"
        broken = self.company.publish(2)
        name = next(
            p for p in broken.files
            if p.startswith("targets/") and p.endswith(".garden.json")
        )
        broken.files[name] = b"!" + broken.files[name][1:]
        with self.assertRaises(exceptions.LengthOrHashMismatchError):
            self.client.select(broken)
        restarted = self.install("developer")
        self.assertEqual(restarted.load().notices[OLD], "withdrawn")
        # The damaged publisher also signed Queue, reached before Stack.
        with self.assertRaisesRegex(Refused, "unapproved release: company:garden/queue@"):
            restarted.replay(lock, use_grant=True)
        with self.assertRaises(exceptions.BadVersionNumberError):
            self.client.select(first)
        self.company.notices.clear()
        with self.assertRaisesRegex(Refused, "withdrawn release"):
            self.install("developer").select(self.company.publish(3))

    def test_a_new_machine_has_no_rollback_history(self):
        first = self.company.publish(1)
        lock = self.client.select(first).lock
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        update = self.client.select(self.company.publish(2)).lock
        # Start another updater with the persisted metadata, not Python memory.
        with self.assertRaises(exceptions.BadVersionNumberError):
            self.install("developer").select(first)
        new = self.install("new")
        self.assertEqual(new.select(first).lock, lock)
        new.replay(lock)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            new.replay(update)
        self.clock.tick(DAY)
        with self.assertRaises(exceptions.ExpiredMetadataError):
            self.install("later").select(first)

    def test_company_can_provision_a_minimum_snapshot_before_checkout(self):
        first = self.company.publish(1)
        old = self.client.select(first).lock
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        bundle = self.company.publish(2)
        lock = self.client.select(bundle).lock
        image = Installation(
            self.base / "managed", self.company.bootstrap, self.base / "not-yet-cloned",
        )
        image.refresh(bundle)
        requests = bundle.requests.copy()
        managed = self.install("managed")
        managed.replay(lock)
        with self.assertRaisesRegex(Refused, "withdrawn release"):
            managed.replay(old)
        self.assertEqual(bundle.requests, requests)
        with self.assertRaises(exceptions.BadVersionNumberError):
            managed.select(first)

    def test_a_conflict_quarantines_one_binding_not_a_whole_publisher(self):
        lock = self.client.select(self.company.publish(1)).lock
        unused = next(r for r in self.company.records["garden"] if r["version"] == "2.0.0")
        self.assertNotIn(pin(unused), pins(lock))
        unused["blake2b-256"] = "0" * 64
        choice = self.client.select(self.company.publish(2))
        self.assertEqual(choice.quarantined, {pin(unused)})
        self.assertEqual(choice.lock, lock)
        self.install("developer").replay(lock)
        self.company.notices[pin(unused)] = "withdrawn"
        current = self.company.publish(3)
        for client in (self.install("developer"), self.install("new")):
            choice = client.select(current)
            self.assertEqual(choice.quarantined, set())
            self.assertEqual(choice.lock, lock)
            client.replay(lock)

    def test_key_change_cannot_reassign_a_contested_version(self):
        bogus = dict(PATCH, **{"blake2b-256": "e" * 64})
        self.company.records["garden"].append(bogus)
        bad = self.client.select(self.company.publish(1)).lock
        self.company.keys["garden"] = CryptoSigner.generate_ed25519()
        self.company.records["garden"][-1] = PATCH
        choice = self.install("developer").select(self.company.publish(2))
        self.assertEqual(choice.quarantined, {pin(PATCH)})
        self.assertIn(OLD, pins(choice.lock))
        with self.assertRaisesRegex(Refused, "conflicting release"):
            self.client.replay(bad)
        self.company.notices[pin(PATCH)] = "withdrawn"
        self.assertEqual(self.client.select(self.company.publish(3)).lock, choice.lock)

    def test_replacing_just_the_requirements_also_changes_the_release(self):
        self.client.select(self.company.publish(1))
        parser = self.company.records["community"][0]
        parser["requires"][0][1] = "1.1.0"
        with self.assertRaisesRegex(Refused, "conflicting release: " + pin(parser)):
            self.client.select(self.company.publish(2))

    def test_a_new_valid_signature_does_not_make_a_release_immutable(self):
        lock = self.client.select(self.company.publish(1)).lock
        row = next(r for r in self.company.records["garden"] if pin(r) == OLD)
        row["blake2b-256"] = PATCH["blake2b-256"]
        replacement = self.company.publish(2)
        with self.assertRaisesRegex(Refused, "conflicting release"):
            self.install("developer").select(replacement)
        new = self.install("new")
        changed = new.select(replacement).lock
        self.assertNotEqual(changed, lock)
        shutil.copyfile(self.patch, self.stack)
        new.replay(changed)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            new.replay(lock)


if __name__ == "__main__":
    DRIVER = Path(sys.argv.pop(1)).resolve(strict=True)
    unittest.main()
