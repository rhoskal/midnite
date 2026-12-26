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
from tuf.ngclient import Updater
from tuf.ngclient.fetcher import FetcherInterface


BASE = "https://company.invalid/"
ROLES = ("root", "timestamp", "snapshot", "targets")
SCOPES = ("community", "garden")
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


def invoke(*args, data=None, cwd=None):
    result = subprocess.run(
        [DRIVER, "company", *args], input=data, cwd=cwd, capture_output=True,
    )
    if result.returncode == 1:
        raise Refused(result.stderr.decode().strip())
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

    def publish(self, version, *, garden_signer=None, publisher_lifetime=7 * DAY):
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
            publisher = Targets(
                version, expires=now() + publisher_lifetime,
                targets={name: target(name, self.records[scope])},
            )
            signer = garden_signer if scope == "garden" else None
            meta[name] = metadata(scope, publisher, signer or self.keys[scope])

        targets = Targets(
            version, expires=now() + 30 * DAY, delegations=Delegations(keys, roles),
            targets={"notices.json": target("notices.json", self.notices)},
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


@dataclass
class State:
    """Company decisions that TUF's own metadata cache doesn't remember."""

    bootstrap: str
    seen: dict[str, dict] = field(default_factory=dict)
    withdrawn: list[str] = field(default_factory=list)
    current: list[str] | None = None
    advisories: list[str] = field(default_factory=list)
    expires: float = 0
    reviewed: str | None = None
    until: float = 0

    def approvals(self, lock=None, *, use_grant=False):
        """A grant can relax expiry, never authorise a new release."""
        at = now().timestamp()
        if self.current is None:
            raise Refused("refresh required")
        if at < self.expires:
            return [self.seen[k] for k in self.current]
        if lock is None or not use_grant or self.reviewed is None:
            raise Refused("catalogue expired")
        if lock != self.reviewed.encode() or at >= self.until:
            raise Refused("no current approval for these exact lock bytes")
        reviewed = pins(self.reviewed)
        return [self.seen[k] for k in self.current if k in reviewed]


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
        pending = self.home / "pending"
        pending.write_text(json.dumps(asdict(state)))
        pending.replace(self.path)

    def load(self):
        state = State(**json.loads(self.path.read_bytes()))
        if state.bootstrap.encode() != self.bootstrap:
            raise Refused("different trust root for this installation")
        return state

    def refresh(self, mirror):
        # Never fall back to earlier approvals after an incomplete refresh.
        state = self.load()
        state.current = state.reviewed = None
        self.save(state)
        metadata = self.home / "metadata"
        updater = Updater(
            str(metadata), BASE + "metadata/", str(self.home / "targets"),
            BASE + "targets/", fetcher=mirror, bootstrap=self.bootstrap,
        )
        updater.refresh()

        def target(name):
            info = updater.get_targetinfo(name)
            if info is None:
                raise Refused(f"no authorised target for {name}")
            data = Path(updater.download_target(info)).read_bytes()
            info.verify_length_and_hashes(data)
            return data

        notices = json.loads(target("notices.json"), object_pairs_hook=unique_fields)
        if not isinstance(notices, dict) or any(
            v not in ("advisory", "withdrawn") for v in notices.values()
        ):
            raise Refused("unknown company notice")
        # Retain a verified withdrawal even if a later target is unavailable.
        withdrawn = {k for k, v in notices.items() if v == "withdrawn"}
        state.withdrawn = sorted(withdrawn.union(state.withdrawn))
        self.save(state)
        state.advisories = [k for k, v in notices.items() if v == "advisory"]
        records = {}
        for scope in SCOPES:
            # Use the selector's own decoder before remembering any binding.
            body = target(f"{scope}.json")
            checked = invoke("check-scope", scope, data=body, cwd=self.home)
            for row in json.loads(checked.stdout):
                key = pin(row)
                if key in state.seen and state.seen[key] != row:
                    raise Refused(f"conflicting release: {key}")
                records[key] = row

        # These are the roles verified by the updater in this fixed fixture.
        expires = min(
            Metadata.from_file(str(metadata / f"{r}.json")).signed.expires
            for r in ROLES + SCOPES
        )
        state.seen.update(records)
        state.current = [k for k in records if k not in state.withdrawn]
        state.expires = expires.timestamp()
        self.save(state)
        return state

    def driver(self, action, approvals, lock=None):
        with NamedTemporaryFile("w", dir=self.home) as records:
            json.dump(approvals, records)
            records.flush()
            result = invoke(
                action, "--test-records", records.name, data=lock, cwd=self.work,
            )
        if action == "replay":
            assert result.stdout == b"Checked company:shop/jobs: Main\n"
            assert b"catalogue" not in result.stderr
        return result.stdout

    def select(self, mirror):
        return self.driver("select", self.refresh(mirror).approvals())

    def approve_offline(self, lock):
        # Simulate an independent reviewer. An exception can't renew itself.
        state = self.load()
        self.driver("replay", state.approvals(), lock)
        state.reviewed = lock.decode()
        state.until = (now() + 3 * DAY).timestamp()
        self.save(state)

    def replay(self, lock, *, use_grant=False):
        state = self.load()
        approvals = state.approvals(lock, use_grant=use_grant)
        self.driver("replay", approvals, lock)
        return pins(lock).intersection(state.advisories)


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
        lock = self.client.select(mirror)
        self.assertIn(OLD, pins(lock))
        calls = mirror.requests.copy()
        self.assertEqual(self.client.replay(lock), set())
        self.assertEqual(mirror.requests, calls)
        with self.assertRaisesRegex(Refused, "refresh required"):
            self.install("new").replay(lock, use_grant=True)
        with self.assertRaisesRegex(Refused, "different trust root"):
            wrong = Installation(self.base / "developer", other.bootstrap, self.work)
            wrong.replay(lock)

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
        lock = self.install("developer").select(self.company.publish(2))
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

    def test_expiry_is_not_permission_to_select_or_extend_an_exception(self):
        mirror = self.company.publish(1)
        lock = self.client.select(mirror)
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
        self.assertEqual(self.client.select(self.company.publish(2)), lock)

    def test_publisher_approval_can_expire_before_the_timestamp(self):
        mirror = self.company.publish(1, publisher_lifetime=timedelta(hours=1))
        lock = self.client.select(mirror)
        self.clock.tick(timedelta(hours=1))
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.client.replay(lock)
        with self.assertRaises(exceptions.ExpiredMetadataError):
            self.client.select(mirror)

    def test_key_rotation_preserves_pins_but_the_retired_key_cannot_sign(self):
        lock = self.client.select(self.company.publish(1))
        retired = self.company.keys["garden"]
        self.company.keys["garden"] = CryptoSigner.generate_ed25519()
        self.assertEqual(self.client.select(self.company.publish(2)), lock)
        self.client.approve_offline(lock)
        with self.assertRaises(exceptions.UnsignedMetadataError):
            self.client.select(self.company.publish(3, garden_signer=retired))
        with self.assertRaisesRegex(Refused, "refresh required"):
            self.client.replay(lock, use_grant=True)

    def test_a_new_publisher_key_must_reapprove_the_old_record(self):
        lock = self.client.select(self.company.publish(1))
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

    def test_advisory_then_withdrawal_while_the_publisher_still_offers_the_release(self):
        lock = self.client.select(self.company.publish(1))
        self.company.notices[OLD] = "advisory"
        self.company.records["garden"].append(PATCH)
        update = self.client.select(self.company.publish(2))
        self.assertIn(pin(PATCH), pins(update))
        self.assertEqual(self.client.replay(update), set())
        self.assertEqual(self.client.replay(lock), {OLD})
        self.client.approve_offline(lock)
        self.company.notices[OLD] = "withdrawn"
        self.assertEqual(self.client.select(self.company.publish(3)), update)
        with self.assertRaises(Refused) as error:
            self.client.replay(lock, use_grant=True)
        # No cache trace before the refusal.
        self.assertEqual(str(error.exception), "unapproved release: " + OLD)
        self.company.notices.clear()
        self.company.records["garden"].pop()
        with self.assertRaisesRegex(Refused, "cannot share one release"):
            self.install("developer").select(self.company.publish(4))

    def test_disconnected_approval_cannot_learn_about_a_withdrawal(self):
        lock = self.client.select(self.company.publish(1))
        self.client.approve_offline(lock)
        self.clock.tick(DAY)
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        current = self.company.publish(2)
        online = self.install("online")
        online.select(current)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            online.replay(lock)
        self.install("developer").replay(lock, use_grant=True)
        self.client.select(current)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            self.client.replay(lock, use_grant=True)
        self.clock.tick(DAY)
        with self.assertRaisesRegex(Refused, "catalogue expired"):
            self.install("developer").replay(lock, use_grant=True)

    def test_partial_refresh_cannot_restore_older_approvals(self):
        first = self.company.publish(1)
        lock = self.client.select(first)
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
        with self.assertRaisesRegex(Refused, "refresh required"):
            self.client.replay(lock, use_grant=True)
        with self.assertRaises(exceptions.BadVersionNumberError):
            self.client.select(first)
        self.company.notices.clear()
        with self.assertRaisesRegex(Refused, "cannot share one release"):
            self.install("developer").select(self.company.publish(3))

    def test_a_new_machine_has_no_rollback_history(self):
        first = self.company.publish(1)
        lock = self.client.select(first)
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        update = self.client.select(self.company.publish(2))
        # Start another updater with the persisted metadata, not Python memory.
        with self.assertRaises(exceptions.BadVersionNumberError):
            self.install("developer").select(first)
        new = self.install("new")
        self.assertEqual(new.select(first), lock)
        new.replay(lock)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            new.replay(update)
        self.clock.tick(DAY)
        with self.assertRaises(exceptions.ExpiredMetadataError):
            self.install("later").select(first)

    def test_company_can_provision_a_minimum_snapshot_before_checkout(self):
        first = self.company.publish(1)
        old = self.client.select(first)
        self.company.records["garden"].append(PATCH)
        self.company.notices[OLD] = "withdrawn"
        bundle = self.company.publish(2)
        lock = self.client.select(bundle)
        image = Installation(
            self.base / "managed", self.company.bootstrap, self.base / "not-yet-cloned",
        )
        image.refresh(bundle)
        requests = bundle.requests.copy()
        managed = self.install("managed")
        managed.replay(lock)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            managed.replay(old)
        self.assertEqual(bundle.requests, requests)
        with self.assertRaises(exceptions.BadVersionNumberError):
            managed.select(first)

    def test_replacing_just_the_requirements_also_changes_the_release(self):
        self.client.select(self.company.publish(1))
        parser = self.company.records["community"][0]
        parser["requires"][0][1] = "1.1.0"
        with self.assertRaisesRegex(Refused, "conflicting release: " + pin(parser)):
            self.client.select(self.company.publish(2))

    def test_a_new_valid_signature_does_not_make_a_release_immutable(self):
        lock = self.client.select(self.company.publish(1))
        row = next(r for r in self.company.records["garden"] if pin(r) == OLD)
        row["blake2b-256"] = PATCH["blake2b-256"]
        replacement = self.company.publish(2)
        with self.assertRaisesRegex(Refused, "conflicting release"):
            self.install("developer").select(replacement)
        new = self.install("new")
        changed = new.select(replacement)
        self.assertNotEqual(changed, lock)
        shutil.copyfile(self.patch, self.stack)
        new.replay(changed)
        with self.assertRaisesRegex(Refused, "unapproved release"):
            new.replay(lock)


if __name__ == "__main__":
    DRIVER = Path(sys.argv.pop(1)).resolve(strict=True)
    unittest.main()
