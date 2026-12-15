import unittest
from copy import deepcopy

import check_workflows as policy


class WorkflowPolicyTests(unittest.TestCase):
    def workflow(self):
        return {
            "permissions": {"contents": "read"},
            "jobs": {
                "check": {
                    "steps": [
                        {
                            "uses": "actions/checkout@" + "a" * 40,
                            "with": {"persist-credentials": "false"},
                        },
                        {
                            "run": "test",
                            "env": {"TOKEN": "$" + "{{ secrets.PACKAGE_TOKEN }}"},
                        },
                    ]
                }
            },
        }

    def test_unpinned_action_reference_is_rejected(self):
        reference = "example/security/.github/actions/gitleaks@UNPUBLISHED"
        self.assertTrue(policy.check_uses(reference, "fixture"))

    def test_composite_action_pins_are_checked(self):
        steps = [
            {"uses": "actions/setup-python@" + "a" * 40},
            {"run": "true", "shell": "bash"},
        ]
        document = {"runs": {"using": "composite", "steps": steps}}
        self.assertEqual(policy.check_composite_action(document, "fixture"), [])
        steps[0]["uses"] = "actions/setup-python@v6"
        self.assertTrue(policy.check_composite_action(document, "fixture"))

    def test_malformed_composite_action_is_rejected(self):
        documents: tuple[object, ...] = (
            None,
            {},
            {"runs": {"using": "composite", "steps": None}},
        )
        for document in documents:
            with self.subTest(document=document):
                self.assertTrue(policy.check_composite_action(document, "fixture"))

    def test_commit_pins_and_step_credentials_are_allowed(self):
        self.assertEqual(policy.check_workflow(self.workflow(), "fixture"), [])

    def test_checkout_must_explicitly_disable_persisted_credentials(self):
        for options in ({}, {"persist-credentials": "true"}):
            document = self.workflow()
            document["jobs"]["check"]["steps"][0]["with"] = options
            self.assertTrue(policy.check_workflow(document, "fixture"))

    def test_build_credentials_must_use_secret_mounts(self):
        document = self.workflow()
        step = {
            "uses": "docker/build-push-action@" + "a" * 40,
            "with": {"build-args": "TOKEN=${{ secrets.PACKAGE_TOKEN }}"},
        }
        document["jobs"]["check"]["steps"].append(step)
        self.assertTrue(policy.check_workflow(document, "fixture"))
        step["with"] = {"secrets": "core_release_token=${{ secrets.PACKAGE_TOKEN }}"}
        self.assertEqual(policy.check_workflow(document, "fixture"), [])

    def test_tags_and_banned_action_are_rejected(self):
        for reference in (
            "actions/checkout@v6",
            "actions/checkout@" + "a" * 39,
            "tj-actions/changed-files@" + "a" * 40,
            "docker://example/tool:1.0.0",
        ):
            with self.subTest(reference=reference):
                document = self.workflow()
                document["jobs"]["check"]["steps"][0]["uses"] = reference
                self.assertTrue(policy.check_workflow(document, "fixture"))

    def test_digest_pins_and_local_workflows_are_allowed(self):
        for reference in (
            "docker://example/tool@sha256:" + "b" * 64,
            "./.github/workflows/build.yml",
        ):
            with self.subTest(reference=reference):
                self.assertEqual(policy.check_uses(reference, "fixture"), [])

    def test_credentials_cannot_be_workflow_or_job_environment(self):
        for value in (
            "$" + "{{ secrets.PACKAGE_TOKEN }}",
            "$" + "{{ secrets['TOKEN'] }}",
            "$" + "{{ github.token }}",
            "$" + "{{ SeCrEtS.PACKAGE_TOKEN }}",
            "$" + "{{ GITHUB.TOKEN }}",
            "$" + "{{ github['TOKEN'] }}",
        ):
            for location in ("workflow", "job"):
                with self.subTest(location=location, value=value):
                    document = self.workflow()
                    target = (
                        document
                        if location == "workflow"
                        else document["jobs"]["check"]
                    )
                    target["env"] = {"TOKEN": value}
                    self.assertTrue(policy.check_workflow(document, "fixture"))

    def test_explicit_minimal_permissions_are_required(self):
        samples: tuple[object, ...] = (
            None,
            "read-all",
            "write-all",
            {"contents": "write"},
            {"contents": []},
        )
        for permissions in samples:
            with self.subTest(permissions=permissions):
                document = self.workflow()
                document["permissions"] = permissions
                self.assertTrue(policy.check_workflow(document, "fixture"))

    def test_read_and_none_permissions_are_allowed(self):
        for permissions in (
            {},
            {"contents": "none"},
            {"contents": "read", "issues": "none"},
        ):
            with self.subTest(permissions=permissions):
                document = self.workflow()
                document["permissions"] = permissions
                self.assertEqual(policy.check_workflow(document, "fixture"), [])

    def test_write_permissions_can_be_limited_to_a_job(self):
        document = self.workflow()
        document["jobs"]["check"]["permissions"] = {"contents": "write"}
        self.assertEqual(policy.check_workflow(document, "fixture"), [])

    def test_malformed_workflows_fail(self):
        documents: tuple[object, ...] = (
            [],
            {},
            {"permissions": {}, "jobs": {"bad": None}},
        )
        for document in documents:
            with self.subTest(document=document):
                self.assertTrue(policy.check_workflow(deepcopy(document), "fixture"))


if __name__ == "__main__":
    unittest.main()
