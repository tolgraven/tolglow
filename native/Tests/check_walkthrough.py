#!/usr/bin/env python3
"""Static checks for the glasses walkthrough (#1256); does not compile or run Swift."""
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
REPO = ROOT.parent


class WalkthroughContract(unittest.TestCase):
    def test_external_display_scene_is_declared_and_routed(self):
        project = (ROOT / 'project.yml').read_text()
        self.assertIn('UIWindowSceneSessionRoleExternalDisplayNonInteractive:', project)
        self.assertIn('$(PRODUCT_MODULE_NAME).GlassesSceneDelegate', project)
        display = (ROOT / 'iOS/Walkthrough/GlassesDisplay.swift').read_text()
        self.assertIn('session.role == .windowExternalDisplayNonInteractive', display)
        self.assertIn('UIApplicationDelegateAdaptor(PhoneAppDelegate.self)', (ROOT / 'iOS/TolglowPhoneApp.swift').read_text())

    def test_pose_bridge_is_one_way_bounded_and_matches_the_page(self):
        display = (ROOT / 'iOS/Walkthrough/GlassesDisplay.swift').read_text()
        page = (REPO / 'src/studio/tolglow/studio/walkthrough.cljs').read_text()
        self.assertNotIn('WKScriptMessageHandler', display)
        self.assertNotIn('userContentController', display)
        self.assertIn("'tolglow:head-pose'", display)
        self.assertIn('"tolglow:head-pose"', page)
        self.assertIn('#{"venue" "field"}', page)
        self.assertIn('case venue, field', display)
        self.assertIn('appendingPathComponent("walkthrough")', display)
        self.assertIn('if inFlight { pending = .some(pose); return }', display)
        for key in ['\\"position\\"', '\\"orientation\\"', '\\"diagonal-fov\\"', '\\"view\\"']:
            self.assertIn(key, display)

    def test_backgrounding_and_tracking_loss_stop_the_walkthrough(self):
        self.assertIn('WalkthroughController.shared.stop()', (ROOT / 'iOS/TolglowPhoneApp.swift').read_text())
        tracker = (ROOT / 'iOS/Walkthrough/HeadPoseTracker.swift').read_text()
        for required in ['configuration.worldAlignment = .gravity', 'AVCaptureDevice.requestAccess',
                         'case .normal = frame.camera.trackingState', 'func sessionWasInterrupted',
                         'FloorAlignment.worldToRig', 'viewMatrix(for: mount.orientation)']:
            self.assertIn(required, tracker)
        self.assertIn('FloorAlignment.worldToRig', (ROOT / 'iOS/RigCalibration/RigScanner.swift').read_text())


if __name__ == '__main__':
    unittest.main(verbosity=2)
