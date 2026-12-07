import simd

/// Operator-provided rig alignment shared by rig scanning and the glasses
/// walkthrough: a floor point is the rig origin, a second level floor point
/// gives +Z, gravity gives +Y. Not automatic correspondence with a room.
enum FloorAlignment {
    enum Failure: Error {
        case notLevel, tooClose
        var message: String {
            switch self {
            case .notLevel: return "Tap two points on the same level floor"
            case .tooClose: return "Choose a heading point at least half a metre from origin"
            }
        }
    }

    /// Row-major 4×4 transform from a gravity-aligned AR world to rig metres.
    static func worldToRig(origin: SIMD3<Float>, heading: SIMD3<Float>) -> Result<[Float], Failure> {
        var z = heading - origin
        guard abs(z.y) < 0.15 else { return .failure(.notLevel) }
        z.y = 0
        guard simd_length(z) >= 0.5 else { return .failure(.tooClose) }
        z = simd_normalize(z)
        let up = SIMD3<Float>(0, 1, 0), x = simd_cross(up, z)
        return .success([x.x, x.y, x.z, -simd_dot(x, origin),
                         0, 1, 0, -origin.y, z.x, z.y, z.z, -simd_dot(z, origin), 0, 0, 0, 1])
    }

    static func matrix(_ rowMajor: [Float]) -> simd_float4x4 {
        simd_float4x4(rows: (0..<4).map { row in SIMD4(rowMajor[row * 4], rowMajor[row * 4 + 1], rowMajor[row * 4 + 2], rowMajor[row * 4 + 3]) })
    }
}
