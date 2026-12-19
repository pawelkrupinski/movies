import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif

/// An HTTP answer of `status` carrying `headers`, for a test that judges what an answer means as a value
/// (no stubbed session, no request).
public func httpAnswer(_ status: Int, headers: [String: String] = [:]) -> HTTPURLResponse {
    HTTPURLResponse(url: URL(string: "https://kinowo.net")!, statusCode: status, httpVersion: nil, headerFields: headers)!
}
