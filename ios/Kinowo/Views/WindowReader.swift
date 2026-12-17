import SwiftUI
import UIKit

/// An invisible UIKit view that reports a value SwiftUI does not give, about the
/// window it is in; a subclass decides when to call `onChange`.
class WindowReaderView<Value>: UIView {
    var onChange: ((Value) -> Void)?

    override required init(frame: CGRect) {
        super.init(frame: frame)
        isUserInteractionEnabled = false
    }

    @available(*, unavailable)
    required init?(coder: NSCoder) { fatalError("made in code only") }
}

/// Puts a `WindowReaderView` behind a SwiftUI view.
struct WindowReader<Value, Reader: WindowReaderView<Value>>: UIViewRepresentable {
    let onChange: (Value) -> Void

    init(onChange: @escaping (Value) -> Void) { self.onChange = onChange }

    func makeUIView(context: Context) -> Reader { Reader(frame: .zero) }

    func updateUIView(_ view: Reader, context: Context) { view.onChange = onChange }
}
