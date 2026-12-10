import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';

final Ir insert = IrNativeFunc(
  (index) => Eval.pure(
    IrNativeFunc(
      (value) =>
          Eval.pure(IrNativeFunc((target) => insertAt(index, value, target))),
    ),
  ),
);

Eval<Ir> insertAt(Ir index, Ir value, Ir target) {
  if (index is IrInteger && index.value >= 0) {
    final n = index.value;
    if (target is IrVoid && n == 0) return Eval.pure(const IrVoid());
    if (target is IrString &&
        value is IrVoid &&
        n <= target.value.runes.length) {
      return Eval.pure(target);
    }
    if (target is IrList && n <= target.elements.length) {
      return Eval.pure(
        IrList([...target.elements.take(n), value, ...target.elements.skip(n)]),
      );
    }
    if (target is IrString && value is IrString) {
      final chars = target.value.runes;
      if (n <= chars.length) {
        return Eval.pure(
          IrString(
            String.fromCharCodes([
              ...chars.take(n),
              ...value.value.runes,
              ...chars.skip(n),
            ]),
          ),
        );
      }
    }
  }
  return throwError(
    wrongArgumentType(['valid insertion index, value and sequence']),
  );
}
