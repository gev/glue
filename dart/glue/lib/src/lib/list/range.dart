import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';

/// Range special form
/// Mirrors Haskell Glue.Lib.List.Range.range exactly
final Ir range = IrSpecial(rangeImpl);

/// Range special form implementation
/// Mirrors Haskell Glue.Lib.List.Range.rangeImpl exactly
Eval<Ir> rangeImpl(List<Ir> rawArgs) {
  return sequenceAll(rawArgs.map(eval).toList()).bind((args) {
    return switch (args) {
      [IrInteger(value: final n)] => makeRange(0, n, n < 0 ? -1 : 1),
      [IrInteger(value: final a), IrInteger(value: final b)] => makeRange(
        a,
        b,
        a > b ? -1 : 1,
      ),
      [
        IrInteger(value: final a),
        IrInteger(value: final b),
        IrInteger(value: final step),
      ] =>
        makeRange(a, b, step),
      _ => throwError(
        wrongArgumentType([
          'integer stop, or start and stop with optional step',
        ]),
      ),
    };
  });
}

Eval<Ir> makeRange(int start, int stop, int step) {
  if (step == 0) return throwError(wrongArgumentType(['nonzero step']));
  final values = <Ir>[];
  final limit = BigInt.from(stop);
  final stride = BigInt.from(step);
  for (
    var i = BigInt.from(start);
    step > 0 ? i < limit : i > limit;
    i += stride
  ) {
    values.add(IrInteger(i.toInt()));
  }
  return Eval.pure(IrList(values));
}
