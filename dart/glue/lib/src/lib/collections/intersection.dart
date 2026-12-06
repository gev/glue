import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir intersection = IrNativeFunc(intersectionImpl);

Eval<Ir> intersectionImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(intersectionWith(collection)));

Eval<Ir> Function(Ir) intersectionWith(Ir collection) =>
    (Ir key) => withSet(
      collection,
      (left) =>
          withSet(key, (right) => Eval.pure(wrapSet(left.intersection(right)))),
    );
