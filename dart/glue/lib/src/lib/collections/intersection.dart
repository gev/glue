import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir intersection = IrNativeFunc(intersectionImpl);

Eval<Ir> intersectionImpl(Ir elements) =>
    Eval.pure(IrNativeFunc(intersectionWith(elements)));

Eval<Ir> Function(Ir) intersectionWith(Ir elements) =>
    (Ir collection) => withSetOrVoid(
      elements,
      (incoming) => withSetOrVoid(
        collection,
        (target) => Eval.pure(wrapSet(target.intersection(incoming))),
      ),
    );
