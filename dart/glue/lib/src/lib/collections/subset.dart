import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir subset = IrNativeFunc(subsetImpl);

Eval<Ir> subsetImpl(Ir candidate) =>
    Eval.pure(IrNativeFunc(subsetWith(candidate)));

Eval<Ir> Function(Ir) subsetWith(Ir candidate) =>
    (Ir collection) => withSetOrVoid(
      candidate,
      (incoming) => withSetOrVoid(
        collection,
        (target) => Eval.pure(IrBool(target.containsAll(incoming))),
      ),
    );
