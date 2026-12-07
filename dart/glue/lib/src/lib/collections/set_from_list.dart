import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir setFromList = IrNativeFunc(setFromListImpl);

Eval<Ir> setFromListImpl(Ir collection) => switch (collection) {
  IrList(:final elements) => Eval.pure(wrapSet(CollectionSet(elements))),
  _ => invalid(['list of set elements']),
};
