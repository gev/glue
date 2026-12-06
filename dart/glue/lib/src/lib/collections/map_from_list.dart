import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir mapFromList = IrNativeFunc(mapFromListImpl);

Eval<Ir> mapFromListImpl(Ir collection) {
  if (collection case IrList(:final elements)) {
    var result = CollectionMap();
    for (final entry in elements) {
      switch (entry) {
        case IrList(:final elements) when elements.length == 2:
          result = result.add(elements[0], elements[1]);
        default:
          return invalid(['two-element key/value list']);
      }
    }
    return Eval.pure(wrapMap(result));
  }
  return invalid(['list of map entries']);
}
