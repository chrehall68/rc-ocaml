public class OCamlObject {
    // no need for typeId since = can only be used
    // on things of the same type
    public final int variantId;
    public final Object[] fields;

    public OCamlObject(int variantId, Object[] fields) {
        this.variantId = variantId;
        this.fields = fields;
    }
}
