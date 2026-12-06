void flatdictQ___ext_init__(void) {}

$WORD flatdictQ_round_trip($WORD value) {
    return $deserialize($serialize(($Serializable)value, NULL), NULL);
}

void *flatdictQ_storage(B_flatdict value) {
    return value->table;
}

bool flatdictQ_uses_storage(B_flatdict value, void *previous) {
    return value->table == previous;
}
