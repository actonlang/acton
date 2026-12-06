void dict_reserveQ___ext_init__(void) {}

void *dict_reserveQ_table_storage(B_dict value) {
    return value->table;
}

bool dict_reserveQ_uses_table(B_dict value, void *table) {
    return value->table == table;
}
