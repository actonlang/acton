void dict_next_itemQ___ext_init__(void) {}

B_list dict_next_itemQ_items(B_dict d) {
    B_list res = B_listG_new(NULL, NULL);
    struct B_IteratorD_dict_items items;
    $dictD_U_items_init(&items, d);
    $WORD key, value;
    while ($dictD_U__next_item(&items, &key, &value))
        B_list_base_append((B_list_base)res, $NEWTUPLE(2, key, value));
    return res;
}
