/* For Hekhal.Native.Reader: AccessKit's nodes, and what it takes as structs. */
#include <accesskit.h>

void hekhal_node_bounds(accesskit_node *node, double left, double top, double right, double bottom)
{
    accesskit_node_set_bounds(node, (accesskit_rect){left, top, right, bottom});
}

void hekhal_node_caret(accesskit_node *node, accesskit_node_id line, size_t character)
{
    accesskit_text_position at = {line, character};
    accesskit_node_set_text_selection(node, (accesskit_text_selection){at, at});
}

/* As Hekhal.Native.Reader has them. */
enum { WINDOW, PANE, ENTRY, PARAGRAPH, SAID, RUN, LINK, BUTTON, CHECKBOX, FIELD };

accesskit_node *hekhal_node(int kind)
{
    static const accesskit_role roles[] = {ACCESSKIT_ROLE_WINDOW, ACCESSKIT_ROLE_DOCUMENT, ACCESSKIT_ROLE_ARTICLE, ACCESSKIT_ROLE_PARAGRAPH, ACCESSKIT_ROLE_LABEL, ACCESSKIT_ROLE_TEXT_RUN, ACCESSKIT_ROLE_LINK, ACCESSKIT_ROLE_BUTTON, ACCESSKIT_ROLE_CHECK_BOX, ACCESSKIT_ROLE_MULTILINE_TEXT_INPUT};
    accesskit_node *node = accesskit_node_new(roles[kind]);
    if (kind == RUN) accesskit_node_set_text_direction(node, ACCESSKIT_TEXT_DIRECTION_LEFT_TO_RIGHT);
    if (kind >= LINK) accesskit_node_add_action(node, ACCESSKIT_ACTION_CLICK), accesskit_node_add_action(node, ACCESSKIT_ACTION_FOCUS);
    if (kind == FIELD) accesskit_node_add_action(node, ACCESSKIT_ACTION_SET_VALUE);
    return node;
}

void hekhal_node_checked(accesskit_node *node, int checked) { accesskit_node_set_toggled(node, checked ? ACCESSKIT_TOGGLED_TRUE : ACCESSKIT_TOGGLED_FALSE); }

/* What another program asks for: of which node, whether it is a click, and the text to put there, if any. */
typedef void (*Asked)(uint64_t node, int is_click, const char *text);

static void on_action(accesskit_action_request *request, void *data)
{
    const char *text = request->action == ACCESSKIT_ACTION_SET_VALUE && request->data.has_value && request->data.value.tag == ACCESSKIT_ACTION_DATA_VALUE ? request->data.value.value : NULL;
    if (text || request->action == ACCESSKIT_ACTION_CLICK || request->action == ACCESSKIT_ACTION_FOCUS) ((Asked)data)(request->target_node, request->action == ACCESSKIT_ACTION_CLICK, text);
    accesskit_action_request_free(request);
}

static void on_deactivation(void *data) { (void)data; }

/* the tree is asked for on a thread of AccessKit's */
accesskit_unix_adapter *hekhal_reader_open(accesskit_activation_handler_callback tree, Asked asked) { return accesskit_unix_adapter_new(tree, NULL, on_action, (void *)asked, on_deactivation, NULL); }

void hekhal_reader_update(accesskit_unix_adapter *adapter, accesskit_tree_update_factory tree) { accesskit_unix_adapter_update_if_active(adapter, tree, NULL); }

void hekhal_reader_focused(accesskit_unix_adapter *adapter, int focused) { accesskit_unix_adapter_update_window_focus_state(adapter, focused); }
