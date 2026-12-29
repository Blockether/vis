//! The ways through the nodes of a view.

use vis_contract::view::Component;

/// The node `id` in the trees `nodes`.
pub(super) fn find<'a>(nodes: &'a [Component], id: &str) -> Option<&'a Component> {
    nodes.iter().find_map(|node| {
        if node.id() == id {
            Some(node)
        } else {
            find(node.children(), id)
        }
    })
}

/// The list that holds the node `id`, and its place there.
pub(super) fn locate<'a>(
    nodes: &'a mut Vec<Component>,
    id: &str,
) -> Option<(&'a mut Vec<Component>, usize)> {
    if let Some(at) = nodes.iter().position(|node| node.id() == id) {
        return Some((nodes, at));
    }
    nodes
        .iter_mut()
        .filter_map(Component::children_mut)
        .find_map(|children| locate(children, id))
}

/// The node `id` in the trees `nodes`, to change it.
pub(super) fn find_mut<'a>(nodes: &'a mut Vec<Component>, id: &str) -> Option<&'a mut Component> {
    let (nodes, at) = locate(nodes, id)?;
    nodes.get_mut(at)
}

/// Each node of the trees `nodes` in reading order.
pub(super) fn flatten(nodes: &[Component]) -> Vec<&Component> {
    fn walk<'a>(nodes: &'a [Component], found: &mut Vec<&'a Component>) {
        for node in nodes {
            found.push(node);
            walk(node.children(), found);
        }
    }
    let mut found = Vec::new();
    walk(nodes, &mut found);
    found
}

/// The nodes that the submit button `id` sends: those of the group around it.
pub(super) fn submit_scope<'a>(nodes: &'a [Component], id: &str) -> Option<&'a [Component]> {
    fn walk<'a>(
        nodes: &'a [Component],
        group: &'a [Component],
        id: &str,
    ) -> Option<&'a [Component]> {
        nodes.iter().find_map(|node| {
            if node.id() == id {
                return Some(group);
            }
            let children = node.children();
            let group = if node.word().is_group() {
                children
            } else {
                group
            };
            walk(children, group, id)
        })
    }
    walk(nodes, nodes, id)
}
