use std::{
    fs::File,
    io::{BufReader, Read},
};

use peridot_tp_gltf::{binary, json};

fn main() {
    let mut f = BufReader::new(
        File::open(std::env::args().nth(1).expect("input file")).expect("file.open"),
    );
    if !binary::try_verify_magic(&mut f) {
        panic!("cannot verify glb magic");
    }
    let hdr = binary::Header::read(&mut f).expect("glb.header.read");
    assert_eq!(hdr.version, 2);
    println!("hdr: {hdr:?}");

    let chunk0_hdr = binary::ChunkHeader::read(&mut f).expect("glb.chunk_header.read");
    assert_eq!(chunk0_hdr.r#type, binary::ChunkType::Json);
    println!("chunk0_hdr: {chunk0_hdr:?}");
    let mut content = Vec::<u8>::with_capacity(chunk0_hdr.length as _);
    f.read_exact(unsafe { core::mem::transmute(content.spare_capacity_mut()) })
        .expect("glb.chunk0.read");
    unsafe {
        content.set_len(chunk0_hdr.length as _);
    }
    let json_content: json::GLTF =
        serde_json::from_str(str::from_utf8(&content).expect("glb.chunk0.content.invalid"))
            .expect("glb.chunk0.parse");
    println!("{json_content:#?}");

    let default_scene = json_content.scene.map_or_else(
        || json_content.scenes.first().expect("no scene"),
        |x| &json_content.scenes[x],
    );
    fn rec_node(json_content: &peridot_tp_gltf::json::GLTF, index: usize, indent: usize) {
        println!("{}+ {:?}", "  ".repeat(indent), json_content.nodes[index]);
        for n in json_content.nodes[index].children.iter() {
            rec_node(json_content, *n, indent + 1);
        }
    }
    for n in default_scene.nodes.iter() {
        rec_node(&json_content, *n, 0);
    }
    for (n, m) in json_content.meshes.iter().enumerate() {
        println!("mesh #{n}: {m:?}");
    }

    let scene_prefab = generate_scene_prefab(&json_content, json_content.scene.unwrap_or(0));
    println!("{scene_prefab:#?}");
}

fn generate_scene_prefab(
    gltf: &peridot_tp_gltf::json::GLTF,
    scene_index: usize,
) -> GeneratedPrefabEntity {
    let scene = &gltf.scenes[scene_index];

    GeneratedPrefabEntity {
        name: scene.name.clone().unwrap_or_else(|| "Scene Root".into()),
        transform: GeneratedPrefabEntityTransformData {
            position: [0.0; 3],
            rotation: [0.0, 0.0, 0.0, 1.0],
            scale: [1.0; 3],
            children: scene
                .nodes
                .iter()
                .map(|&n| generate_node_prefab(gltf, n))
                .collect(),
        },
        render_data: None,
    }
}

fn generate_node_prefab(
    gltf: &peridot_tp_gltf::json::GLTF,
    node_index: usize,
) -> GeneratedPrefabEntity {
    let node = &gltf.nodes[node_index];
    let children = node
        .children
        .iter()
        .map(|&c| generate_node_prefab(gltf, c))
        .collect::<Vec<_>>();

    let mesh = node.mesh.map(|n| &gltf.meshes[n]);
    if mesh.is_none_or(|m| m.primitives.len() == 1) {
        // could be represented into single entity
        return GeneratedPrefabEntity {
            name: node.name.clone().unwrap_or_else(|| "Entity".into()),
            transform: GeneratedPrefabEntityTransformData {
                position: node.translation,
                rotation: node.rotation,
                scale: node.scale,
                children,
            },
            render_data: mesh.map(|m| GeneratedPrefabEntityRenderData {
                mesh: node.mesh.expect("no mesh?"),
                mesh_prim: 0,
                material: m.primitives[0].material,
            }),
        };
    }

    // node has multiple mesh-primitive: generate as child
    let mesh = mesh.expect("unreachable");
    GeneratedPrefabEntity {
        name: node.name.clone().unwrap_or_else(|| "Entity".into()),
        transform: GeneratedPrefabEntityTransformData {
            position: node.translation,
            rotation: node.rotation,
            scale: node.scale,
            children: mesh
                .primitives
                .iter()
                .enumerate()
                .map(|(n, mp)| GeneratedPrefabEntity {
                    name: format!(
                        "{}.{}.{n}",
                        node.name.as_deref().unwrap_or("Entity"),
                        mesh.name.as_deref().unwrap_or("Mesh")
                    ),
                    transform: GeneratedPrefabEntityTransformData {
                        position: [0.0; 3],
                        rotation: [0.0, 0.0, 0.0, 1.0],
                        scale: [1.0; 3],
                        children: Vec::new(),
                    },
                    render_data: Some(GeneratedPrefabEntityRenderData {
                        mesh: node.mesh.expect("no mesh?"),
                        mesh_prim: n,
                        material: mp.material,
                    }),
                })
                .chain(children)
                .collect(),
        },
        render_data: None,
    }
}

#[derive(Debug)]
pub struct GeneratedPrefabEntity {
    pub name: String,
    pub transform: GeneratedPrefabEntityTransformData,
    pub render_data: Option<GeneratedPrefabEntityRenderData>,
}

#[derive(Debug)]
pub struct GeneratedPrefabEntityTransformData {
    pub position: [f32; 3],
    pub rotation: [f32; 4],
    pub scale: [f32; 3],
    pub children: Vec<GeneratedPrefabEntity>,
}

#[derive(Debug)]
pub struct GeneratedPrefabEntityRenderData {
    pub mesh: usize,
    pub mesh_prim: usize,
    pub material: Option<usize>,
}
