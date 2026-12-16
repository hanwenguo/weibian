use std::collections::HashSet;
use std::fs::{self, File, OpenOptions};
use std::io::Write;
use std::path::PathBuf;

use crate::args::NewCommand;
use crate::bundle::{TypstSource, collect_typst_sources};
use crate::config::{BuildConfig, WeibianConfig};
use crate::error::StrResult;

use ecow::EcoString;
use typst::syntax::{SyntaxNode, parse};
use typst_syntax::ast::{Args, FuncCall, Ident, Named, ShowRule, Str};

#[derive(Debug)]
struct NewConfig {
    files: Vec<TypstSource>,
    input_dir: PathBuf,
    title: EcoString,
    identifier: Option<EcoString>,
}

fn make_new_config(command: &NewCommand, config: &WeibianConfig) -> StrResult<NewConfig> {
    let build_config = BuildConfig::from(&command.args, config)?;
    let files = collect_typst_sources(&build_config.input_directory, &build_config.input_filters)?;
    let files = files
        .iter()
        .cloned()
        .map(|file| TypstSource {
            root_relative: file.root_relative.chars().skip(1).collect(),
            // removes the / from the beginning to make the path relative
        })
        .collect();

    let input_dir = build_config
        .input_directory
        .into_string()
        .map_err(|_| EcoString::from("could not convert path_buf to string"))
        .map(|str| PathBuf::from(str + "/"))?; // Adds the / to the end of the input directory

    let title = EcoString::from(&command.info.title);
    let identifier = &command.info.identifier;
    let identifier = if identifier == "" {
        None
    } else {
        Some(identifier)
    };

    Ok(NewConfig {
        files: files,
        input_dir,
        title,
        identifier: identifier.cloned().map(|x| EcoString::from(x)),
    })
}

fn attach(str: EcoString, ch: char) -> EcoString {
    let mut str1 = str.clone();
    str1.push(ch);
    str1
}

fn genereate_identifiers() -> HashSet<EcoString> {
    let identifier_chars: _ = ('0'..='9').chain('A'..='Z');

    identifier_chars
        .clone()
        .map(|ch| EcoString::from(ch))
        .flat_map(|strn| {
            identifier_chars
                .clone()
                .map(move |ch| attach(strn.clone(), ch))
        })
        .flat_map(|strn| {
            identifier_chars
                .clone()
                .map(move |ch| attach(strn.clone(), ch))
        })
        .flat_map(|strn| {
            identifier_chars
                .clone()
                .map(move |ch| attach(strn.clone(), ch))
        })
        .collect()
}

fn new_ident(taken: Vec<EcoString>) -> StrResult<EcoString> {
    let identifiers = genereate_identifiers();
    let taken = HashSet::from_iter(taken.iter().cloned());

    let mut diff = identifiers.difference(&taken);

    // is idents - taken empty?
    // if yes, then no new identifier can be found
    // if no, then give the new identifier
    diff.next().cloned().ok_or(EcoString::from(
        "All default identifiers are used up, manually enter an identifier",
    ))
}

fn ident_available(taken: Vec<EcoString>, suggested: &EcoString) -> bool {
    !taken.contains(suggested)
}

pub fn get_identifiers(contents: SyntaxNode) -> Vec<EcoString> {
    contents
        .children()
        // Only consider expressions that are ShowRules and at its contents
        // [ShowRule 1, ShowRule 2 ...]
        .filter(|child| child.is::<ShowRule>())
        .flat_map(|child| child.children())
        // Only look at the function call with name "template"
        // [FuncCall1 (name: template), FuncCall2 (name:template), ...]
        .filter(|child| child.is::<FuncCall>())
        .filter(|fc| {
            fc.children()
                .filter(|fcc| fcc.is::<Ident>())
                .any(|fcc| fcc.leaf_text() == "template")
        })
        // Focus on its named arguments
        // [Author1, Ident1, Date1, Author2, Ident2 ...]
        .flat_map(|tfc| tfc.children())
        .filter(|ch| ch.is::<Args>())
        .flat_map(|tfc| tfc.children())
        .filter(|ch| ch.is::<Named>())
        // Only look at Idents
        // [Ident1, Ident2, ...]
        .filter(|arg| {
            arg.children()
                .filter(|child| child.is::<Ident>())
                .any(|child| child.leaf_text() == "identifier")
        })
        // Get the Identifiers
        // [0001, 0002, ....]
        .flat_map(|arg| arg.children())
        .filter(|child| child.is::<Str>())
        .map(|strng| strng.leaf_text())
        // remove stupid quotes
        .flat_map(|strng| strng.strip_circumfix("\"", "\""))
        .map(|s| EcoString::from(s))
        .collect()
}

fn idents_in_use(ncfg: &NewConfig) -> StrResult<Vec<EcoString>> {
    let files = ncfg.files.iter().map(|file| {
        let mut long_file = PathBuf::from(ncfg.input_dir.clone());
        long_file.push(file.root_relative.clone());
        long_file
    }); // Generate list of files

    let mut contents = vec![];
    for file in files {
        let content =
            fs::read_to_string(file).map_err(|_| EcoString::from("Could not read the file"))?;
        let content: SyntaxNode = parse(&content);
        contents.push(content);
    } // get their contents

    let identifiers: Vec<EcoString> = contents
        .iter()
        .flat_map(|content| get_identifiers(content.clone()))
        .collect();
    Ok(identifiers) // extract used identifiers
}

fn generate_slug(title: &EcoString) -> EcoString {
    title.replace(" ", "-")
}

fn generate_file_name(title: &EcoString, ident: &EcoString) -> EcoString {
    EcoString::from("@@")
        + ident.clone()
        + EcoString::from("--")
        + generate_slug(title)
        + EcoString::from(".typ")
}

fn generate_file_content(title: &EcoString, ident: &EcoString) -> EcoString {
    EcoString::from(format!(
        "#import \"/_template/template.typ\": template, tr, ln, ct, inline-tree
#show: template(
  title:      [{title}],
  identifier: \"{ident}\",
  // date: datetime(year: 2026, month: 01, day: 17),
  // lang: \"en\",
  // taxon: none,
  // toc: true,
  // disable-numbering: false,
  // enable-toc: true,
  // show-metadata: true, 
  // authors: [],
  // tags: (),
  // ...other args
)
    "
    ))
}

fn generate_file(file_name: &EcoString, contents: &EcoString, config: &NewConfig) -> StrResult<()> {
    let mut file_path = config.input_dir.clone();
    file_path.push(file_name.to_string());
    let mut file = File::create(file_path).map_err(|_| EcoString::from("Could not create file"))?;
    file.write(contents.as_bytes())
        .map_err(|_| EcoString::from("Could not write to file"))?;
    Ok(())
}

fn rewrite_index(file_name: &EcoString, config: &NewConfig) -> StrResult<()> {
    let mut files: Vec<_> = config
        .files
        .iter()
        .cloned()
        .map(|x| x.root_relative)
        .collect();
    files.push(file_name.to_string());
    let mut contents = EcoString::from("");
    files.iter().for_each(|file_name| {
        contents.push_str("#include \"./");
        contents.push_str(file_name);
        contents.push_str(".typ\"\n");
    });
    contents.push_str("\n#asset(\"css/weibian.css\", read(\"./public/css/weibian.css\"))");

    let mut index_file_path = config.input_dir.clone();
    index_file_path.push("index.typ");

    let mut index_file = OpenOptions::new()
        .write(true)
        .truncate(true)
        .open(index_file_path)
        .map_err(|_| EcoString::from("Could not open index file"))?;

    index_file
        .write(contents.as_bytes())
        .map_err(|_| EcoString::from("Could not write to index file"))?;

    Ok(())
}

pub fn new(command: &NewCommand, config: &WeibianConfig) -> StrResult<()> {
    let ncfg = make_new_config(command, config)?;
    let used_idents = idents_in_use(&ncfg)?;
    match ncfg.identifier.clone() {
        None => {
            let ident = new_ident(used_idents)?;
            let title = ncfg.title.clone();
            let file_name = generate_file_name(&title, &ident);
            let contents = generate_file_content(&title, &ident);
            generate_file(&file_name, &contents, &ncfg)?;
            println!(
                "New note created!\n- Identifier: {ident}\n- Title: {title}\n- File Name: {file_name}"
            );
            rewrite_index(&file_name, &ncfg)?;
            Ok(())
        }
        Some(ident) => {
            if ident_available(used_idents, &ident) {
                let title = ncfg.title.clone();
                let file_name = generate_file_name(&title, &ident);
                let contents = generate_file_content(&title, &ident);
                generate_file(&file_name, &contents, &ncfg)?;
                println!(
                    "New note created!\n\n- Identifier: {ident}\n- Title: {title}\n- File Name: {file_name}"
                );
                rewrite_index(&file_name, &ncfg)?;
                Ok(())
            } else {
                Err(EcoString::from("Identifier already in use"))
            }
        }
    }
}
