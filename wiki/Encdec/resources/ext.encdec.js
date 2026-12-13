/* client-encdec for MediaWiki: decrypts the encrypted fields in pages and in Page Forms forms,
 * and encrypts them again on submit.
 *
 * - The DEK lives only inside the Web Worker (encdec-worker.js), never in the page or in storage.
 * - Pages: elements <span class="encdec-field" data-field="..." data-record="..."> hold a
 *   ciphertext; the unlock button decrypts them in place.
 * - Forms: the passphrase is asked when the form opens; on submit every changed value is
 *   encrypted before the form leaves the browser. If the key is locked the submit waits for the
 *   passphrase: a plaintext value is never sent.
 * - Tables of query results (#ask, Special:Ask, also datatables built after load): a column is
 *   recognised from the property linked in its header; the record id comes from the column of
 *   recordField or, if the query does not print it, from Semantic MediaWiki (one ask per 50 pages).
 * - Search (Mode 1, prefLen > 0): <div class="encdec-search"></div> in a page shows a search box.
 *   The worker turns the first prefLen characters into the beginning of their ciphertext
 *   (searchToken); Semantic MediaWiki is asked for the values that begin with it (API action=ask,
 *   [[Property::~token*]]); the results are decrypted and filtered here. The server never
 *   receives the text that was searched.
 */
( function () {
	'use strict';
	var cfg = mw.config.get( 'clientEncdec' );
	if ( !cfg ) {
		return;
	}
	var CT = /^v3\.[0-9a-f]*\.[0-9a-f]+\.[0-9a-f]+$/;
	var worker = null, seq = 0, pending = {}, unlocked = false, dialogPromise = null;

	/* ---- Web Worker ---- */
	function getWorker() {
		if ( !worker ) {
			worker = new Worker( mw.config.get( 'wgExtensionAssetsPath' ) + '/Encdec/resources/encdec-worker.js', { type: 'module' } );
			worker.onmessage = function ( e ) {
				var m = e.data, p = pending[ m.id ];
				if ( !p ) {
					return;
				}
				delete pending[ m.id ];
				if ( m.ok ) {
					p.resolve( m.result );
				} else {
					p.reject( new Error( m.error ) );
				}
			};
			worker.onerror = function ( e ) {
				Object.keys( pending ).forEach( function ( k ) {
					pending[ k ].reject( new Error( 'Worker: ' + ( e.message || 'error' ) ) );
					delete pending[ k ];
				} );
			};
		}
		return worker;
	}
	function call( op, payload ) {
		return new Promise( function ( resolve, reject ) {
			var id = ++seq;
			pending[ id ] = { resolve: resolve, reject: reject };
			getWorker().postMessage( { id: id, op: op, payload: payload } );
		} );
	}

	/* ---- unlock dialog ---- */
	function ensureUnlocked() {
		if ( unlocked ) {
			return Promise.resolve();
		}
		if ( dialogPromise ) {
			return dialogPromise;
		}
		dialogPromise = new Promise( function ( resolve, reject ) {
			var overlay = $( '<div id="encdec-overlay"><div id="encdec-dialog"><b></b><br>' +
				'<input type="password" autocomplete="current-password"><div class="encdec-err"></div>' +
				'<button type="button" class="ok"></button><button type="button" class="cancel"></button></div></div>' );
			overlay.find( 'b' ).text( mw.msg( 'encdec-dialog-title' ) );
			overlay.find( 'input' ).attr( 'placeholder', mw.msg( 'encdec-dialog-placeholder' ) );
			overlay.find( '.ok' ).text( mw.msg( 'encdec-dialog-ok' ) );
			overlay.find( '.cancel' ).text( mw.msg( 'encdec-dialog-cancel' ) );
			overlay.appendTo( document.body );
			var input = overlay.find( 'input' ), err = overlay.find( '.encdec-err' );
			function close() {
				overlay.remove();
				dialogPromise = null;
			}
			function go() {
				var pw = input.val();
				if ( !pw ) {
					return;
				}
				err.text( mw.msg( 'encdec-dialog-checking' ) );
				call( 'unlockUserSlot', {
					password: pw,
					userPepper: cfg.userPepper,
					userId: cfg.userId,
					privateSlot: cfg.privateSlot,
					wrappedDek: cfg.wrappedDek
				} ).then( function () {
					unlocked = true;
					input.val( '' );
					close();
					resolve();
				} ).catch( function () {
					err.text( mw.msg( 'encdec-dialog-wrong' ) );
					input.val( '' ).trigger( 'focus' );
				} );
			}
			overlay.find( '.ok' ).on( 'click', go );
			overlay.find( '.cancel' ).on( 'click', function () {
				close();
				reject( new Error( mw.msg( 'encdec-unlock-cancelled' ) ) );
			} );
			input.on( 'keydown', function ( e ) {
				if ( e.key === 'Enter' ) {
					go();
				}
			} ).trigger( 'focus' );
		} );
		return dialogPromise;
	}

	/* ---- pages ---- */
	var viewEls = [].slice.call( document.querySelectorAll( '.encdec-field[data-field][data-record]' ) );
	viewEls.forEach( function ( el ) {
		el.classList.add( 'encdec-locked' );
	} );
	function decryptView() {
		return Promise.all( viewEls.map( function ( el ) {
			var ct = el.dataset.ct || el.textContent.trim();
			if ( !CT.test( ct ) ) {
				return null;
			}
			el.dataset.ct = ct;
			return call( 'decryptField', { ct: ct, field: el.dataset.field, recordId: el.dataset.record } )
				.then( function ( plain ) {
					el.textContent = plain;
					el.classList.remove( 'encdec-locked' );
				} )
				.catch( function () {
					el.textContent = mw.msg( 'encdec-undecryptable' );
				} );
		} ) );
	}

	/* ---- Page Forms ---- */
	var form = document.getElementById( 'pfForm' );
	var states = [];
	function findInput( tpl, field ) {
		var names = [ tpl + '[' + field + ']', tpl + '[' + field.replace( / /g, '_' ) + ']' ];
		for ( var i = 0; i < names.length; i++ ) {
			var el = form.querySelector( '[name="' + names[ i ] + '"]' );
			if ( el ) {
				return el;
			}
		}
		return null;
	}
	if ( form ) {
		( cfg.fields || [] ).forEach( function ( f ) {
			var input = findInput( f.template, f.field ), uidInput = findInput( f.template, f.recordField );
			if ( !input || !uidInput ) {
				return;
			}
			var st = {
				f: f,
				input: input,
				uidInput: uidInput,
				ct: CT.test( input.value ) ? input.value : '', // ciphertext currently stored
				uid: uidInput.value, // record id the ciphertext is bound to
				plain: null // its plaintext, once decrypted
			};
			if ( st.ct ) {
				input.readOnly = true;
				input.classList.add( 'encdec-readonly' );
				input.title = mw.msg( 'encdec-readonly-title' );
			}
			states.push( st );
		} );
	}
	function decryptForm() {
		return Promise.all( states.map( function ( st ) {
			if ( !st.ct || st.plain !== null ) {
				return null;
			}
			return call( 'decryptField', { ct: st.ct, field: st.f.field, recordId: st.uid } )
				.then( function ( plain ) {
					st.plain = plain;
					st.input.value = plain;
					st.input.readOnly = false;
					st.input.classList.remove( 'encdec-readonly' );
					st.input.title = '';
				} )
				.catch( function () {
					st.input.value = mw.msg( 'encdec-undecryptable' );
				} );
		} ) );
	}

	/* ---- search, Mode 1 ---- */
	var searchEls = [].slice.call( document.querySelectorAll( '.encdec-search' ) );

	// A printout value: a string for Text properties, an object for pages and other types.
	function pv( x ) {
		return typeof x === 'string' ? x : ( x && ( x.fulltext || x.raw || x.value ) ) || '';
	}

	// All the results of a Semantic MediaWiki query, following query-continue-offset.
	function askAll( query, max ) {
		var api = new mw.Api(), out = [];
		function page( offset ) {
			return api.get( { action: 'ask', query: query + '|offset=' + offset } ).then( function ( r ) {
				var res = ( r.query && r.query.results ) || {};
				( Array.isArray( res ) ? res : Object.keys( res ).map( function ( k ) {
					return res[ k ];
				} ) ).forEach( function ( x ) {
					out.push( x );
				} );
				var next = r[ 'query-continue-offset' ];
				return ( next !== undefined && next > offset && out.length < max ) ? page( next ) : out;
			} );
		}
		return page( 0 );
	}

	function searchField( f, query ) {
		var property = f.property || f.field, prefLen = f.prefLen;
		return call( 'searchToken', { prefix: query, prefLen: prefLen, field: f.field, maxChars: f.maxChars || 40 } )
			.then( function ( token ) {
				var q = '[[' + property + '::~' + token + '*]]|?' + property + '|?' + f.recordField + '|limit=500';
				return askAll( q, f.maxResults || 2000 ).then( function ( pages ) {
					var jobs = [];
					pages.forEach( function ( pg ) {
						var p = pg.printouts || {};
						var recordId = pv( ( p[ f.recordField ] || [] )[ 0 ] );
						( p[ property ] || [] ).map( pv ).forEach( function ( ct ) {
							if ( !CT.test( ct ) || ct.indexOf( token ) !== 0 ) {
								return;
							}
							jobs.push( call( 'decryptField', { ct: ct, field: f.field, recordId: recordId } ).then( function ( plain ) {
								// The server matched only the first prefLen characters: filter the rest here.
								return plain.indexOf( query ) === 0 ? { title: pg.fulltext, url: pg.fullurl, recordId: recordId, value: plain } : null;
							}, function () {
								return { title: pg.fulltext, url: pg.fullurl, recordId: recordId, value: null };
							} ) );
						} );
					} );
					return Promise.all( jobs ).then( function ( rows ) {
						return { rows: rows.filter( Boolean ), truncated: pages.length >= ( f.maxResults || 2000 ) };
					} );
				} );
			} );
	}

	function setupSearch( box ) {
		var only = box.getAttribute( 'data-field' );
		var fields = ( cfg.fields || [] ).filter( function ( f ) {
			return f.prefLen > 0 && ( !only || f.field === only );
		} );
		var $box = $( box ).empty().addClass( 'encdec-search-ready' );
		if ( !fields.length ) {
			$box.text( mw.msg( 'encdec-search-not-searchable' ) );
			return;
		}
		var $form = $( '<form class="encdec-search-form"></form>' ).appendTo( $box );
		var $select = $( '<select></select>' );
		fields.forEach( function ( f, i ) {
			$( '<option>' ).val( String( i ) ).text( f.field ).appendTo( $select );
		} );
		if ( fields.length > 1 ) {
			$form.append( $select );
		} else {
			$form.append( $( '<label>' ).text( fields[ 0 ].field ) );
		}
		var $input = $( '<input type="search" autocomplete="off">' ).appendTo( $form );
		$( '<button type="submit"></button>' ).text( mw.msg( 'encdec-search-button' ) ).appendTo( $form );
		var $hint = $( '<div class="encdec-search-hint"></div>' ).appendTo( $box );
		var $status = $( '<div class="encdec-search-status"></div>' ).appendTo( $box );
		var $results = $( '<div class="encdec-search-results"></div>' ).appendTo( $box );
		function current() {
			return fields[ Number( $select.val() ) || 0 ];
		}
		function showHint() {
			$hint.text( mw.msg( 'encdec-search-hint', current().prefLen ) );
		}
		$select.on( 'change', showHint );
		showHint();
		$form.on( 'submit', function ( e ) {
			e.preventDefault();
			var f = current(), query = $input.val().trim();
			$results.empty();
			$status.text( '' );
			if ( Array.from( query ).length < f.prefLen ) {
				$status.text( mw.msg( 'encdec-search-too-short', f.prefLen ) );
				return;
			}
			ensureUnlocked().then( afterUnlock ).then( function () {
				$status.text( mw.msg( 'encdec-search-searching' ) );
				return searchField( f, query );
			} ).then( function ( r ) {
				$status.text( r.rows.length ? mw.msg( 'encdec-search-count', r.rows.length ) : mw.msg( 'encdec-search-none' ) );
				if ( r.truncated ) {
					$status.append( ' ', $( '<span>' ).text( mw.msg( 'encdec-search-truncated' ) ) );
				}
				if ( !r.rows.length ) {
					return;
				}
				var $t = $( '<table class="wikitable sortable"><thead><tr><th></th><th></th><th></th></tr></thead><tbody></tbody></table>' );
				$t.find( 'th' ).eq( 0 ).text( mw.msg( 'encdec-search-col-page' ) );
				$t.find( 'th' ).eq( 1 ).text( f.recordField );
				$t.find( 'th' ).eq( 2 ).text( f.field );
				r.rows.sort( function ( a, b ) {
					return a.title < b.title ? -1 : a.title > b.title ? 1 : 0;
				} ).forEach( function ( row ) {
					$( '<tr>' ).append(
						$( '<td>' ).append( $( '<a>' ).attr( 'href', row.url ).text( row.title ) ),
						$( '<td>' ).text( row.recordId ),
						$( '<td>' ).text( row.value === null ? mw.msg( 'encdec-undecryptable' ) : row.value )
					).appendTo( $t.find( 'tbody' ) );
				} );
				$results.append( $t );
			} ).catch( function ( err ) {
				$status.text( mw.msg( 'encdec-search-error', err && err.message ? err.message : String( err ) ) );
			} );
		} );
	}
	searchEls.forEach( setupSearch );

	/* ---- tables of query results ---- */
	var fieldByProperty = {};
	( cfg.fields || [] ).forEach( function ( f ) {
		fieldByProperty[ f.property || f.field ] = f;
	} );
	var plainCache = {}; // "field|recordId|ct" -> plaintext, so that re-rendered rows are instant
	var uidCache = {}; // "recordField|page title" -> record id

	// Property name of a header cell: the title of its link (e.g. "Property:Household id"), else its text.
	function headerProperty( th ) {
		var a = th.querySelector( 'a[title]' ), t = a ? a.getAttribute( 'title' ) : th.textContent.trim();
		var i = a ? t.indexOf( ':' ) : -1;
		return i >= 0 ? t.slice( i + 1 ) : t;
	}

	// Encrypted cells of a table, with what is needed to decrypt them.
	function tableCells( table ) {
		var head = table.tHead && table.tHead.rows[ 0 ] ? table.tHead.rows[ 0 ] : table.rows[ 0 ];
		if ( !head ) {
			return [];
		}
		var props = [].map.call( head.cells, headerProperty );
		var cols = [];
		props.forEach( function ( name, i ) {
			var f = fieldByProperty[ name ];
			if ( f ) {
				cols.push( { i: i, f: f, rec: props.indexOf( f.recordField ) } );
			}
		} );
		if ( !cols.length ) {
			return [];
		}
		var out = [];
		[].forEach.call( table.tBodies.length ? table.tBodies : [ table ], function ( body ) {
			[].forEach.call( body.rows, function ( tr ) {
				if ( tr === head ) {
					return;
				}
				cols.forEach( function ( c ) {
					var td = tr.cells[ c.i ];
					if ( !td || td.tagName !== 'TD' ) {
						return;
					}
					var ct = td.textContent.trim();
					if ( !CT.test( ct ) ) {
						return;
					}
					var subject = tr.cells[ 0 ] && tr.cells[ 0 ].querySelector( 'a[title]' );
					out.push( {
						td: td,
						ct: ct,
						f: c.f,
						recordId: c.rec >= 0 && tr.cells[ c.rec ] ? tr.cells[ c.rec ].textContent.trim() : null,
						page: subject ? subject.getAttribute( 'title' ) : null
					} );
				} );
			} );
		} );
		return out;
	}

	function allTableCells() {
		var out = [];
		[].forEach.call( document.querySelectorAll( '#mw-content-text table, .mw-body-content table' ), function ( t ) {
			if ( !t.closest( '.encdec-search' ) ) {
				out = out.concat( tableCells( t ) );
			}
		} );
		return out;
	}

	// Record ids of pages, asked to Semantic MediaWiki when the table does not show them.
	function lookupRecordIds( recordField, titles ) {
		var todo = titles.filter( function ( t, i ) {
			return titles.indexOf( t ) === i && uidCache[ recordField + '|' + t ] === undefined;
		} );
		var api = new mw.Api(), chunks = [];
		for ( var i = 0; i < todo.length; i += 50 ) {
			chunks.push( todo.slice( i, i + 50 ) );
		}
		return Promise.all( chunks.map( function ( chunk ) {
			return api.get( {
				action: 'ask',
				query: '[[' + chunk.join( '||' ) + ']]|?' + recordField + '|limit=' + chunk.length
			} ).then( function ( r ) {
				var res = ( r.query && r.query.results ) || {};
				Object.keys( res ).forEach( function ( k ) {
					var p = res[ k ].printouts || {};
					uidCache[ recordField + '|' + res[ k ].fulltext ] = pv( ( p[ recordField ] || [] )[ 0 ] );
				} );
				chunk.forEach( function ( t ) {
					if ( uidCache[ recordField + '|' + t ] === undefined ) {
						uidCache[ recordField + '|' + t ] = '';
					}
				} );
			} );
		} ) );
	}

	var tablesBusy = false, tablesAgain = false;
	function decryptTables() {
		if ( !unlocked ) {
			return Promise.resolve();
		}
		if ( tablesBusy ) {
			tablesAgain = true;
			return Promise.resolve();
		}
		tablesBusy = true;
		var cells = allTableCells();
		var byField = {};
		cells.forEach( function ( c ) {
			if ( c.recordId === null && c.page ) {
				( byField[ c.f.recordField ] = byField[ c.f.recordField ] || [] ).push( c.page );
			}
		} );
		return Promise.all( Object.keys( byField ).map( function ( rf ) {
			return lookupRecordIds( rf, byField[ rf ] );
		} ) ).then( function () {
			return Promise.all( cells.map( function ( c ) {
				var rid = c.recordId !== null ? c.recordId : ( c.page ? uidCache[ c.f.recordField + '|' + c.page ] : '' );
				var key = c.f.field + '|' + rid + '|' + c.ct;
				var p = plainCache[ key ] !== undefined ? Promise.resolve( plainCache[ key ] ) :
					call( 'decryptField', { ct: c.ct, field: c.f.field, recordId: rid } ).then( function ( plain ) {
						plainCache[ key ] = plain;
						return plain;
					} );
				return p.then( function ( plain ) {
					if ( c.td.textContent.trim() === c.ct ) {
						c.td.textContent = plain;
						c.td.classList.add( 'encdec-decrypted' );
					}
				}, function () {
					c.td.title = mw.msg( 'encdec-undecryptable' );
					c.td.classList.add( 'encdec-undecryptable' );
				} );
			} ) );
		} ).catch( function () {} ).then( function () {
			tablesBusy = false;
			if ( tablesAgain ) {
				tablesAgain = false;
				return decryptTables();
			}
		} );
	}

	/* ---- unlock button; forms ask for the passphrase as soon as they open ---- */
	var btn = null;
	function afterUnlock() {
		if ( btn ) {
			btn.addClass( 'encdec-open' ).text( mw.msg( 'encdec-unlocked-button' ) );
		}
		return Promise.all( [ decryptView(), decryptForm(), decryptTables() ] );
	}
	function showButton() {
		if ( btn ) {
			return;
		}
		btn = $( '<button id="encdec-unlock" type="button"></button>' )
			.text( mw.msg( unlocked ? 'encdec-unlocked-button' : 'encdec-unlock-button' ) )
			.toggleClass( 'encdec-open', unlocked )
			.appendTo( document.body )
			.on( 'click', function () {
				ensureUnlocked().then( afterUnlock ).catch( function () {} );
			} );
	}
	if ( viewEls.length || states.length || searchEls.length || allTableCells().length ) {
		showButton();
	}
	// Tables built or re-rendered after load (datatables, sorting, paging): decrypt the new cells.
	var content = document.getElementById( 'mw-content-text' ) || document.querySelector( '.mw-body-content' );
	if ( content && window.MutationObserver && ( cfg.fields || [] ).length ) {
		var timer = null;
		new MutationObserver( function () {
			clearTimeout( timer );
			timer = setTimeout( function () {
				if ( !allTableCells().length ) {
					return;
				}
				showButton();
				decryptTables();
			}, 150 );
		} ).observe( content, { childList: true, subtree: true } );
	}
	if ( states.length ) {
		ensureUnlocked().then( afterUnlock ).catch( function () {} );
	}

	/* ---- submit: encrypt before the form leaves the browser ---- */
	if ( form && states.length ) {
		var passing = false;
		// Capture phase on window: runs before the handlers of Page Forms.
		window.addEventListener( 'submit', function ( ev ) {
			if ( ev.target !== form || passing ) {
				return;
			}
			var work = [];
			for ( var i = 0; i < states.length; i++ ) {
				var st = states[ i ], v = st.input.value.trim(), uid = st.uidInput.value.trim();
				if ( v === '' ) {
					continue;
				}
				if ( v === st.ct && uid === st.uid ) {
					continue; // ciphertext left as it was
				}
				if ( st.ct && st.plain !== null && v === st.plain && uid === st.uid ) {
					st.input.value = st.ct; // value not changed: keep the stored ciphertext
					continue;
				}
				if ( uid === '' ) {
					ev.preventDefault();
					ev.stopImmediatePropagation();
					window.alert( mw.msg( 'encdec-need-record', st.f.recordField ) );
					return;
				}
				work.push( st );
			}
			if ( !work.length ) {
				return;
			}
			ev.preventDefault();
			ev.stopImmediatePropagation();
			var submitter = ev.submitter;
			ensureUnlocked().then( function () {
				return Promise.all( work.map( function ( st ) {
					var uid = st.uidInput.value.trim(), v = st.input.value.trim();
					// A ciphertext whose record id changed is decrypted with the old id first.
					var plainP = ( v === st.ct && st.plain === null ) ?
						call( 'decryptField', { ct: st.ct, field: st.f.field, recordId: st.uid } ) :
						Promise.resolve( v );
					return plainP.then( function ( plain ) {
						return call( 'encryptField', {
							text: plain,
							prefLen: st.f.prefLen || 0,
							field: st.f.field,
							recordId: uid
						} ).then( function ( ct ) {
							st.plain = plain;
							st.ct = ct;
							st.uid = uid;
							st.input.value = ct;
						} );
					} );
				} ) );
			} ).then( function () {
				passing = true;
				try {
					form.requestSubmit( submitter || undefined );
				} finally {
					passing = false;
				}
			} ).catch( function ( e ) {
				window.alert( mw.msg( 'encdec-save-cancelled', e.message ) );
			} );
		}, true );
	}
}() );
