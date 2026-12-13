<?php
namespace MediaWiki\Extension\Encdec;

use MediaWiki\Config\Config;
use MediaWiki\Content\TextContent;
use Wikimedia\Rdbms\IConnectionProvider;

/**
 * client-encdec for MediaWiki.
 *
 * - Delivers to the browser, for an authenticated user listed in encdec_users, the values that
 *   open their key slot: userId, userPepper, privateSlot (uslot2), wrappedDek (wrap2).
 *   The master secret never leaves the server; the pepper is derived, never stored.
 * - Loads the ext.encdec module (decryption in pages and forms, encryption on submit).
 * - Refuses to save a page whose encrypted fields hold anything but a v3 ciphertext.
 */
class Hooks {
	private const CT_RE = '/^v3\.[0-9a-f]*\.[0-9a-f]+\.[0-9a-f]+$/';
	private const PEPPER_INFO = 'client-encdec v3 user-pepper';

	/** @var IConnectionProvider */
	private $dbProvider;
	/** @var Config */
	private $config;
	/** @var array<string,?array> per-request cache, by user id */
	private $cache = [];

	public function __construct( IConnectionProvider $dbProvider, Config $config ) {
		$this->dbProvider = $dbProvider;
		$this->config = $config;
	}

	/**
	 * Same formula as deriveUserPepper(): HMAC-SHA256 with the master secret bytes as key of
	 * len(info) || info || len(userId) || userId, lengths as 4 bytes big endian.
	 */
	public static function pepper( string $masterHex, string $userId ): string {
		$msg = pack( 'N', strlen( self::PEPPER_INFO ) ) . self::PEPPER_INFO
			. pack( 'N', strlen( $userId ) ) . $userId;
		return hash_hmac( 'sha256', $msg, hex2bin( $masterHex ) );
	}

	/** Key material of the user, or null if they have no row in encdec_users. */
	private function getUserConfig( $user ): ?array {
		if ( !$user->isRegistered() ) {
			return null;
		}
		// The numeric id never changes (a renamed user keeps it): the pepper depends on it.
		$uid = (string)$user->getId();
		if ( array_key_exists( $uid, $this->cache ) ) {
			return $this->cache[$uid];
		}
		$this->cache[$uid] = null;

		$file = $this->config->get( 'EncdecMasterFile' );
		$master = is_readable( $file ) ? strtolower( trim( (string)file_get_contents( $file ) ) ) : '';
		if ( !preg_match( '/^([0-9a-f]{2}){16,}$/', $master ) ) {
			wfDebugLog( 'encdec', "master secret missing or invalid in $file" );
			return null;
		}
		try {
			$row = $this->dbProvider->getReplicaDatabase()->newSelectQueryBuilder()
				->select( [ 'uslot2', 'wrap2' ] )
				->from( 'encdec_users' )
				->where( [ 'user_id' => $uid ] )
				->caller( __METHOD__ )
				->fetchRow();
		} catch ( \Throwable $e ) {
			wfDebugLog( 'encdec', 'cannot read encdec_users: ' . $e->getMessage() );
			return null;
		}
		if ( !$row ) {
			return null;
		}
		return $this->cache[$uid] = [
			'userId' => $uid,
			'userPepper' => self::pepper( $master, $uid ),
			'privateSlot' => $row->uslot2,
			'wrappedDek' => $row->wrap2,
			'fields' => $this->config->get( 'EncdecFields' ),
		];
	}

	/** @param \MediaWiki\Output\OutputPage $out */
	public function onBeforePageDisplay( $out, $skin ) {
		if ( $this->getUserConfig( $out->getUser() ) ) {
			$out->addModules( 'ext.encdec' );
			// The page carries this user's key material: no shared or browser cache.
			$out->getRequest()->response()->header( 'Cache-Control: private, no-store, max-age=0' );
		}
	}

	/** @param \MediaWiki\Output\OutputPage $out */
	public function onMakeGlobalVariablesScript( &$vars, $out ) {
		$cfg = $this->getUserConfig( $out->getUser() );
		if ( $cfg ) {
			$vars['clientEncdec'] = $cfg;
		}
	}

	/**
	 * Refuses a save in which an encrypted field (`| <field> = value` inside `{{<template>`)
	 * is not empty and not a v3 ciphertext: plaintext never reaches the database through an edit.
	 * Imports (importDump.php) do not go through this hook.
	 */
	public function onEditFilterMergedContent( $context, $content, $status, $summary, $user, $minoredit ) {
		if ( !( $content instanceof TextContent ) ) {
			return true;
		}
		$text = $content->getText();
		foreach ( $this->config->get( 'EncdecFields' ) as $f ) {
			if ( strpos( $text, '{{' . $f['template'] ) === false ) {
				continue;
			}
			$re = '/^[ \t]*\|[ \t]*' . preg_quote( $f['field'], '/' ) . '[ \t]*=[ \t]*(.*?)[ \t]*$/m';
			if ( !preg_match_all( $re, $text, $m ) ) {
				continue;
			}
			foreach ( $m[1] as $value ) {
				if ( $value !== '' && !preg_match( self::CT_RE, $value ) ) {
					$status->fatal( 'encdec-save-refused', $f['field'] );
					return false;
				}
			}
		}
		return true;
	}
}
