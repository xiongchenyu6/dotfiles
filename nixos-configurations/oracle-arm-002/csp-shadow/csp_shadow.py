"""Frozen prospective weekly cash-secured put evaluation on live Deribit quotes.

Every Friday after the 08:00 UTC expiry, one put per registered OTM distance is
"sold" at the live best bid of the highest strike at or below spot*(1-otm),
expiring one tenor later. Expiries settle at Deribit's delivery price. Quotes
are recorded once and never re-quoted; a sale window that passes without a run
is recorded as missed, never backfilled. Public endpoints only: no account,
no keys, no orders.
"""
import argparse
from datetime import datetime, time, timedelta, timezone
import fcntl
import hashlib
import json
from pathlib import Path
import requests

API = 'https://www.deribit.com/api/v2/public/'


def write(path, value):
    tmp = path.with_suffix('.tmp')
    tmp.write_text(json.dumps(value, indent=2) + '\n')
    tmp.replace(path)


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':')).encode()).hexdigest()


class Deribit:
    def __init__(self, currency):
        self.currency = currency

    def _get(self, path):
        response = requests.get(API + path, timeout=30)
        response.raise_for_status()
        return response.json()['result']

    def index(self):
        return float(self._get(f'get_index_price?index_name={self.currency.lower()}_usd')['index_price'])

    def chain(self):
        rows = self._get(f'get_book_summary_by_currency?currency={self.currency}&kind=option')
        instruments = {i['instrument_name']: i for i in
                       self._get(f'get_instruments?currency={self.currency}&kind=option&expired=false')}
        merged = []
        for row in rows:
            meta = instruments.get(row['instrument_name'])
            if meta:
                merged.append({**row, 'strike': meta['strike'], 'option_type': meta['option_type'],
                               'expiration_timestamp': meta['expiration_timestamp']})
        return merged

    def delivery(self, day):
        for row in self._get(f'get_delivery_prices?index_name={self.currency.lower()}_usd&count=60')['data']:
            if row['date'] == day:
                return float(row['delivery_price'])
        return None


def sale_fridays(start, now):
    day = start.date()
    while datetime.combine(day, time(8), timezone.utc) <= now:
        yield day
        day += timedelta(days=7)


def sell(plan, friday, otm, spot, chain):
    expiry = datetime.combine(friday + timedelta(days=plan['tenor_days']), time(8), timezone.utc)
    target = spot * (1 - otm)
    puts = [r for r in chain if r['option_type'] == 'put'
            and r['expiration_timestamp'] == int(expiry.timestamp() * 1000) and r['strike'] <= target]
    base = {'sale_date': friday.isoformat(), 'otm': otm, 'expiry': expiry.isoformat(), 'spot': spot}
    if not puts:
        return {**base, 'status': 'no_strike'}
    best = max(puts, key=lambda r: r['strike'])
    bid = float(best.get('bid_price') or 0)
    if bid <= 0:
        return {**base, 'status': 'no_bid', 'instrument': best['instrument_name']}
    return {**base, 'status': 'open', 'instrument': best['instrument_name'], 'strike': best['strike'],
            'bid_btc': bid, 'mark_btc': best.get('mark_price'), 'premium_usd': bid * spot}


def settle(plan, trade, price):
    fees = plan['fees']
    premium = trade['premium_usd']
    payoff = max(trade['strike'] - price, 0.)
    fee = min(fees['trade'] * trade['spot'], fees['cap'] * premium)
    if payoff > 0:
        fee += min(fees['delivery'] * price, fees['cap'] * premium)
    pnl = premium - payoff - fee
    return {**trade, 'status': 'settled', 'delivery_price': price, 'assigned': payoff > 0,
            'fees_usd': fee, 'pnl_usd': pnl, 'return_on_collateral': pnl / trade['strike']}


def summarize(plan, trades):
    out = []
    for otm in plan['otm']:
        done = [t for t in trades if t['otm'] == otm and t['status'] == 'settled']
        growth = 1.
        for t in done:  # weekly sales of one tenor never overlap: compounding is reachable
            growth *= 1 + t['return_on_collateral']
        out.append({'otm': otm, 'settled': len(done), 'assigned': sum(t['assigned'] for t in done),
                    'open': sum(t['otm'] == otm and t['status'] == 'open' for t in trades),
                    'skipped': sum(t['otm'] == otm and t['status'] in ('missed', 'no_bid', 'no_strike')
                                   for t in trades),
                    'return_on_collateral': growth - 1})
    return out


def evaluate(home, plan, now, market):
    if plan['implementation_sha256'] != hashlib.sha256(Path(__file__).read_bytes()).hexdigest():
        raise ValueError('Registered implementation changed')
    home = Path(home)
    home.mkdir(parents=True, exist_ok=True)
    frozen = home / 'plan.json'
    start = datetime.fromisoformat(plan['start'])
    if frozen.exists():
        if json.loads(frozen.read_text()) != plan:
            raise ValueError('Registered shadow plan changed')
    else:
        if start <= now:
            raise ValueError('First registration must precede the shadow start')
        write(frozen, plan)
    path = home / 'trades.json'
    trades = json.loads(path.read_text()) if path.exists() else []
    recorded = {(t['sale_date'], t['otm']) for t in trades}
    window = timedelta(hours=plan['sale_window_hours'])
    quote = None
    for friday in sale_fridays(start, now):
        pending = [o for o in plan['otm'] if (friday.isoformat(), o) not in recorded]
        if not pending:
            continue
        opened = datetime.combine(friday, time(8), timezone.utc)
        if now - opened > window:
            trades += [{'sale_date': friday.isoformat(), 'otm': o, 'status': 'missed'} for o in pending]
            continue
        if quote is None:
            quote = market.index(), market.chain(), now.isoformat()
        spot, chain, quoted_at = quote
        trades += [{**sell(plan, friday, o, spot, chain), 'quoted_at': quoted_at} for o in pending]
    for i, trade in enumerate(trades):
        if trade['status'] == 'open' and datetime.fromisoformat(trade['expiry']) <= now:
            price = market.delivery(trade['expiry'][:10])
            if price is not None:
                trades[i] = settle(plan, trade, price)
    write(path, trades)
    status = 'waiting' if now < start else 'observing'
    result = {'status': status, 'start': plan['start'], 'plan_hash': digest(plan),
              'observed_at': now.isoformat(), 'summary': summarize(plan, trades), 'trades': trades,
              'evaluation': 'prospective live Deribit bids and delivery prices; simulated, no orders'}
    write(home / 'latest.json', result)
    return result


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--home', type=Path, required=True)
    p.add_argument('--plan', type=Path, required=True)
    a = p.parse_args()
    a.home.mkdir(parents=True, exist_ok=True)
    plan = json.loads(a.plan.read_text())
    with (a.home / 'shadow.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        r = evaluate(a.home, plan, datetime.now(timezone.utc), Deribit(plan['currency']))
        print(r['status'], r['plan_hash'], json.dumps(r['summary']), flush=True)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
